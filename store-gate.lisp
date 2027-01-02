;;;; store-gate.lisp -- the gate every writer of a store's held files
;;;; passes and a checkpoint closes (GH #10119; the checkpoint design,
;;;; docs/superpowers/specs/2026-12-31-checkpoints-design.md, sections
;;;; 5 and 16).
;;;;
;;;; The gate is the outermost lock of a store: a writer enters it
;;;; before the manager's lock and before any lock of one structure.
;;;; What a new writer of a store's file must do is in
;;;; docs/codebase-notes.md.

(in-package :graph-db)

(defstruct (store-gate (:constructor make-store-gate ()))
  (lock (bt:make-lock "store gate"))
  #+sbcl (opened (sb-thread:make-waitqueue :name "store gate opened"))
  #+sbcl (drained (sb-thread:make-waitqueue :name "store gate drained"))
  ;; The writers past it now.
  (inside 0 :type fixnum)
  ;; The thread that holds it closed, or NIL.
  (closed-by nil)
  ;; The writers that found it closed and have neither passed nor
  ;; given up; and, of those that waited at the last opening, how many
  ;; a close still waits for: a closer that comes straight back does
  ;; not pass the writers it kept waiting.
  (waiting 0 :type fixnum)
  (owed 0 :type fixnum)
  ;; The entries from outside, ever: what a checkpoint compares to
  ;; know that nothing was written since the last one.
  (passes 0 :type fixnum))

(defvar *gates-entered* '()
  "The gates this thread is past.")

;; The tests' tripwire, below.
(defvar *gate-tripwire* nil
  "True in the test systems (tests/scratch.lisp); NIL for a consumer.")

(defvar *tripwire-roots* '()
  "The roots, as the system reads them, of the stores whose gate a
checkpoint holds closed now, while *GATE-TRIPWIRE* is on.")

(defmacro %gate-surely ((&body protected) &body cleanup)
  "PROTECTED, then CLEANUP, which no interrupt keeps from running
whole.  PROTECTED is open to interrupts only inside %GATE-OPENLY.  On
a Lisp but SBCL an interrupt can still come before CLEANUP starts."
  #+sbcl `(sb-sys:without-interrupts
            (unwind-protect (progn ,@protected)
              (sb-sys:with-deadline (:seconds nil :override t)
                ,@cleanup)))
  #-sbcl `(unwind-protect (progn ,@protected)
            (holding-off-interrupts ,@cleanup)))

(defmacro %gate-openly (&body body)
  "BODY, open to interrupts where its caller was (%GATE-SURELY)."
  #+sbcl `(sb-sys:with-local-interrupts ,@body)
  #-sbcl `(progn ,@body))

(defun graph-gate (graph)
  "GRAPH's gate, on disk or in memory.  NIL for NIL and for a graph
whose slot is not bound."
  (and graph
       (slot-boundp graph 'gate)
       (slot-value graph 'gate)))

(defun store-gate-closed-p (gate)
  (and (store-gate-closed-by gate) t))

(defun %gate-wait (gate queue waiting-p)
  "Wait a moment, or until QUEUE of GATE is woken, if WAITING-P, called
with GATE's lock held, answers true.  The caller looks again."
  (declare (ignorable gate queue waiting-p))
  #+sbcl (let ((lock (store-gate-lock gate)))
           ;; After the time SBCL may return without the lock, and
           ;; WITH-MUTEX lets go only of a lock it holds.
           (sb-thread:with-mutex (lock)
             (when (funcall waiting-p)
               (sb-thread:condition-wait queue lock :timeout 0.1))))
  #-sbcl (sleep 0.0005))

(defun %gate-wake (queue)
  (declare (ignorable queue))
  #+sbcl (sb-thread:condition-broadcast queue)
  #-sbcl nil)

(defun %gate-settle (gate)
  "One writer that waited at GATE waits no more.  With GATE's lock."
  (decf (store-gate-waiting gate))
  (when (and (plusp (store-gate-owed gate))
             (zerop (decf (store-gate-owed gate))))
    ;; A closer may be waiting for the last of them.
    (%gate-wake #+sbcl (store-gate-opened gate) #-sbcl nil)))

(defun %gate-try-enter (gate waiting-p)
  "Count this thread past GATE unless it is closed: => :ENTERED, or
:WAITING, and then it is counted among the writers that wait, unless
WAITING-P says it is already.  The caller holds interrupts off."
  (holding-off-interrupts
    (bt:with-lock-held ((store-gate-lock gate))
      (cond ((store-gate-closed-by gate)
             (unless waiting-p
               (incf (store-gate-waiting gate)))
             :waiting)
            (t
             (incf (store-gate-inside gate))
             (incf (store-gate-passes gate))
             (when waiting-p
               (%gate-settle gate))
             :entered)))))

(defun %gate-leave (gate)
  (bt:with-lock-held ((store-gate-lock gate))
    ;; A closer alone waits for the last writer, and the wake is a
    ;; call of the system: not one for every commit.
    (when (and (zerop (decf (store-gate-inside gate)))
               (store-gate-closed-by gate))
      (%gate-wake #+sbcl (store-gate-drained gate) #-sbcl nil))))

(defun %gate-give-up (gate)
  "A writer that waited at GATE leaves without having passed."
  (bt:with-lock-held ((store-gate-lock gate))
    (%gate-settle gate)))

(defun %call-with-gate (function gate)
  "Call FUNCTION past GATE: after waiting while it is closed, and
counted among the writers a close waits for.  A thread that is past
GATE already, and a NIL gate, go straight on.  => FUNCTION's values."
  (cond
    ((or (null gate) (member gate *gates-entered* :test #'eq))
     (funcall function))
    ((eq (store-gate-closed-by gate) (bt:current-thread))
     (error "A thread that holds a store's gate closed may not write ~
the store's files (GH #10119)."))
    (t
     ;; NIL, :WAITING or :ENTERED: what the gate counts this thread as.
     (let ((state nil))
       (%gate-surely
           ((loop
              (setf state (%gate-try-enter gate (eq state :waiting)))
              (when (eq state :entered)
                (return))
              ;; The wait is open to interrupts and time limits.
              (%gate-openly
                (%gate-wait gate #+sbcl (store-gate-opened gate)
                                 #-sbcl nil
                            (lambda () (store-gate-closed-by gate)))))
            (%gate-openly
              (let ((*gates-entered* (cons gate *gates-entered*)))
                (funcall function))))
         (case state
           (:entered (%gate-leave gate))
           (:waiting (%gate-give-up gate))))))))

(defun call-with-store-gate (function graph)
  "Call FUNCTION past GRAPH's gate (%CALL-WITH-GATE).  Under the
tests' tripwire, a thread that comes with one of the store's locks in
hand signals GATE-ORDER-ERROR."
  (let ((gate (graph-gate graph)))
    (when (and *gate-tripwire* gate
               (not (member gate *gates-entered* :test #'eq)))
      (%check-gate-order graph))
    (%call-with-gate function gate)))

(defmacro with-store-gate ((graph) &body body)
  "BODY past GRAPH's gate: it may write the store's held files.  Enter
it before the manager's lock and before any lock of one structure
(docs/codebase-notes.md)."
  `(call-with-store-gate (lambda () ,@body) ,graph))

(defun inside-store-write-p (graph)
  "True when this thread is past GRAPH's gate or, where that can be
told (SBCL), holds its manager's lock: a close of the gate waits for
this thread, so this thread must wait for nothing a closer holds."
  (let ((gate (graph-gate graph)))
    (or (and gate (member gate *gates-entered* :test #'eq) t)
        #+sbcl
        (let ((manager (and (slot-boundp graph 'transaction-manager)
                            (transaction-manager graph))))
          (and manager
               (sb-thread:holding-mutex-p
                (tried-lock-mutex (lock manager))))))))

(defun call-with-checkpoint-lock (function graph)
  "Call FUNCTION with GRAPH's checkpoint lock held: one checkpoint of a
store at a time, and a close waits for it.  A thread inside a write of
the store does not wait: the checkpoint that holds the lock waits for
that thread.  It signals CHECKPOINT-INSIDE-WRITE-ERROR instead (SBCL;
another Lisp waits)."
  (let ((lock (checkpoint-lock graph)))
    #+sbcl
    (if (inside-store-write-p graph)
        (let ((got nil) (values '()))
          (sb-thread:with-recursive-lock (lock :wait-p nil)
            (setf got t
                  values (multiple-value-list (funcall function))))
          (unless got
            (error 'checkpoint-inside-write-error))
          (values-list values))
        (with-recursive-lock-held (lock) (funcall function)))
    #-sbcl
    (with-recursive-lock-held (lock) (funcall function))))

(defmacro with-checkpoint-lock ((graph) &body body)
  "BODY under CALL-WITH-CHECKPOINT-LOCK."
  `(call-with-checkpoint-lock (lambda () ,@body) ,graph))

(defun open-store-gate (gate)
  "Let the writers that wait at GATE go on.  The next close waits for
each of them to pass or to give up."
  (holding-off-interrupts
    (bt:with-lock-held ((store-gate-lock gate))
      (when (store-gate-closed-by gate)
        (setf (store-gate-closed-by gate) nil
              (store-gate-owed gate) (store-gate-waiting gate)))
      (%gate-wake #+sbcl (store-gate-opened gate) #-sbcl nil)))
  gate)

(defun close-store-gate (gate)
  "Close GATE and wait for the writers past it: on return no thread
writes the store's held files until OPEN-STORE-GATE.  Another closer
is waited for first, and so are the writers that the last close kept
waiting: each passes once between two closes.  From a thread that is
past GATE, signals CHECKPOINT-INSIDE-WRITE-ERROR.  A wait that is cut
leaves GATE open."
  (when (member gate *gates-entered* :test #'eq)
    (error 'checkpoint-inside-write-error))
  (let ((me (bt:current-thread)) (closed nil) (drained nil))
    (flet ((try-close ()
             (holding-off-interrupts
               (bt:with-lock-held ((store-gate-lock gate))
                 (unless (or (store-gate-closed-by gate)
                             (plusp (store-gate-owed gate)))
                   (setf (store-gate-closed-by gate) me)))))
           (empty-p ()
             (bt:with-lock-held ((store-gate-lock gate))
               (zerop (store-gate-inside gate)))))
      (%gate-surely
          ((loop
             (when (try-close)
               (setf closed t)
               (return))
             (%gate-openly
               (%gate-wait gate #+sbcl (store-gate-opened gate)
                                #-sbcl nil
                           (lambda ()
                             (or (store-gate-closed-by gate)
                                 (plusp (store-gate-owed gate)))))))
           (%gate-openly
             (loop until (empty-p)
                   do (%gate-wait
                       gate #+sbcl (store-gate-drained gate) #-sbcl nil
                       (lambda () (plusp (store-gate-inside gate))))))
           (setf drained t))
        (when (and closed (not drained))
          (open-store-gate gate)))))
  gate)

(defmacro with-store-gate-closed ((gate) &body body)
  "BODY with GATE closed and no writer past it; GATE is opened on
every way out."
  (let ((g (gensym "GATE")))
    `(let ((,g ,gate))
       (%gate-surely
           ((%gate-openly (close-store-gate ,g))
            (%gate-openly ,@body))
         (when (eq (store-gate-closed-by ,g) (bt:current-thread))
           (open-store-gate ,g))))))

;;; The tripwire: a switch for the tests that catches a writer the gate
;;; missed (GH #10119; the plan's task 3).  Three parts: the order a
;;; thread takes the gate in, a check in the writers that names the
;;; writer, and a fingerprint of the held files around a copy
;;; (checkpoint.lisp).

(defparameter *gate-order-slots*
  '(views-lock watermark-lock txn-lock lamport-lock peer-conflicts-lock
    peer-rejections-lock field-stamps-lock node-origins-lock
    disclosures-lock)
  "The slots of a graph that hold a lock a thread may not have in hand
when it enters the gate.")

(defun %gate-order-locks (graph)
  "=> the locks of GRAPH's store that a thread may not hold when it
enters the gate, each as (NAME . LOCK): the manager's, the schema's and
those of *GATE-ORDER-SLOTS* that GRAPH has."
  (let ((locks '()))
    (flet ((slot (name)
             (and (slot-exists-p graph name)
                  (slot-boundp graph name)
                  (slot-value graph name))))
      (let ((manager (slot 'transaction-manager)))
        (when manager
          (push (cons 'transaction-manager
                      (tried-lock-mutex (lock manager)))
                locks)))
      (let ((schema (slot 'schema)))
        (when (and schema (schema-lock schema))
          (push (cons 'schema-lock (schema-lock schema)) locks)))
      (dolist (name *gate-order-slots*)
        (let ((lock (slot name)))
          (when lock
            (push (cons name lock) locks)))))
    (nreverse locks)))

(defun %check-gate-order (graph)
  "Signal GATE-ORDER-ERROR when this thread holds a lock of GRAPH's
store that is taken after the gate.  SBCL alone can tell."
  (declare (ignorable graph))
  #+sbcl
  (loop for (name . lock) in (%gate-order-locks graph)
        when (sb-thread:holding-mutex-p lock)
          do (error 'gate-order-error :lock name :graph graph)))

(defparameter *gate-free-names* '("transaction-id.dat")
  "The held files that are written outside the gate: the mark of a
commit without a record.  A checkpoint writes its own copy of it
(checkpoint.lisp).")

(defun %gate-free-name-p (relative)
  "True when RELATIVE, a file's name under a store's root, may be
written by a thread that is not past the gate: *GATE-FREE-NAMES*, and a
name that ends in .tmp, which a rename puts in place."
  (or (member relative *gate-free-names* :test #'string=)
      (let ((at (- (length relative) 4)))
        (and (plusp at) (string= ".tmp" relative :start2 at)))))

(defun %gated-name-p (relative)
  "True when RELATIVE names a file that a checkpoint holds and that
only a thread past the gate may write."
  (and (plusp (length relative))
       (not (member (subseq relative 0 (position #\/ relative))
                    *unheld-names* :test #'string=))
       (not (%gate-free-name-p relative))))

(defun %tripwire-normal (path)
  "PATH as the system reads it, with each run of slashes made one."
  (let ((native (%native-path path)))
    (if (search "//" native)
        (with-output-to-string (out)
          (loop for last = nil then ch
                for ch across native
                unless (and (char= ch #\/) (eql last #\/))
                  do (write-char ch out)))
        native)))

(defun %tripwire-root-names (listed)
  "LISTED, a store's root, as the system reads it, and with its links
resolved where that is another name: a mapped file is known by its
truename (mmap.lisp), and a temporary folder of macOS is reached
through a link."
  (let* ((root (%tripwire-normal listed))
         (real (ignore-errors (%posix-realpath root))))
    (if (and real (string/= (string-right-trim "/" real)
                            (string-right-trim "/" root)))
        (list root real)
        (list root))))

(defun %tripwire-check (path)
  "Signal GATE-PASSED-ERROR when PATH is a gated file of a store in
*TRIPWIRE-ROOTS*: its gate is closed, and something writes it."
  (let ((native (%tripwire-normal path)))
    (dolist (listed *tripwire-roots*)
      (dolist (root (%tripwire-root-names listed))
        (let* ((length (length root))
               (under (if (char= #\/ (char root (1- length)))
                          length
                          (1+ length))))
          (when (and (> (length native) under)
                     (string= root native :end2 length)
                     (char= #\/ (char native (1- under)))
                     (%gated-name-p (subseq native under)))
            (error 'gate-passed-error :path native)))))))

(defun %fingerprint-file (path)
  "=> PATH's length, and a CRC-32C of its blocks of 64 KiB that are
not all zero, each with its place: what the file holds, however the
system lays it out.  Reads data extents where the system tells them."
  (multiple-value-bind (extents length supported)
      (%posix-data-extents path)
    (let* ((size 65536)
           (buffer (make-array size :element-type '(unsigned-byte 8)))
           (place (make-array 8 :element-type '(unsigned-byte 8)))
           (crc 0)
           (pos 0))
      (with-open-file (in (uiop:parse-native-namestring path)
                          :element-type '(unsigned-byte 8))
        (loop for (start . end) in (if supported
                                       extents
                                       (list (cons 0 length)))
              do (setf pos (max pos (* size (floor start size))))
                 (loop while (< pos end)
                       do (file-position in pos)
                          (let ((n (read-sequence buffer in)))
                            (when (zerop n) (return))
                            (unless (%all-zero-p buffer n)
                              (dotimes (i 8)
                                (setf (aref place i)
                                      (ldb (byte 8 (* 8 i)) pos)))
                              (setf crc (crc32c place :crc crc)
                                    crc (crc32c buffer :end n
                                                       :crc crc))))
                          (incf pos size))))
      (values length crc))))

(defun %fingerprint-held-file (file)
  "FILE's fingerprint (%FINGERPRINT-FILE).  Where the system has clones
it is taken of a clone of FILE, made beside it under a name that ends
in .tmp and deleted after: macOS says of a file that is mapped that it
has no holes, and the fingerprint would read every reservation whole,
while its clone shows them (GH #10128).  The caller has flushed the
store's mappings."
  (let ((clone (and (%posix-clones-files-p)
                    (concatenate 'string file ".print.tmp"))))
    (if (and clone (ignore-errors (%posix-clonefile file clone)))
        (unwind-protect (%fingerprint-file clone)
          (ignore-errors
           (%delete-file (uiop:parse-native-namestring clone))))
        (%fingerprint-file file))))

(defun %held-fingerprint (location &key except)
  "=> a list of (NAME LENGTH CRC), sorted by NAME, of the files under
LOCATION that a checkpoint holds, NAME relative to LOCATION.  EXCEPT
leaves names out: a list of them, or a function of one.  A file that
cannot be read is (NAME :GONE NIL)."
  (let ((root (%store-root location)) (prints '()))
    (dolist (file (%held-files location))
      (let ((name (subseq file (length root))))
        (unless (if (functionp except)
                    (funcall except name)
                    (member name except :test #'string=))
          (push (handler-case
                    (if (%posix-openable-file-p file)
                        (multiple-value-bind (length crc)
                            (%fingerprint-held-file file)
                          (list name length crc))
                        (list name :gone nil))
                  (error () (list name :gone nil)))
                prints))))
    (sort prints #'string< :key #'first)))

;;; The count of changes that have no log record (GH #10120; the
;;; checkpoint design, section 8).  tx/unlogged, which no restore
;;; touches, is raised and flushed before such a change; unlogged.dat,
;;; a held file, is raised after it, past the gate.  A checkpoint whose
;;; copy of the second is below the first lacks a change, or has half
;;; of one: no restore is made from it (USABLE-CHECKPOINT).

(defun %unlogged-file (location held)
  (%store-file location (if held "unlogged.dat" "tx/unlogged")))

(defun unlogged-count (location &key held)
  "How many changes without a log record the store at LOCATION has
begun, by tx/unlogged, or with HELD by unlogged.dat, which a
checkpoint copies: LOCATION may be a checkpoint's directory.  0 for a
file that is not there, or that was cut before its first flush."
  (let ((file (%unlogged-file location held))
        (octets (make-byte-vector 8)))
    (if (and (probe-file file)
             (= 8 (with-open-file (in file
                                      :element-type '(unsigned-byte 8))
                    (read-sequence octets in))))
        (deserialize-uint64 octets 0)
        0)))

(defun %write-unlogged (location held count)
  "Make COUNT the count of LOCATION in tx/, flushed, or with HELD in
unlogged.dat, which the caller writes past the gate."
  (let* ((file (%unlogged-file location held))
         (new-p (not (probe-file file)))
         (octets (make-byte-vector 8)))
    (serialize-uint64 octets count 0)
    (when (and held *tripwire-roots*) (%tripwire-check file))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :overwrite
                              :if-does-not-exist :create
                              :element-type '(unsigned-byte 8))
      (write-sequence octets out))
    (unless held
      (%flush-written (%native-path file) :new-p new-p))
    count))

(defun settle-unlogged-count (location)
  "Make the held count of LOCATION the one in its tx/: an open after a
kill, and a restore.  A kill between the two raises left the first
ahead, and every later checkpoint would hold the lower one."
  (let ((count (unlogged-count location)))
    (unless (= count (unlogged-count location :held t))
      (%write-unlogged location t count))
    count))

(defun %counts-changes-p (graph)
  "True when GRAPH is an open store that can take a checkpoint: a make
has none to be behind (a replay at a make), nor has a shadow."
  (and (graph-open-p graph)
       (commit-log graph)
       (not (graph-shadow-p graph))
       t))

(defun call-with-unlogged-change (function graph)
  "Call FUNCTION, which changes GRAPH's files in a way no log record
says and no open does again.  For a store that has a checkpoint: the
count in tx/ is raised and flushed first; the held one after, past the
gate, on every way out; and on a normal return a checkpoint is taken
before this returns, so that none older stands.  The store's
checkpoint lock is held throughout: no checkpoint is taken meanwhile,
and one such change runs at a time.  A store without a checkpoint has
none to be ahead of, and FUNCTION is all that runs: its first
checkpoint will hold the change.  From inside a write of a store that
has a checkpoint no checkpoint can be taken: the change counts, and
the checkpoint that is there is behind it until another is taken (a
view's function may drop a view).  Trap: writers of the store
wait for the checkpoint's copy, which needs the room of the store's
data; a checkpoint that signals leaves the change made, and the one
before it is not restored from until another is taken (GH #10120,
decision 6)."
  (cond
    ((not (%counts-changes-p graph))
     (funcall function))
    ((inside-store-write-p graph)
     ;; No lock can be waited for here: a checkpoint may hold it and
     ;; wait for this thread, so none ends the change.  It counts, and
     ;; a restore from the checkpoint that is there refuses until
     ;; another is taken.  One that is only now begun copies after
     ;; this thread has left the gate, and so holds the change and
     ;; its count (GH #10120; CI run 115).
     (if (or (graph-checkpoint-id graph)
             (checkpoint-pending-id graph))
         (let ((location (location graph)))
           (%write-unlogged location nil
                            (1+ (unlogged-count location)))
           (unwind-protect (funcall function)
             (%write-unlogged location t
                              (unlogged-count location))))
         (funcall function)))
    (t
     (with-recursive-lock-held ((checkpoint-lock graph))
       (if (null (graph-checkpoint-id graph))
           (funcall function)
           (let ((location (location graph)))
             (%write-unlogged location nil
                              (1+ (unlogged-count location)))
             (multiple-value-prog1
                 (unwind-protect (funcall function)
                   (with-store-gate (graph)
                     (%write-unlogged location t
                                      (unlogged-count location))))
               (checkpoint-graph graph))))))))

(defmacro with-unlogged-change ((graph) &body body)
  "BODY as a change of GRAPH that has no log record
(CALL-WITH-UNLOGGED-CHANGE)."
  `(call-with-unlogged-change (lambda () ,@body) ,graph))
