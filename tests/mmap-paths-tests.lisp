;;;; mmap.lisp's paths the main suite never took (GH #604): a refused
;;;; open, the reservation's ceiling, the reservation calls that find
;;;; nothing to do, a failed munmap, and the bounded retry of a write
;;;; that faults (#619).

(in-package #:graph-db/test)

(def-suite mmap-paths-suite
  :description "mmap.lisp: refusals, no-ops, failures and fault retries."
  :in graph-db-suite)

(in-suite mmap-paths-suite)

(defmacro with-mp-file ((mf &key (size 4096) reservation) &body body)
  "BODY with MF mapping a new scratch file of SIZE bytes, unmapped after."
  (let ((path (gensym "PATH")))
    `(let* ((,path (namestring (make-temp-file-name "graph-db-mmap" "dat")))
            (,mf (graph-db::mmap-file ,path :create-p t :size ,size
                                            :reservation ,reservation)))
       (unwind-protect (progn ,@body)
         (when (graph-db::m-pointer ,mf)
           (ignore-errors (graph-db::munmap-file ,mf)))
         (ignore-errors (delete-file ,path))))))

(test a-file-that-cannot-be-flushed-says-so-and-is-closed
  (with-mp-file (mf)
    (let ((path (namestring (graph-db::m-path mf))) (said nil))
      (handler-bind ((graph-db::flush-failed-warning
                       (lambda (c)
                         (setf said (princ-to-string c))
                         (muffle-warning c))))
        (with-lost-flushes (file (equal file path))
          (graph-db::munmap-file mf :save-p t)))
      (is-true (and said (search path said)) "~S" said)
      (is (null (graph-db::m-pointer mf))))))

(test read-bytes-takes-each-kind-of-value-whole
  "The octets written are the octets read, whatever follows them: the file
and the array readers of a value's length agree."
  (with-mp-file (mf)
    (dolist (value (list nil t 0 -300 (expt 2 100) 1.5 -2.5d0 #\a "" "abc"
                         (make-string 300 :initial-element #\x)
                         :old-bit-vector :key 'car '(1 "b" (2)) '(1 . 2) #(1 2)
                         (uuid:make-v4-uuid) (local-time:now)
                         (coerce '(1.0 2.0) '(simple-array single-float (*)))
                         (coerce '(1 2) '(vector (unsigned-byte 8)))))
      (let ((bytes (if (eq value :old-bit-vector)
                       (coerce '(29 2 0 255) '(vector (unsigned-byte 8)))
                       (graph-db::serialize value))))
        (dotimes (i 8)
          (graph-db::set-byte mf (+ 7 (length bytes) i) 255))
        (dotimes (i (length bytes))
          (graph-db::set-byte mf (+ 7 i) (aref bytes i)))
        (is (equalp bytes (graph-db::read-bytes
                           (graph-db::make-mpointer :mmap mf :loc 7)))
            "~S" value)
        (multiple-value-bind (length header)
            (graph-db::extract-length-mmap
             (graph-db::make-mpointer :mmap mf :loc 7))
          (is (equal (list length header)
                     (multiple-value-list
                      (graph-db::extract-length bytes)))))))))

(test mmap-file-refuses-a-missing-file-without-create-p
  "Without :CREATE-P, a file that does not exist is refused with an
error that says so, and none is made (GH #604).  open(2) would fail
too, but its error would not name the cause."
  (let* ((path (namestring (make-temp-file-name "graph-db-mmap" "dat")))
         (text (handler-case
                   (progn (graph-db::mmap-file path :create-p nil) nil)
                 (error (c) (princ-to-string c)))))
    (is (search "create-p" text))
    (is (null (probe-file path)))))

(test extend-mapped-file-refuses-past-the-reservation
  "Growth past the reservation signals and leaves the file as it was
(GH #604)."
  (with-mp-file (mf)
    (let ((len (graph-db::mapped-file-length mf)))
      (signals error
        (graph-db::extend-mapped-file mf (1+ (graph-db::m-reserved-size mf))))
      (is (= len (graph-db::mapped-file-length mf))))))

(test sync-region-defaults-to-the-whole-file
  "SYNC-REGION with no range syncs the whole file: msync returns 0 (GH
#604)."
  (with-mp-file (mf)
    (graph-db::set-byte mf 10 42)
    (is (eql 0 (graph-db::sync-region mf)))))

;;; Growth (GH #10003).  On Windows each growth maps a view of its own, in
;;; pages of 4 KiB and windows of 64 KiB, so lengths that are no multiple of
;;; either have their own paths.

(test w32-growth-keeps-the-base-and-the-bytes
  "Growth from lengths that are no multiple of a page (#10003)."
  (with-mp-file (mf :size 10000)
    (let ((base (cffi:pointer-address (graph-db::m-pointer mf)))
          (length 10000))
      (graph-db::set-byte mf 9999 1)
      (dolist (more '(100 2000 5000 65536 1 300000))
        (graph-db::extend-mapped-file mf more)
        (incf length more)
        (is (= length (graph-db::mapped-file-length mf)))
        (graph-db::set-byte mf (1- length) 1))
      (is (= base (cffi:pointer-address (graph-db::m-pointer mf))))
      (is (eql 0 (graph-db::sync-region mf)))
      (is (= 7 (count 1 (%file-octets (graph-db::m-path mf))))))))

(test w32-growth-to-the-end-of-the-window
  "The whole reservation can be used, and nothing past it."
  (let ((graph-db::*mmap-min-reservation* 4096))
    (with-mp-file (mf :size 5000 :reservation 300000)
      (is (= 300000 (graph-db::m-reserved-size mf)))
      (graph-db::extend-mapped-file mf 95000)
      (graph-db::extend-mapped-file mf 200000)
      (is (= 300000 (graph-db::mapped-file-length mf)))
      (graph-db::set-byte mf 299999 77)
      (is (= 77 (graph-db::get-byte mf 299999)))
      (signals error (graph-db::extend-mapped-file mf 1))
      (is (= 300000 (graph-db::mapped-file-length mf)))
      (is (= 77 (graph-db::get-byte mf 299999))))))

(test w32-growth-past-four-gigabytes
  "An offset or a length cut to 32 bits would land elsewhere."
  (let* ((far (+ (expt 2 32) 5))
         (farther (+ far 8192)))
    (with-mp-file (mf :reservation (* 5 (expt 2 30)))
      ;; past it, and then on from beyond it
      (graph-db::extend-mapped-file mf (+ (expt 2 32) 4096))
      (graph-db::extend-mapped-file mf 4096)
      (is (= (+ (expt 2 32) 12288) (graph-db::mapped-file-length mf)))
      (graph-db::set-byte mf far 42)
      (graph-db::set-byte mf farther 43)
      (graph-db::set-byte mf 5 7)
      (is (eql 0 (graph-db::sync-region mf)))
      (with-open-file (in (graph-db::m-path mf)
                          :element-type '(unsigned-byte 8))
        (loop for (offset byte) in `((,far 42) (,farther 43) (5 7) (8197 0))
              do (file-position in offset)
                 (is (= byte (read-byte in)) "at ~D" offset))))))

(test w32-readers-during-growth
  "Reads of old offsets go on while the file grows, and none faults."
  (dotimes (run 3)
    (with-mp-file (mf :size 100000 :reservation (* 300 1024 1024))
      (dotimes (i 100000)
        (graph-db::set-byte mf i (mod i 251)))
      (let* ((retries graph-db::*mmap-segv-retries*)
             (stop nil)
             (reads 0)
             (outcome nil)
             (reader (bt:make-thread
                      (lambda ()
                        (setf outcome
                              (handler-case
                                  (loop for i = (random 100000)
                                        until stop
                                        do (unless (= (mod i 251)
                                                      (graph-db::get-byte mf i))
                                             (return (list :wrong i)))
                                           (incf reads)
                                        finally (return :clean))
                                (serious-condition (c) c)))))))
        (unwind-protect
             (dotimes (i 200)
               (graph-db::extend-mapped-file mf (* 1024 1024))
               (graph-db::set-byte mf (1- (graph-db::mapped-file-length mf))
                                   1))
          (setf stop t)
          (bt:join-thread reader))
        (is (eq :clean outcome) "run ~D: ~A" run outcome)
        (is (plusp reads))
        (is (= retries graph-db::*mmap-segv-retries*))))))

;;; What a failure gives back.  A window is up to 16 GiB of address space,
;;; and a lost one is lost for the life of the process.

(defun %w32-call-recording (names function)
  "Call FUNCTION with a function of no arguments that lists the calls so
far of the mapping operations NAMES, oldest first: (NAME RESULT ARGUMENTS),
a pointer as its address."
  (let ((calls '())
        (originals (mapcar #'fdefinition names)))
    (flet ((plain (x) (if (cffi:pointerp x) (cffi:pointer-address x) x)))
      (unwind-protect
           (progn
             (loop for name in names
                   for original in originals
                   do (let ((name name) (original original))
                        (setf (fdefinition name)
                              (lambda (&rest arguments)
                                (let ((result (apply original arguments)))
                                  (push (list name (plain result)
                                              (mapcar #'plain arguments))
                                        calls)
                                  result)))))
             (funcall function (lambda () (reverse calls))))
        (loop for name in names
              for original in originals
              do (setf (fdefinition name) original))))))

(defun %w32-window-given-back-p (calls)
  "True when CALLS are one window reserved and the same one released."
  (and (= 2 (length calls))
       (destructuring-bind ((made base (length)) (gone rc (address released)))
           calls
         (and (eq made 'graph-db::%map-reserve)
              (eq gone 'graph-db::%map-release)
              (eql 0 rc)
              (= base address)
              (= length released)))))

(defmacro %w32-with-refused-file-map (&body body)
  `(let ((original (fdefinition 'graph-db::%map-file)))
     (unwind-protect
          (progn (setf (fdefinition 'graph-db::%map-file)
                       (lambda (base length fd)
                         (declare (ignore base length fd))
                         (error "injected file-map failure")))
                 ,@body)
       (setf (fdefinition 'graph-db::%map-file) original))))

(defun %w32-fail-a-growth (mf length)
  "Grow MF by LENGTH with the mapping refused: only its file gets longer."
  (let ((original (fdefinition 'graph-db::%map-grow)))
    (unwind-protect
         (progn (setf (fdefinition 'graph-db::%map-grow)
                      (lambda (&rest arguments)
                        (declare (ignore arguments))
                        (error "injected growth failure")))
                (signals error (graph-db::extend-mapped-file mf length)))
      (setf (fdefinition 'graph-db::%map-grow) original))))

(test w32-a-growth-that-failed-can-be-repeated
  "Growths that failed left the file longer than what is mapped; the next
one maps it all."
  (with-mp-file (mf :size 100000)
    (graph-db::set-byte mf 99999 1)
    (%w32-fail-a-growth mf 400000)
    (%w32-fail-a-growth mf 300000)
    (is (eql 0 (graph-db::sync-region mf)))
    (graph-db::extend-mapped-file mf 100000)
    (is (= 900000 (graph-db::mapped-file-length mf)))
    (graph-db::set-byte mf 500000 2)
    (graph-db::set-byte mf 899999 3)
    (is (eql 0 (graph-db::sync-region mf)))
    (let ((octets (%file-octets (graph-db::m-path mf))))
      (is (equal '(1 0 2 3) (mapcar (lambda (at) (aref octets at))
                                    '(99999 100000 500000 899999)))))))

(test w32-a-refused-open-gives-its-window-back
  (let ((path (namestring (make-temp-file-name "graph-db-mmap" "dat"))))
    (unwind-protect
         (%w32-call-recording
          '(graph-db::%map-reserve graph-db::%map-release)
          (lambda (calls)
            (%w32-with-refused-file-map
              (signals error (graph-db::mmap-file path :size 4096)))
            (is (%w32-window-given-back-p (funcall calls))
                "~S" (funcall calls))))
      (ignore-errors (delete-file path)))))

(test w32-a-refused-relocation-gives-its-window-back
  (with-mp-file (mf)
    (graph-db::set-byte mf 7 7)
    (let ((base (cffi:pointer-address (graph-db::m-pointer mf)))
          (reserved (graph-db::m-reserved-size mf)))
      (%w32-call-recording
       '(graph-db::%map-reserve graph-db::%map-release)
       (lambda (calls)
         (%w32-with-refused-file-map
           (signals error (graph-db::relocate-vector-segment-mapping
                           mf (* 2 reserved))))
         (is (%w32-window-given-back-p (funcall calls))
             "~S" (funcall calls))))
      (is (= base (cffi:pointer-address (graph-db::m-pointer mf))))
      (is (= reserved (graph-db::m-reserved-size mf)))
      (is (= 7 (graph-db::get-byte mf 7))))))

(test w32-munmap-file-flushes-the-file-when-asked
  "All of the file and none of the window's rest, before it is unmapped."
  (dolist (save-p '(t nil))
    (with-mp-file (mf :size 10000)
      (let ((base (cffi:pointer-address (graph-db::m-pointer mf)))
            (reserved (graph-db::m-reserved-size mf))
            (fd (graph-db::m-fd mf)))
        (%w32-call-recording
         '(graph-db::%map-flush graph-db::%map-release)
         (lambda (calls)
           (graph-db::munmap-file mf :save-p save-p)
           (is (equal `(,@(when save-p
                            `((graph-db::%map-flush 0 (,base 10000 ,fd))))
                        (graph-db::%map-release 0 (,base ,reserved)))
                      (funcall calls)))))))))

(test w32-a-disk-without-sparse-files-is-refused
  "A new store there would take its whole length, 12 GB, on the disk."
  (let ((path (namestring (make-temp-file-name "graph-db-mmap" "dat")))
        (original (fdefinition 'graph-db::%mark-sparse)))
    (unwind-protect
         (flet ((message ()
                  (handler-case
                      (progn (graph-db::mmap-file path :create-p t) nil)
                    (error (c) (princ-to-string c)))))
           (setf (fdefinition 'graph-db::%mark-sparse)
                 (lambda (fd) (declare (ignore fd)) (error "injected")))
           (let ((text (message)))
             (is (search "sparse" text))
             (is (search (file-namestring path) text)))
           (is (null (probe-file path)))
           ;; A file that was there stays, as it was.
           (%w32-octet-file path 1 2 3)
           (is (stringp (message)))
           (is (equalp (%octets 1 2 3) (%file-octets path))))
      (setf (fdefinition 'graph-db::%mark-sparse) original)
      (ignore-errors (delete-file path)))))

(test extend-reservation-in-place-with-nothing-to-do
  "A reservation that already covers the size is left as it is, and a
file no longer mapped has nothing to extend (GH #604)."
  (with-mp-file (mf)
    (let ((reserved (graph-db::m-reserved-size mf))
          (extensions graph-db::*segment-adjacent-extensions*))
      (is (equal '(t :already-covered)
                 (multiple-value-list
                  (graph-db::extend-reservation-in-place mf reserved))))
      (is (= reserved (graph-db::m-reserved-size mf)))
      (is (= extensions graph-db::*segment-adjacent-extensions*))
      (graph-db::munmap-file mf)
      (is (equal '(nil :no-base)
                 (multiple-value-list
                  (graph-db::extend-reservation-in-place
                   mf (* 2 reserved))))))))

(test relocating-within-the-reservation-does-nothing
  "Relocation to a size the reservation already covers moves nothing
(GH #604)."
  (with-mp-file (mf)
    (let ((pointer (cffi:pointer-address (graph-db::m-pointer mf)))
          (reserved (graph-db::m-reserved-size mf))
          (relocations graph-db::*segment-relocations*))
      (is (eq mf (graph-db::relocate-vector-segment-mapping mf reserved)))
      (is (= pointer (cffi:pointer-address (graph-db::m-pointer mf))))
      (is (= reserved (graph-db::m-reserved-size mf)))
      (is (= relocations graph-db::*segment-relocations*)))))

(defun %mp-munmap-outcome (addr)
  "(RC WARNED-P) of %MUNMAP-OR-WARN on ADDR, its warning muffled."
  (let ((warned nil))
    (let ((rc (handler-bind ((warning (lambda (w)
                                        (setf warned t)
                                        (muffle-warning w))))
                (graph-db::%munmap-or-warn addr 4096 "test mapping"))))
      (list rc warned))))

(test munmap-or-warn-reports-a-failure-without-signalling
  "A munmap the kernel refuses, or one that signals, returns -1 and
warns; it never signals (GH #604)."
  ;; An address off a page boundary: munmap(2) returns EINVAL.
  (is (equal '(-1 t) (%mp-munmap-outcome (cffi:make-pointer 1))))
  ;; NIL for the address: SBCL refuses it before the call.  Not tried
  ;; elsewhere, where a foreign call may pass NIL as a null pointer.
  #+sbcl
  (is (equal '(-1 t) (%mp-munmap-outcome nil))))

;;; A write that faults (GH #619).  The fault is injected: a stand-in
;;; whose writes signal this Lisp's memory-fault condition, which the
;;; :AROUND methods on SET-BYTE, SET-WORD and SET-BYTES catch for any
;;; argument.  A real write past the mapping faults the same way.

(defclass mp-faulting-file ()
  ((faults :initarg :faults :accessor mp-faults
           :documentation "How many writes fault before one succeeds;
NIL for every one.")
   (attempts :initform 0 :accessor mp-attempts)))

(defun %mp-fault ()
  "The condition this Lisp signals for a memory fault."
  #+sbcl (make-condition 'sb-kernel::memory-fault-error :address 4096)
  #+ccl (make-condition 'ccl::invalid-memory-access :address 4096
                                                     :write-p t)
  #+ecl (make-condition 'ext:segmentation-violation)
  #-(or sbcl ccl ecl) (make-condition 'storage-condition))

(defun %mp-write (file)
  "One write to FILE: a fault until its FAULTS run out."
  (incf (mp-attempts file))
  (let ((faults (mp-faults file)))
    (when (or (null faults) (<= (mp-attempts file) faults))
      (error (%mp-fault)))
    :written))

(defmethod graph-db::set-byte ((file mp-faulting-file) offset byte)
  (declare (ignore offset byte))
  (%mp-write file))

(defmethod graph-db::set-word ((file mp-faulting-file) offset word)
  (declare (ignore offset word))
  (%mp-write file))

(defmethod graph-db::set-bytes ((file mp-faulting-file) vec offset length)
  (declare (ignore vec offset length))
  (%mp-write file))

(defparameter *mp-writers*
  (list (cons 'graph-db::set-byte
              (lambda (f) (graph-db::set-byte f 0 1)))
        (cons 'graph-db::set-word
              (lambda (f) (graph-db::set-word f 0 1)))
        (cons 'graph-db::set-bytes
              (lambda (f)
                (graph-db::set-bytes f (graph-db::make-byte-vector 1) 0 1))))
  "Each writer with an :AROUND retry, and a call of it.")

(defun %mp-outcome (thunk &optional (seconds 10))
  "What THUNK did, run in a thread of its own: (:RETURNED value),
(:SIGNALLED type), or (:NO-ANSWER) when it has not finished in SECONDS
and is destroyed.  A write that retried for ever would hang the suite."
  (let* ((none (list :no-answer))
         (outcome none)
         (thread (bt:make-thread
                  (lambda ()
                    (setf outcome
                          (handler-case (list :returned (funcall thunk))
                            (serious-condition (c)
                              (list :signalled (type-of c)))))))))
    (loop repeat (* 20 seconds)
          while (eq outcome none)
          do (sleep 0.05))
    (when (eq outcome none)
      (ignore-errors (bt:destroy-thread thread)))
    outcome))

(test a-write-that-keeps-faulting-signals-after-the-retries
  "A write whose every attempt faults is tried *MMAP-FAULT-RETRIES*
times more, then its fault signals in the caller (GH #619)."
  (dolist (writer *mp-writers*)
    (let ((file (make-instance 'mp-faulting-file :faults nil))
          (before graph-db::*mmap-segv-retries*))
      (is (equal (list :signalled (type-of (%mp-fault)))
                 (%mp-outcome (lambda () (funcall (cdr writer) file))))
          "~A did not signal its fault" (car writer))
      (is (= (1+ graph-db::*mmap-fault-retries*) (mp-attempts file))
          "~A tried ~D times" (car writer) (mp-attempts file))
      (is (= graph-db::*mmap-fault-retries*
             (- graph-db::*mmap-segv-retries* before))))))

(test a-write-whose-fault-clears-is-retried
  "A write that faults and then succeeds returns its value: the retry
the backstop is for (GH #619)."
  (dolist (writer *mp-writers*)
    (let ((file (make-instance 'mp-faulting-file :faults 2)))
      (is (equal '(:returned :written)
                 (%mp-outcome (lambda () (funcall (cdr writer) file))))
          "~A did not return" (car writer))
      (is (= 3 (mp-attempts file))))))
