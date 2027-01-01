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
  ;; The entries from outside, ever: what a checkpoint compares to
  ;; know that nothing was written since the last one.
  (passes 0 :type fixnum))

(defvar *gates-entered* '()
  "The gates this thread is past.")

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

(defun %gate-try-enter (gate)
  "Count this thread past GATE unless it is closed.  => true when
counted.  The caller holds interrupts off."
  (holding-off-interrupts
    (bt:with-lock-held ((store-gate-lock gate))
      (unless (store-gate-closed-by gate)
        (incf (store-gate-inside gate))
        (incf (store-gate-passes gate))
        t))))

(defun %gate-leave (gate)
  (bt:with-lock-held ((store-gate-lock gate))
    (when (zerop (decf (store-gate-inside gate)))
      (%gate-wake #+sbcl (store-gate-drained gate) #-sbcl nil))))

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
     (let ((entered nil))
       (%gate-surely
           ((loop
              (when (%gate-try-enter gate)
                (setf entered t)
                (return))
              ;; The wait is open to interrupts and time limits.
              (%gate-openly
                (%gate-wait gate #+sbcl (store-gate-opened gate)
                                 #-sbcl nil
                            (lambda () (store-gate-closed-by gate)))))
            (%gate-openly
              (let ((*gates-entered* (cons gate *gates-entered*)))
                (funcall function))))
         (when entered
           (%gate-leave gate)))))))

(defun call-with-store-gate (function graph)
  "Call FUNCTION past GRAPH's gate (%CALL-WITH-GATE)."
  (%call-with-gate function (graph-gate graph)))

(defmacro with-store-gate ((graph) &body body)
  "BODY past GRAPH's gate: it may write the store's held files.  Enter
it before the manager's lock and before any lock of one structure
(docs/codebase-notes.md)."
  `(call-with-store-gate (lambda () ,@body) ,graph))

(defun open-store-gate (gate)
  "Let the writers that wait at GATE go on."
  (holding-off-interrupts
    (bt:with-lock-held ((store-gate-lock gate))
      (setf (store-gate-closed-by gate) nil)
      (%gate-wake #+sbcl (store-gate-opened gate) #-sbcl nil)))
  gate)

(defun close-store-gate (gate)
  "Close GATE and wait for the writers past it: on return no thread
writes the store's held files until OPEN-STORE-GATE.  Another closer
is waited for first.  From a thread that is past GATE, signals
CHECKPOINT-INSIDE-WRITE-ERROR.  A wait that is cut leaves GATE open."
  (when (member gate *gates-entered* :test #'eq)
    (error 'checkpoint-inside-write-error))
  (let ((me (bt:current-thread)) (closed nil) (drained nil))
    (flet ((try-close ()
             (holding-off-interrupts
               (bt:with-lock-held ((store-gate-lock gate))
                 (unless (store-gate-closed-by gate)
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
                           (lambda () (store-gate-closed-by gate)))))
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
