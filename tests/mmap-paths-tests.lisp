;;;; mmap.lisp's paths the main suite never took (GH #604): a refused
;;;; open, the reservation's ceiling, the reservation calls that find
;;;; nothing to do, a failed munmap, and the bounded retry of a write
;;;; that faults (#619).

(in-package #:graph-db/test)

(def-suite mmap-paths-suite
  :description "mmap.lisp: refusals, no-ops, failures and fault retries."
  :in graph-db-suite)

(in-suite mmap-paths-suite)

(defmacro with-mp-file ((mf &key (size 4096)) &body body)
  "BODY with MF mapping a new scratch file of SIZE bytes, unmapped after."
  (let ((path (gensym "PATH")))
    `(let* ((,path (namestring (make-temp-file-name "graph-db-mmap" "dat")))
            (,mf (graph-db::mmap-file ,path :create-p t :size ,size)))
       (unwind-protect (progn ,@body)
         (when (graph-db::m-pointer ,mf)
           (ignore-errors (graph-db::munmap-file ,mf)))
         (ignore-errors (delete-file ,path))))))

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
