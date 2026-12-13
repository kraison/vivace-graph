;;;; mmap.lisp's paths the main suite never took (GH #604): a refused
;;;; open, the reservation's ceiling, the reservation calls that find
;;;; nothing to do, and a failed munmap.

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
