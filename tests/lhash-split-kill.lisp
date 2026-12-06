;;;; tests/lhash-split-kill.lisp -- the writer and the checker of
;;;; tests/lhash-split-kill.sh (GH #543): a process is killed at a
;;;; chosen store inside a linear hash's split, and the next process
;;;; looks for every entry.  Not a FiveAM test: a kill needs a process
;;;; of its own.
;;;;
;;;; Environment: LK_ROOT, a scratch directory; LK_MODE, write or
;;;; check; LK_STOP, the store of a split to stop at, counted from 1;
;;;; LK_ENTRIES, for the checker, how many entries the writer had put.

(require :asdf)
(unless (find-package :ql)
  (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                (user-homedir-pathname))))
    (when (probe-file setup) (load setup))))
(asdf:load-system :graph-db/core)

(in-package :graph-db)

(log:config :error)

(defvar *lk-stop* nil
  "The store of a split at which the writer stops, or NIL.")
(defvar *lk-stores* 0)
(defvar *lk-entries* 0)

(defun lk-store ()
  "Called before and after each store a split makes.  At store
*LK-STOP* the writer says how many entries it has put and waits to
be killed, inside the split and holding its locks."
  (when (and *lk-stop* *rehashing-bucket*
             (= (incf *lk-stores*) *lk-stop*))
    (format t "STOPPED ~D~%" *lk-entries*)
    (finish-output)
    (loop (sleep 1000))))

;; The table's struct.dat names these two, so the checker loads this
;; file too.
(defun lk-serialize-key (file key offset)
  (lk-store)
  (prog1 (serialize-key file key offset)
    (lk-store)))

(defun lk-serialize-value (file value offset)
  (lk-store)
  (prog1 (serialize-uint64 file value offset)
    (lk-store)))

(defun lk-key (i)
  "A key for the number I, the same in every process."
  (let ((key (make-array 16 :element-type '(unsigned-byte 8)))
        (x (+ 12345 (* 7919 i))))
    (dotimes (j 16 key)
      (setf x (mod (+ (* x 1103515245) 12345) 4294967296)
            (aref key j) (ldb (byte 8 16) x)))))

(defun lk-write (root)
  "Put the entries 0, 1, 2 ... into a small-bucketed table until the
split's store *LK-STOP* stops it; DONE when forty went in first."
  (let ((h (make-lhash :location root :buckets 2 :bucket-size 4
                       :key-serializer 'lk-serialize-key
                       :value-serializer 'lk-serialize-value))
        (split (fdefinition 'set-lhash-next-split))
        (level (fdefinition 'set-lhash-level)))
    ;; The split pointer's and the level's stores are stops too.
    (setf (fdefinition 'set-lhash-next-split)
          (lambda (lhash value) (lk-store) (funcall split lhash value))
          (fdefinition 'set-lhash-level)
          (lambda (lhash value) (lk-store) (funcall level lhash value)))
    (setf *lk-stop* (parse-integer (uiop:getenv "LK_STOP")))
    (dotimes (i 40)
      ;; Counted before its insert: a split starts with its key in.
      (setf *lk-entries* (1+ i))
      (lhash-insert h (lk-key i) i))
    (format t "DONE ~D~%" *lk-stores*)
    (finish-output)))

(defun lk-check (root)
  "Open the killed table and print one line: how many of the
writer's entries it lacks, and how many a walk finds that it should
not hold or holds twice."
  (let* ((n (parse-integer (uiop:getenv "LK_ENTRIES")))
         (h (open-lhash root))
         (lost (loop for i below n
                     count (not (eql i (lhash-get h (lk-key i))))))
         (seen (make-hash-table))
         (strays 0))
    (map-lhash (lambda (pair)
                 (let ((i (cdr pair)))
                   (if (and (integerp i) (< -1 i n)
                            (equalp (car pair) (lk-key i))
                            (not (gethash i seen)))
                       (setf (gethash i seen) t)
                       (incf strays))))
               h)
    (format t "CHECK entries=~D lost=~D walked=~D strays=~D~%"
            n lost (hash-table-count seen) strays)
    (finish-output)
    (close-lhash h)))

(let ((root (uiop:getenv "LK_ROOT")))
  (if (equal (uiop:getenv "LK_MODE") "check")
      (lk-check root)
      (lk-write root)))
(uiop:quit 0)
