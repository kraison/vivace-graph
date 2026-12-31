;;;; tests/store-flush-tests.lisp -- a store that is whole on the disk
;;;; when its marker is gone, and a marker that knows its boot
;;;; (GH #10118; docs/superpowers/specs/2026-12-31-checkpoints-design.md,
;;;; sections 0, 6, 9 and 16).
;;;;
;;;; A flush cannot be seen by a test, so the two primitives every flush
;;;; goes through are swapped for ones that note their path first.

(in-package #:graph-db/test)

(def-suite store-flush-suite
  :description "What is flushed, in which order, and what a marker says."
  :in graph-db-suite)

(in-suite store-flush-suite)

(defun %sf-call-with-flushes (note thunk)
  "Run THUNK with both flush primitives calling NOTE, with :FILE or
:DIRECTORY and the path, before they flush."
  (let ((file (fdefinition 'graph-db::%posix-fsync-file))
        (directory (fdefinition 'graph-db::%posix-fsync-directory)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%posix-fsync-file)
                 (lambda (path)
                   (funcall note :file path)
                   (funcall file path))
                 (fdefinition 'graph-db::%posix-fsync-directory)
                 (lambda (path)
                   (funcall note :directory path)
                   (funcall directory path)))
           (funcall thunk))
      (setf (fdefinition 'graph-db::%posix-fsync-file) file
            (fdefinition 'graph-db::%posix-fsync-directory) directory))))

(defmacro with-flushes-recorded ((var) &body body)
  "BODY with each flush pushed onto VAR as (:FILE PATH) or
(:DIRECTORY PATH), the newest first."
  `(%sf-call-with-flushes
    (lambda (kind path) (push (list kind (namestring path)) ,var))
    (lambda () ,@body)))

(defmacro with-failing-flush ((substring) &body body)
  "BODY with a flush of a path that holds SUBSTRING signalling."
  `(%sf-call-with-flushes
    (lambda (kind path)
      (declare (ignore kind))
      (when (search ,substring (namestring path))
        (error "a flush made to fail: ~A" path)))
    (lambda () ,@body)))

(defun %sf-touch (root name)
  "Make the file NAME, a relative path, under ROOT, with one line."
  (let ((file (concatenate 'string root name)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede)
      (write-line "x" out))
    file))

(defun %sf-relative (root paths)
  "PATHS without ROOT in front, in their order."
  (mapcar (lambda (path)
            (let ((path (namestring path)))
              (if (and (>= (length path) (length root))
                       (string= root path :end2 (length root)))
                  (subseq path (length root))
                  path)))
          paths))

(defparameter *sf-names*
  '("heap.dat" ".dirty" "vertex/table.dat" "applied-ops/config.dat"
    "tx/log-1.vgl" "txn-log/snap-1" "checkpoints/0001/heap.dat"
    "deep/tx/kept.dat")
  "A store's directory in small: held and unheld names.")

(defparameter *sf-held*
  '("applied-ops/config.dat" "deep/tx/kept.dat" "heap.dat"
    "vertex/table.dat")
  "The names of *SF-NAMES* that a checkpoint holds, sorted.")

(defun %sf-populate (root)
  (dolist (name *sf-names*) (%sf-touch root name)))

(test the-walk-holds-all-but-the-unheld-names
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sf-populate root)
      (multiple-value-bind (files directories)
          (graph-db::%held-files root)
        (is (equal *sf-held*
                   (sort (%sf-relative root files) #'string<)))
        (let ((relative (%sf-relative root directories)))
          (is (equal "" (car (last relative)))
              "the store's own directory comes last: ~S" relative)
          (is (equal '("applied-ops/" "deep/" "deep/tx/" "vertex/")
                     (sort (butlast (copy-list relative)) #'string<)))
          (is (< (position "deep/tx/" relative :test #'equal)
                 (position "deep/" relative :test #'equal))
              "a directory comes after those inside it"))))))

(test the-walk-takes-a-location-without-its-last-slash
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sf-populate root)
      (is (equal *sf-held*
                 (sort (%sf-relative
                        root (graph-db::%held-files
                              (string-right-trim "/" root)))
                       #'string<))))))

(test the-flush-reaches-every-held-file-then-every-directory
  (with-temp-directory (dir)
    (let ((root (namestring dir)) (events '()))
      (%sf-populate root)
      (is (= 4 (with-flushes-recorded (events)
                 (graph-db::flush-store-files root))))
      (let* ((events (reverse events))
             (first-directory (position :directory events :key #'first)))
        (is (equal *sf-held*
                   (sort (%sf-relative
                          root
                          (mapcar #'second
                                  (subseq events 0 first-directory)))
                         #'string<)))
        (is (every (lambda (e) (eq :directory (first e)))
                   (subseq events first-directory))
            "no file is flushed after a directory: ~S" events)
        (is (= 5 (- (length events) first-directory)))
        (is (equal (list :directory root) (car (last events))))))))

(test the-walk-passes-a-file-that-went-away
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (gone (concatenate 'string root "heap.dat")))
      (%sf-populate root)
      (is (= 3 (%sf-call-with-flushes
                (lambda (kind path)
                  (declare (ignore kind))
                  (when (equal (namestring path) gone)
                    (delete-file gone)))
                (lambda () (graph-db::flush-store-files root))))))))

#-win32
(test the-walk-does-not-follow-a-link-to-a-directory
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sf-populate root)
      (uiop:run-program (list "ln" "-s" root
                              (concatenate 'string root "loop")))
      (multiple-value-bind (files directories)
          (graph-db::%held-files root)
        (is (member "loop" (%sf-relative root files) :test #'equal))
        (is (= 5 (length directories)))))))

(test a-flush-error-goes-on-to-the-caller
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sf-populate root)
      (signals error
        (with-failing-flush ("vertex")
          (graph-db::flush-store-files root))))))

(test a-written-file-is-flushed-and-a-new-one-with-its-directory
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (file (%sf-touch root "a.dat"))
           (events '()))
      (with-flushes-recorded (events)
        (graph-db::%flush-written file))
      (is (equal (list (list :file file)) events))
      (setf events '())
      (with-flushes-recorded (events)
        (graph-db::%flush-written file :new-p t))
      (is (equal (list (list :file file) (list :directory root))
                 (reverse events))))))

;;; The marker and its kinds (spec 6; the plan's task 3).

(defun %sf-marker (root)
  (concatenate 'string root ".dirty"))

(defun %sf-write-octets (file octets)
  (with-open-file (out file :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

(test a-marker-of-this-boot-reads-as-a-kill
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (is (eq :clean (graph-db:store-stop-kind root)))
      (with-cj-boot ("boot-a")
        (is (equal (%sf-marker root)
                   (namestring (graph-db::%write-marker root))))
        (is (eq :killed (graph-db:store-stop-kind root))))
      (with-cj-boot ("boot-b")
        (is (eq :power-loss (graph-db:store-stop-kind root)))))))

(test a-machine-without-an-identity-reads-as-a-power-loss
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (with-cj-boot (nil) (graph-db::%write-marker root))
      (with-cj-boot ("boot-a")
        (is (eq :power-loss (graph-db:store-stop-kind root))))
      (with-cj-boot (nil)
        (is (eq :power-loss (graph-db:store-stop-kind root))))
      (with-cj-boot ("boot-a") (graph-db::%write-marker root))
      (with-cj-boot (nil)
        (is (eq :power-loss (graph-db:store-stop-kind root)))))))

(test an-older-engine-s-marker-reads-as-a-kill
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%oh-leave-marker root)
      (with-cj-boot ("boot-a")
        (is (eq :killed (graph-db:store-stop-kind root))))
      (with-cj-boot (nil)
        (is (eq :killed (graph-db:store-stop-kind root)))))))

(test a-marker-that-cannot-be-read-reads-as-a-kill
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (dolist (octets (list #()
                            (map 'vector #'char-code "#<")
                            (map 'vector #'char-code
                                 (format nil "12~%#<"))
                            (map 'vector #'char-code
                                 (format nil "12~%(1 2"))
                            (make-array 4096 :initial-element #xFF)))
        (%sf-write-octets (%sf-marker root) octets)
        (with-cj-boot ("boot-a")
          (is (eq :killed (graph-db:store-stop-kind root))
              "a marker of ~D octets" (length octets)))))))

(test a-marker-s-identity-is-never-evaluated
  (with-temp-directory (dir)
    (let ((root (namestring dir))
          (flag (intern "*SF-READ-EVAL-RAN*" :graph-db/test)))
      (setf (symbol-value flag) nil)
      (%sf-write-octets
       (%sf-marker root)
       (map 'vector #'char-code
            (format nil "12~%#.(setf graph-db/test::*sf-read-eval-ran* t)")))
      (with-cj-boot ("boot-a")
        (is (eq :killed (graph-db:store-stop-kind root))))
      (is-false (symbol-value flag)))))

(test a-log-in-doubt-comes-before-the-marker
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sf-touch root (concatenate 'string "tx/"
                                   graph-db::*log-in-doubt-name*))
      (is (eq :log-in-doubt (graph-db:store-stop-kind root)))
      (with-cj-boot ("boot-a") (graph-db::%write-marker root))
      (is (eq :log-in-doubt (graph-db:store-stop-kind root))))))

(test the-marker-is-flushed-with-its-directory
  (with-temp-directory (dir)
    (let ((root (namestring dir)) (events '()))
      (with-flushes-recorded (events)
        (graph-db::%write-marker root))
      (is (equal (list (list :file (%sf-marker root))
                       (list :directory root))
                 (reverse events))))))

(test a-marker-holds-the-time-and-the-boot
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (with-cj-boot ("boot-a") (graph-db::%write-marker root))
      (with-open-file (in (%sf-marker root))
        (is (integerp (read in)))
        (is (equal "boot-a" (read in))))
      (multiple-value-bind (present identity line-p)
          (graph-db::%read-marker root)
        (is-true present)
        (is (equal "boot-a" identity))
        (is-true line-p)))))

(test a-memory-graph-s-marker-holds-the-boot
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (with-cj-boot ("boot-a") (graph-db::%write-dirty-marker root))
      (with-cj-boot ("boot-b")
        (is (eq :power-loss (graph-db:store-stop-kind root)))))))
