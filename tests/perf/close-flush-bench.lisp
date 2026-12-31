;;;; tests/perf/close-flush-bench.lisp -- what an open and a close cost,
;;;; and a commit across the clock's blocks (GH #10118).  Not part of
;;;; RUN-PERF: run alone, against any checkout, with
;;;;
;;;;   tests/perf/close-flush-bench.sh CHECKOUT
;;;;
;;;; Env: DIR, the scratch root.  Three lines, each a name and seconds:
;;;;  open-close          the mean of 20 opens and closes of a clean
;;;;                      store of 40,000 vertices with a view and an
;;;;                      index
;;;;  close-after-writes  the close after 2,000 one-vertex commits
;;;;  commits             12,288 one-vertex commits at :RELAXED: three
;;;;                      blocks of the clock, the log's flush left out
(require :sb-posix)
(asdf:load-system :graph-db/core)
(in-package :graph-db)
(log:config :off)
(defun now ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1d0)))
(defmacro seconds (&body body)
  `(let ((start (now))) ,@body (- (now) start)))
(defun line (name seconds)
  (format t "~&~20A ~9,4F~%" name seconds)
  (finish-output))

(let* ((root (or (sb-posix:getenv "DIR") (error "DIR is not set")))
       (place (concatenate 'string root "g/"))
       (note (make-string 120 :initial-element #\n)))
  (setf *system-directory* (concatenate 'string root "sys/"))
  (ensure-directories-exist *system-directory*)
  (eval '(def-vertex cf-person ()
          ((name :type string) (age :type integer :index t)
           (note :type string))
          :cf))
  (eval '(def-view cf-by-age :lessp (cf-person :cf)
          (:map (lambda (p) (yield (slot-value p 'age) nil)))))
  (flet ((add (g from count per)
           (let ((*graph* g) (i from) (end (+ from count)))
             (loop while (< i end)
                   do (with-transaction ()
                        (dotimes (k (min per (- end i)))
                          (funcall 'make-cf-person
                                   :name (format nil "p ~D" i)
                                   :age (mod i 90) :note note)
                          (incf i))))))
         (reopen ()
           (open-graph :cf place :buffer-pool-size 2000
                           :durability :relaxed)))
    (let ((g (make-graph :cf place :buffer-pool-size 2000
                             :durability :relaxed)))
      (add g 0 40000 1000)
      (close-graph g :snapshot-p nil))
    (sb-ext:gc :full t)
    (line "open-close"
          (/ (seconds (dotimes (k 20)
                        (close-graph (reopen) :snapshot-p nil)))
             20))
    (let ((g (reopen)))
      (add g 40000 2000 1)
      (line "close-after-writes"
            (seconds (close-graph g :snapshot-p nil))))
    (let ((g (reopen)))
      (line "commits" (seconds (add g 42000 12288 1)))
      (close-graph g :snapshot-p nil))))
