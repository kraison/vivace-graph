;;;; tests/perf/checkpoint-bench.lisp -- what a checkpoint costs a store
;;;; and its users (GH #10119).  Not part of RUN-PERF: run alone,
;;;; against any checkout that has CHECKPOINT-GRAPH, with
;;;;
;;;;   tests/perf/checkpoint-bench.sh CHECKOUT
;;;;
;;;; Env: DIR, the scratch root; NODES, how many (500000).  Lines, each
;;;; a name and a number:
;;;;  data-mib           the octets a checkpoint copies, in MiB
;;;;  held               seconds from the gate's close to its opening:
;;;;                     how long a writer waits
;;;;  whole              seconds of the whole call
;;;;  readers-meanwhile  reading transactions that four threads
;;;;                     completed while the gate was closed
;;;;  idle               seconds of a second call with nothing written
(require :sb-posix)
(asdf:load-system :graph-db/core)
(in-package :graph-db)
(log:config :off)
(defun now ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1d0)))
(defmacro seconds (&body body)
  `(let ((start (now))) ,@body (- (now) start)))
(defun line (name number)
  (format t "~&~20A ~12,4F~%" name number)
  (finish-output))

(let* ((root (or (sb-posix:getenv "DIR") (error "DIR is not set")))
       (nodes (parse-integer (or (sb-posix:getenv "NODES") "500000")))
       (place (concatenate 'string root "g/"))
       (note (make-string 120 :initial-element #\n)))
  (setf *system-directory* (concatenate 'string root "sys/"))
  (ensure-directories-exist *system-directory*)
  (eval '(def-vertex cb-person ()
          ((name :type string) (age :type integer :index t)
           (note :type string))
          :cb))
  (let* ((g (make-graph :cb place :buffer-pool-size 2000
                            :durability :relaxed))
         (*graph* g)
         (ids '()))
    (let ((i 0))
      (loop while (< i nodes)
            do (with-transaction ()
                 (dotimes (k (min 1000 (- nodes i)))
                   (let ((person (funcall 'make-cb-person
                                          :name (format nil "p ~D" i)
                                          :age (mod i 90) :note note)))
                     (when (< (length ids) 64)
                       (push (id person) ids)))
                   (incf i)))))
    (sb-ext:gc :full t)
    (line "data-mib" (/ (%held-octets place) 1048576d0))
    (let* ((closed-at nil) (opened-at nil)
           (copying nil) (stop nil)
           (counts (list 0 0 0 0))
           (readers
             (loop for cell on counts
                   for k from 0
                   collect
                   (let ((cell cell) (mine (nthcdr (* k 16) ids)))
                     (sb-thread:make-thread
                      (lambda ()
                        (let ((*graph* g) (at mine))
                          (loop until stop
                                do (with-transaction ()
                                     (lookup-vertex (car at)))
                                   (setf at (or (cdr at) mine))
                                   (when copying
                                     (incf (car cell)))))))))))
      (sleep 0.5)
      (let* ((*checkpoint-cut*
               (lambda (step)
                 (case step
                   (1 (setf closed-at (now)))
                   (2 (setf copying t))
                   (4 (setf copying nil))
                   (5 (setf opened-at (now))))))
             (whole (seconds (checkpoint-graph g))))
        (setf stop t)
        (mapc #'sb-thread:join-thread readers)
        (line "held" (- opened-at closed-at))
        (line "whole" whole)
        (line "readers-meanwhile" (reduce #'+ counts))))
    (line "idle" (seconds (checkpoint-graph g)))
    (close-graph g :snapshot-p nil)))
