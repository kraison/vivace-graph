;;;; tests/perf/lock-waits.lisp -- how long a thread waits for the manager
;;;; lock (GH #10056, #10063).  Not part of RUN-PERF: run alone,
;;;;
;;;;   WRITERS=16 tests/perf/run-bench.sh lock-waits
;;;;
;;;; with LOCK_PLAIN=1 for the lock as it was before #10056,
;;;; LOCK_TRIES=0 for nobody trying, LOCK_TRIERS=N for N threads trying,
;;;; LOCK_PATIENCE=N and LOCK_FLOOR=N for a sleeper's patience,
;;;; LOCK_KEEP=SECONDS for how long the lock is kept for a sleeper,
;;;; DURABILITY=strict, flushed or relaxed for the store's level (GH
;;;; #10077; unset, or an engine without levels: the store's own),
;;;; SECONDS_=N for the length (4), SETTING=NAME for the line's
;;;; label.  WRITERS threads each edit a node of their own; one more
;;;; only begins and ends transactions, as a reader does.  A wait is the
;;;; time from the call of CALL-WITH-TRIED-LOCK to the start of its
;;;; function, for a thread that does not hold the lock.  One line:
;;;; commits a second; the fewest and most commits of one writer; the
;;;; median, 99th and 99.9th centile and longest wait of a writer; the
;;;; reader's 99th centile and longest; how often the lock was handed to a
;;;; sleeper, and how often that lapsed; and the time spent collecting
;;;; garbage, which stops every thread and shows as a longest wait that
;;;; is no lock's doing.
(require :sb-posix)
(asdf:load-system :graph-db/core)
(in-package :graph-db)
(log:config :off)
(defun env (x) (let ((v (sb-posix:getenv x))) (and v (plusp (length v)) v)))
(defun now-ns ()
  (multiple-value-bind (s ns) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* s 1000000000) ns)))
(defvar *waits* nil "A thread's list of its waits, in ns, in a cons.")
;; LOCK_PLAIN: the lock as it was before #10056, SBCL's own wait.  With
;; LOCK_TRIES=0 nobody tries, and a thread still sleeps in the lock's
;; own queue.
(let ((plain (if (env "LOCK_PLAIN")
                 (lambda (lock function)
                   (sb-thread:with-recursive-lock ((tried-lock-mutex lock))
                     (funcall function)))
                 (fdefinition 'call-with-tried-lock))))
  (setf (fdefinition 'call-with-tried-lock)
        (lambda (lock function)
          (if (or (null *waits*)
                  (sb-thread:holding-mutex-p (tried-lock-mutex lock)))
              (funcall plain lock function)
              (let ((asked (now-ns)) (waits *waits*))
                (funcall plain lock
                         (lambda ()
                           (push (- (now-ns) asked) (car waits))
                           (funcall function))))))))
(let* ((d (or (env "TMPDIR") "/tmp"))
       (dir (format nil "~A/graph-db-lw-~D/" d (sb-posix:getpid)))
       (writers (parse-integer (env "WRITERS")))
       (seconds (parse-integer (or (env "SECONDS_") "4")))
       (name (or (env "SETTING") "?")))
  (when (env "LOCK_TRIES") (setf *lock-tries* (parse-integer
    (env "LOCK_TRIES"))))
  (when (env "LOCK_PATIENCE")
    (setf *lock-patience* (parse-integer (env "LOCK_PATIENCE"))))
  (when (env "LOCK_FLOOR")
    (setf *lock-patience-floor* (parse-integer (env "LOCK_FLOOR"))))
  ;; LOCK_KEEP: seconds, or "nil" for a lock kept without limit.
  (when (env "LOCK_KEEP")
    (let ((keep (let ((*read-default-float-format* 'double-float)
                      (*read-eval* nil))
                  (read-from-string (env "LOCK_KEEP")))))
      (assert (or (null keep) (realp keep)) ()
              "LOCK_KEEP is seconds or nil, not ~S" keep)
      (setf *lock-keep* keep)))
  (when (env "LOCK_TRIERS")
    (setf *lock-triers* (parse-integer (env "LOCK_TRIERS"))))
  (setf *system-directory* (concatenate 'string dir "sys/"))
  (ensure-directories-exist *system-directory*)
  (eval '(def-vertex it () ((n :type integer)) :tg))
  ;; A small buffer pool, as WITH-PERF-GRAPH's: the default one is still
  ;; being filled seconds after the open, and its collections stop every
  ;; thread.  And a collection before the clock starts.
  (let* ((level (and (env "DURABILITY")
                     (find-symbol "GRAPH-DURABILITY" :graph-db)
                     (intern (string-upcase (env "DURABILITY")) :keyword)))
         (g (apply #'make-graph :tg (concatenate 'string dir "g/")
                   :buffer-pool-size 4000
                   (and level (list :durability level))))
         (*graph* g)
         (ids (loop repeat writers
                    collect (id (with-transaction () (funcall 'make-it :n 0)))))
         (stop nil)
         (gc-before (progn (sb-ext:gc :full t) sb-ext:*gc-run-time*))
         (counts (make-array (1+ writers) :initial-element 0))
         (waits (make-array (1+ writers) :initial-element nil))
         (threads
           (loop for i from 0 to writers
                 collect
                 (let ((i i) (id (nth i ids)))
                   (sb-thread:make-thread
                    (lambda ()
                      (let ((*graph* g) (*waits* (list nil)))
                        (loop until stop
                              do (if id
                                     (with-transaction ()
                                       (let ((c (copy (lookup-vertex id))))
                                         (setf (slot-value c 'n)
                                               (aref counts i))
                                         (save c)))
                                     (with-transaction () nil))
                                 (incf (aref counts i)))
                        (setf (aref waits i) (car *waits*)))))))))
    (sleep seconds)
    (setf stop t)
    (mapc #'sb-thread:join-thread threads)
    (flet ((ms (ns) (/ ns 1e6)))
      (let* ((w (sort (coerce (loop for i below writers
                                    append (aref waits i))
                              'vector)
                      #'<))
             (n (length w))
             (reader (aref waits writers))
             (per (loop for i below writers collect (aref counts i))))
        (format t "~&W ~9A ~@[~(~A~) ~]writers ~2D: ~6D commits/s; ~
one writer ~D to ~D; ~
wait ms median ~,2F p99 ~,2F p99.9 ~,1F longest ~,1F; reader p99 ~,1F ~
longest ~,1F of ~D; handed ~D; lapsed ~D; gc ~D ms~%"
                name level writers (round (reduce #'+ per) seconds)
                (reduce #'min per) (reduce #'max per)
                (if (plusp n) (ms (aref w (floor n 2))) 0)
                (if (plusp n) (ms (aref w (floor (* n 99) 100))) 0)
                (if (plusp n) (ms (aref w (floor (* n 999) 1000))) 0)
                (if (plusp n) (ms (aref w (1- n))) 0)
                (if reader
                    (let ((sorted (sort (coerce reader 'vector) #'<)))
                      (ms (aref sorted (floor (* (length sorted) 99) 100))))
                    0)
                (if reader (ms (reduce #'max reader)) 0)
                (aref counts writers)
                (tried-lock-handed (lock (transaction-manager g)))
                (tried-lock-lapsed (lock (transaction-manager g)))
                (round (- sb-ext:*gc-run-time* gc-before)
                       (/ internal-time-units-per-second 1000)))))
    (close-graph g :snapshot-p nil))
  (uiop:delete-directory-tree (pathname dir) :validate t
                                             :if-does-not-exist :ignore))
(sb-ext:exit :code 0 :abort t)
