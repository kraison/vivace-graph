;;;; What an open of a commit log costs for the octets the log holds:
;;;; it reads every segment through (GH #10080; the plan's task 2).

(in-package #:graph-db/perf-test)

(defun %lo-fill (dir octets body-size)
  "A closed commit log in DIR with OCTETS of records, each with a body of
BODY-SIZE octets.  => how many records."
  (let* ((log (graph-db::open-commit-log dir))
         (body (graph-db::make-byte-vector body-size))
         (count (ceiling octets (+ 21 body-size))))
    (fill body 7)
    (loop with crc = (graph-db::crc32c body)
          for id from 1 to count
          do (graph-db::commit-log-append log id body crc))
    (graph-db::close-commit-log log)
    count))

(defun bench-log-open ()
  "Seconds to open a commit log that holds 64 MiB of records with bodies
of 150 octets, and of 1,000."
  (dolist (size '(150 1000))
    (with-temp-directory (dir)
      (let ((count (%lo-fill dir (scale (* 64 1024 1024)) size))
            (log nil))
        (collect-garbage)
        (timed-seconds ((format nil "log-open-~D" size))
          (setf log (graph-db::open-commit-log dir)))
        (unwind-protect
             (assert (= count (graph-db::commit-log-highest-id log)))
          (graph-db::close-commit-log log))))))
