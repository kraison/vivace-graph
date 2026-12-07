(in-package :graph-db)

;;;
;;; Transaction replication logs exhaustively partition the set of all
;;; transactions applied to the graph. Therefore if transaction log L1
;;; starts with transaction id 10 and transaction log L2 starts with
;;; transaction id 20, log L1 has a maximum transaction id range of 10
;;; through 20.
;;;
;;; The goal of log streaming is to catch a slave up with all the
;;; transactions applied since some particular transaction id ID.
;;;
;;; Streaming logs to a slave, therefore, means locating the log with
;;; a range that overlaps the desired transaction and streaming it
;;; starting from that transaction, then streaming all subsequent logs
;;; in their entirety.
;;;

(defun all-replication-logs (graph)
  (let ((files
         (directory
          (merge-pathnames "replication-*.log"
                           (persistent-transaction-directory graph)))))
    (sort files #'string< :key 'pathname-name)))

(defun parse-replication-log-name (replication-log)
  ;; File format is "replication-<hex transaction id>.log"
  (let ((name (pathname-name replication-log)))
    (when (search "replication-" name)
      (let ((start (length "replication-")))
        (parse-integer name :start start :radix 16)))))


(defun minimum-transaction-id (replication-log)
  (or (parse-replication-log-name replication-log)
      ;; FIXME: Could slurp out the first tx-header packet from the
      ;; file
      (error "Cannot determine minimum transaction id of ~A"
             replication-log)))

(defun replication-log-ranges (replication-logs)
  (let* ((starts (mapcar 'minimum-transaction-id replication-logs))
         (ends (append (mapcar '1- (rest starts))
                       (list most-positive-fixnum))))
    (mapcar 'cons starts ends )))

(defun ranges-overlap-p (range1 range2)
  (destructuring-bind (start1 . end1)
      range1
    (destructuring-bind (start2 . end2)
        range2
      (and (<= start1 end2)
           (<= start2 end1)))))

(defun applicable-replication-logs (transaction-id graph)
  "Return a list of replication log pathnames that may have records at
  and past TRANSACTION-ID."
  (let* ((logs (all-replication-logs graph))
         (ranges (replication-log-ranges logs))
         (target (cons transaction-id most-positive-fixnum)))
    (loop for log in logs
         for range in ranges
         when (ranges-overlap-p range target)
         collect log)))

(defun read-stream-packet (stream)
  (read-uint64-sized-vector stream))

(defun stream-replication-log (socket replication-log minimum-transaction-id)
  "Send SOCKET the transactions of REPLICATION-LOG having a
transaction-id equal to or higher than MINIMUM-TRANSACTION-ID, each only
when all of it is there.  => true when the log ends with a whole one,
NIL when part of another follows (GH #547)."
  (with-open-file (stream replication-log :element-type '(unsigned-byte 8))
    (loop
      (let* ((header (make-tx-header-vector))
             (end (read-sequence header stream)))
        (when (< end +tx-header-size+)
          (return (zerop end)))
        (let* ((tx-header (deserialize-tx-header-vector header))
               (size (write-size tx-header)))
          (if (< (transaction-id tx-header) minimum-transaction-id)
              (file-position stream (+ (file-position stream) size))
              (let ((writes (make-byte-vector size)))
                (when (< (read-sequence writes stream) size)
                  (return nil))
                (write-packet header socket)
                (write-packet writes socket))))))))

(defgeneric stream-logged-transactions (graph session)
  (:method (graph session)
    (let* ((minimum-transaction-id (1+ (highest-transaction-id session)))
           (logs (applicable-replication-logs minimum-transaction-id
                                              graph)))
      (log:debug "Streaming ~A to ~A" logs session)
      (loop for (log . later) on logs
            for whole-p = (stream-replication-log (socket session) log
                                                  minimum-transaction-id)
            ;; Part of a transaction at the end of the last log is being
            ;; appended, and SESSION's mailbox will bring it.  In an
            ;; older log a killed master left it, and going on would
            ;; drop that transaction (GH #547, #551).
            unless (or whole-p (null later))
              do (error "~A ends part way through a transaction" log)))))
