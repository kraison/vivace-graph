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

(defun skip-octets (stream count buffer)
  "Read past COUNT octets of STREAM.  => true when they were all there.
Faster than FILE-POSITION, which drops what STREAM has read ahead."
  (loop until (zerop count)
        do (let ((n (read-sequence buffer stream
                                   :end (min count (length buffer)))))
             (when (zerop n)
               (return nil))
             (decf count n))
        finally (return t)))

;; A test holds it up; ECL would compile a same-file call directly.
(declaim (notinline stream-replication-log))
(defun stream-replication-log (socket replication-log minimum-transaction-id)
  "Send SOCKET the transactions of REPLICATION-LOG having a
transaction-id equal to or higher than MINIMUM-TRANSACTION-ID, each only
when all of it is there.  => true when the log ends with a whole one,
NIL when part of another follows (GH #547)."
  (with-open-file (stream replication-log :element-type '(unsigned-byte 8))
    (let ((buffer (make-byte-vector 65536)))
      (loop
        (let* ((header (make-tx-header-vector))
               (end (read-sequence header stream)))
          (when (< end +tx-header-size+)
            (return (zerop end)))
          (let* ((tx-header (deserialize-tx-header-vector header))
                 (size (write-size tx-header)))
            (if (< (transaction-id tx-header) minimum-transaction-id)
                (skip-octets stream size buffer)
                (let ((writes (if (past-end-p stream size)
                                  (return nil)
                                  (make-byte-vector size))))
                  (when (< (read-sequence writes stream) size)
                    (return nil))
                  (write-packet header socket)
                  (write-packet writes socket)))))))))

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
            ;; older log a killed master left it and its recovery did not
            ;; complete it: going on would drop it (GH #547, #551).
            unless (or whole-p (null later))
              do (error "~A ends part way through a transaction" log)))))

;;; A killed master's log, or a killed peer's feed.  A commit renames its
;;; .txn file, then appends the same octets here, so a kill can leave that
;;; file with none of them logged, or some (GH #551, #555; the order is
;;; docs/tla/SlaveCatchup.tla's).

(defun read-entry-header (stream header buffer)
  "Read into HEADER the header of the next transaction of STREAM, a
replication log, past the op's identity in a peer's.  => how many octets
that took, or NIL when they are not all there."
  (flet ((next-header-p ()
           (= (read-sequence header stream) +tx-header-size+)))
    (cond ((not (next-header-p))
           nil)
          ((/= (aref header 9) +peer-meta-type-code+)
           +tx-header-size+)
          ((and (skip-octets stream
                             (- +peer-meta-packet-size+ +tx-header-size+)
                             buffer)
                (next-header-p))
           (+ +peer-meta-packet-size+ +tx-header-size+)))))

(defun replication-log-end (stream)
  "Where the last whole transaction of STREAM, a replication log, ends,
and its id: 0 and NIL when there is none."
  (let ((header (make-tx-header-vector))
        (buffer (make-byte-vector 65536))
        (end 0)
        (id nil))
    (loop
      (let* ((head-size (read-entry-header stream header buffer))
             (tx-header (deserialize-tx-header-vector header))
             (size (write-size tx-header)))
        (unless (and head-size (skip-octets stream size buffer))
          (return (values end id)))
        (incf end (+ head-size size))
        (setf id (transaction-id tx-header))))))

(defun older-feed-p (graph)
  "True when an engine before the commit log left GRAPH a replication
log that holds something: a master's or a peer's.  It made an empty one
at each open of any store (GH #10114)."
  (some (lambda (log) (plusp (%file-size log)))
        (all-replication-logs graph)))

;; A test counts its calls; ECL would compile a same-file call directly.
(declaim (notinline read-older-feed-end))
(defun read-older-feed-end (graph)
  (or (loop for log in (reverse (all-replication-logs graph))
            thereis (with-open-file (stream log
                                            :element-type '(unsigned-byte 8))
                      (nth-value 1 (replication-log-end stream))))
      0))

(defun older-feed-end (graph)
  "The last id in the replication logs that an older engine left GRAPH,
or 0.  The commit log goes on above it.  A store with a commit log
writes them at its open alone, and reads them through once (GH #10110)."
  (if (commit-log graph)
      (or (older-feed-end-cache graph)
          (setf (older-feed-end-cache graph) (read-older-feed-end graph)))
      (read-older-feed-end graph)))

(defun retire-older-logs (graph log mark keep)
  "Delete the replication logs that an older engine left GRAPH and that
hold nothing above the id MARK, the oldest first, while what is kept at
or below MARK, of them and of LOG, GRAPH's commit log, is KEEP octets or
more.  The last of them goes only when LOG goes on where it ends: a
leftover .txn file is logged there above the id LOG was made for.  Once
LOG starts above their end they are no part of the feed, and all go.  =>
how many went.  GH #10080; the spec's section 17."
  (let ((logs (all-replication-logs graph))
        (went 0))
    (when logs
      (let* ((end (older-feed-end graph))
             (start (commit-log-starts-above log))
             (apart-p (< end start)))
        (flet ((end-of (logs)
                 ;; The id before the next one's first, or the last.
                 (if (rest logs)
                     (1- (minimum-transaction-id (second logs)))
                     end)))
          (loop for (file . later) on logs
                while (or apart-p
                          (and (<= (end-of (cons file later)) mark)
                               (or later (= start end))
                               (<= keep
                                   (+ (commit-log-octets-below log mark)
                                      (loop for others on later
                                            when (<= (end-of others) mark)
                                              sum (%file-size
                                                   (first others)))))))
                do (handler-case (%delete-file file :wait nil)
                     ;; Held by another program: the next time tries.
                     (error () (return)))
                   (incf went)))))
    (when (plusp went)
      (setf (older-feed-end-cache graph) nil))
    went))

(defun add-op-identity (file size graph)
  "Give the op in FILE, the .txn file of a release before GH #555, an
identity as one the peer GRAPH authored, after its SIZE octets.  => the
identity."
  (let ((op (mint-op-identity graph)))
    (with-open-file (stream file :direction :output :if-exists :overwrite
                                 :element-type '(unsigned-byte 8))
      (file-position stream size)
      (write-sequence (op-identity-packet op) stream))
    op))

(defun transaction-file-octets (file graph)
  "The octets GRAPH logs for the transaction in FILE, a .txn file: for a
peer, the op's identity comes first, and for a peer's file that a role
which does not feed recovers (GH #10109).  Signals what the replay would
when FILE is damaged."
  (let ((transaction (load-recovery-transaction file)))
    (with-open-file (stream file :element-type '(unsigned-byte 8))
      (let ((header (make-tx-header-vector)))
        (read-sequence header stream)
        ;; 0 in a file from before GH #537.
        (serialize-uint64 header (transaction-id transaction)
                          +tx-header-id-offset+)
        (let ((writes (make-byte-vector
                       (write-size (deserialize-tx-header-vector
                                    header)))))
          (read-sequence writes stream)
          (if (or (peer-graph-p graph)
                  (and (tx-op transaction)
                       (not (journals-own-feed-p graph))))
              (join-octets (op-identity-packet
                            (or (tx-op transaction)
                                (add-op-identity
                                 file
                                 (+ +tx-header-size+ (length writes))
                                 graph)))
                           header writes)
              (join-octets header writes)))))))

(defun replication-log-tail-p (stream end octets)
  "True when what follows END in STREAM is the beginning of OCTETS."
  (let ((size (- (file-length stream) end)))
    (when (<= size (length octets))
      (let ((tail (make-byte-vector size)))
        (file-position stream end)
        (read-sequence tail stream)
        (not (mismatch tail octets :end2 size))))))

(defun complete-replication-log (log files &optional (graph *graph*))
  "Append to LOG, GRAPH's last replication log, each transaction of FILES,
.txn files in id order, that it lacks.  A part of the first of them at
LOG's end is written over with the whole.  => NIL, with LOG as it was,
when its end is anything else."
  (with-open-file (stream log :direction :io
                              :element-type '(unsigned-byte 8)
                              :if-exists :overwrite
                              :if-does-not-exist :create)
    (multiple-value-bind (end last-id) (replication-log-end stream)
      (let* ((logged (or last-id (1- (minimum-transaction-id log))))
             (missing (member-if (lambda (file)
                                   (> (transaction-file-id file) logged))
                                 files)))
        (cond ((null missing) t)
              ((replication-log-tail-p
                stream end
                (transaction-file-octets (first missing) graph))
               (file-position stream end)
               (dolist (file missing t)
                 (write-sequence (transaction-file-octets file graph)
                                 stream)))
              (t
               (log:error "~A ends in what is not part of transaction ~D; ~
no slave will be sent that transaction"
                          log (transaction-file-id (first missing)))
               nil))))))

(defun log-recovered-transactions (graph files)
  "Bring the last replication log of GRAPH, a master or a peer, up to
FILES, the .txn files its open is about to replay.  Before the replay,
which removes them: killed here again, GRAPH still has the one or the
other."
  (setf (older-feed-end-cache graph) nil)
  (complete-replication-log (or (first (last (all-replication-logs graph)))
                                (replication-log-pathname
                                 graph (transaction-file-id (first files))))
                            files graph))
