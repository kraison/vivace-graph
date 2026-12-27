;;;; tests/commit-feed-tests.lisp -- the feed from the commit log: what a
;;;; master, a slave, a hub and a device send and take, and when (GH
;;;; #10078).  docs/superpowers/specs/
;;;; 2026-12-24-durable-commit-log-design.md, sections 7 and 11; the rules
;;;; are docs/tla/Commit.tla's.  The schema is count-index-tests'; the
;;;; sockets are slave-connection-tests'.

(in-package #:graph-db/test)

(def-suite commit-feed-suite
  :description "Nothing leaves a store before its log has it on the disk."
  :in graph-db-suite)

(in-suite commit-feed-suite)

;;; --- A master, and a socket in a slave's place ----------------------------

(defun %fd-make-master (dir &rest keys)
  (apply #'make-graph *ix-graph-name* (namestring dir)
         :master-p t :replication-port 0 :replication-key "k"
         :buffer-pool-size 1000 keys))

(defun %fd-open-master (dir &rest keys)
  (apply #'open-graph *ix-graph-name* (namestring dir)
         :master-p t :replication-port 0 :replication-key "k"
         :buffer-pool-size 1000 keys))

(defun %fd-close (g)
  (let ((*graph* g)) (close-graph g :snapshot-p nil))
  (collect-garbage))

(defmacro %fd-with-master ((g dir &rest keys) &body body)
  "BODY with G and *GRAPH* a new master in DIR, closed after it."
  `(with-temp-directory (,dir)
     (let* ((,g (%fd-make-master ,dir ,@keys))
            (*graph* ,g))
       (unwind-protect (progn ,@body)
         (when (graph-db::graph-open-p ,g)
           (ignore-errors (%fd-close ,g)))))))

(defmacro %fd-with-opened ((g form) &body body)
  "BODY with G and *GRAPH* the store that FORM opens, closed after it."
  `(let* ((,g ,form) (*graph* ,g))
     (unwind-protect (progn ,@body)
       (when (graph-db::graph-open-p ,g)
         (ignore-errors (%fd-close ,g))))))

(defun %fd-tx-names (g)
  "The names of the files in G's tx directory."
  (mapcar #'file-namestring
          (uiop:directory-files
           (graph-db::persistent-transaction-directory g))))

(defun %fd-log-ids (g)
  "The ids of the records in the open store G's log."
  (mapcar #'first (%lg-kinds (graph-db::commit-log g))))

(defun %fd-mark (g)
  (graph-db::load-highest-transaction-id g))

(defun %fd-call-with-session (g from function)
  "Call FUNCTION with a socket that G's session takes for a slave whose
highest id is FROM, and with the session's thread."
  (%sv-with-socket-pair (client server)
    (graph-db::write-plist-packet
     (list :replication-key "k" :highest-transaction-id from) client)
    (let ((session (bt:make-thread
                    (graph-db::make-slave-session-handler g server)
                    :name "feed test session")))
      (unwind-protect
           (progn (%sv-read-packet client) ; the handshake
                  (funcall function client session))
        ;; Again and again: a session that has not registered yet
        ;; does not hear the first.
        (loop repeat 100
              while (bt:thread-alive-p session)
              do (graph-db::broadcast-to-slaves :shutdown g)
                 (sleep 1/10))))))

(defun %fd-next (client &optional (seconds 10))
  "The id of the next transaction CLIENT is sent, read whole.  NIL when
none begins within SECONDS."
  (when (graph-db::wait-for-socket client seconds)
    (let ((header (%sv-header (graph-db::read-packet client))))
      (assert header () "A write came where a header was due")
      (dotimes (i (graph-db::write-count header))
        (%sv-read-packet client))
      (graph-db::transaction-id header))))

(defun %fd-take (client count &optional (seconds 10))
  "The ids of the next COUNT transactions CLIENT is sent, or of fewer
when one does not begin within SECONDS."
  (loop repeat count
        for id = (%fd-next client seconds)
        while id collect id))

(defun %fd-log-fds (g)
  (let ((log (graph-db::commit-log g)))
    (list (graph-db::commit-log-flush-fd log) (graph-db::commit-log-fd log))))

(defun %fd-call-with-held-flushes (g function)
  "Call FUNCTION with a function that lets the flushes of G's log
through: until it is called, each waits.  => how many waited."
  (let ((gate (bt:make-semaphore)) (held (list 0)) (fds (%fd-log-fds g)))
    (%lg-call-with-flushes
     (lambda (fd)
       (when (member fd fds)
         (incf (car held))
         (bt:wait-on-semaphore gate :timeout 60)))
     (lambda ()
       (unwind-protect
            (funcall function
                     (lambda () (bt:signal-semaphore gate :count 100)))
         (bt:signal-semaphore gate :count 100))))
    (car held)))

(test a-master-has-one-log-and-no-other-file
  (%fd-with-master (g dir)
    (dotimes (i 3) (%sv-commit (format nil "a~D" i)))
    (let ((names (%fd-tx-names g)))
      (is (not (null names)))
      (is (every (lambda (name)
                   (cl-ppcre:scan "^log-[0-9A-F]{16}\\.vgl$" name))
                 names)
          "~S" names))
    (is (not (null (graph-db::commit-log g))))
    (is (= 3 (length (%fd-log-ids g))))
    (%fd-close g)
    (is (= graph-db::+log-storage-version+
           (%du-version (namestring dir))))))

(test nothing-is-sent-before-it-is-flushed
  "The spec's test 5: a commit that has returned, on a relaxed master
whose flush is held, is sent once the flush is through."
  (%fd-with-master (g dir :durability :relaxed)
    (%fd-call-with-session
     g 0
     (lambda (client session)
       (declare (ignore session))
       (let ((held (%fd-call-with-held-flushes
                    g (lambda (let-through)
                        (%sv-commit "held")
                        ;; Longer than the session waits before it
                        ;; looks at the log by itself.
                        (is (null (%fd-next client 2)))
                        (funcall let-through)
                        (is (eql (%fd-mark g) (%fd-next client 5)))))))
         (is (plusp held)))))))

(test a-slave-far-behind-gets-the-backlog-across-segments
  (let ((graph-db::*log-segment-size* 4096))
    (%fd-with-master (g dir :durability :relaxed)
      (dotimes (i 200) (%sv-commit (format nil "b~D" i)))
      (graph-db::commit-log-flush (graph-db::commit-log g))
      (is (< 5 (length (%fd-tx-names g))))
      (let ((due (%fd-log-ids g)))
        (is (= 200 (length due)))
        (%fd-call-with-session
         g 0
         (lambda (client session)
           (declare (ignore session))
           (is (equal due (%fd-take client 200)))
           ;; Each once.
           (is (null (%fd-next client 1/2)))
           ;; Idle, it waits for a flush: it does not read the disk.
           (let ((reads 0))
             (%lg-call-with-reads (lambda () (incf reads))
                                  (lambda () (sleep 1.2)))
             (is (zerop reads)))))))))

(test a-slave-gets-what-a-killed-master-left
  "A record above the mark at an open is applied, and sent."
  (with-temp-directory (dir)
    (let ((last nil))
      (%fd-with-opened (g (%fd-make-master dir))
        (%sv-commit "k0")
        (%sv-commit "k1")
        (%fd-close g)
        (setf last (leave-last-commit-to-replay g)))
      (%fd-with-opened (g (%fd-open-master dir))
        (is (= last (%fd-mark g)))
        (let ((due (%fd-log-ids g)))
          (is (= last (first (last due))))
          (%fd-call-with-session
           g 0
           (lambda (client session)
             (declare (ignore session))
             (is (equal due (%fd-take client (length due)))))))))))

(defun %fd-with-id (id body)
  "The packets of the record BODY, with ID in the header."
  (let ((packets (subseq body 0 (graph-db::record-packets-end body))))
    (graph-db::serialize-uint64 packets id graph-db::+tx-header-id-offset+)
    packets))

(defun %fd-age (g &key (logged most-positive-fixnum))
  "Leave the closed master G as an older engine would have: the first
LOGGED of its records in a replication log, the next one a .txn file
that is still to be applied, and no segment.  => the ids of all those."
  (let* ((tx (graph-db::persistent-transaction-directory g))
         (log (graph-db::open-commit-log tx))
         (records (%lg-kinds log))
         (old (subseq records 0 (min logged (length records))))
         (left (and (< logged (length records)) (nth logged records))))
    (graph-db::close-commit-log log)
    (%sv-write-file
     (graph-db::replication-log-pathname g (first (first old)))
     (%sv-octets (loop for (id nil body) in old
                       collect (%fd-with-id id body))))
    (when left
      (destructuring-bind (id kind body) left
        (declare (ignore kind))
        (%sv-write-file
         (make-pathname :name (format nil "~16,'0X" id) :type "txn"
                        :defaults tx)
         (%fd-with-id id body))
        ;; Not applied, as far as the store knows.
        (let ((octets (graph-db::make-byte-vector 8)))
          (graph-db::serialize-uint64 octets (first (first (last old))) 0)
          (%sv-write-file (graph-db::highest-transaction-id-file g)
                          octets))))
    (dolist (file (uiop:directory-files tx))
      (when (equal "vgl" (pathname-type file))
        (delete-file file)))
    (mapcar #'first (if left (append old (list left)) old))))

(test an-older-store-s-replication-logs-are-sent-first
  (with-temp-directory (dir)
    (let ((old nil))
      (%fd-with-opened (g (%fd-make-master dir))
        (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
        (%fd-close g)
        (setf old (%fd-age g)))
      (is (= 3 (length old)))
      (%fd-with-opened (g (%fd-open-master dir))
        (%sv-commit "n0")
        (%sv-commit "n1")
        (let ((new (%fd-log-ids g)))
          (is (= 2 (length new)))
          ;; No new replication log is made, and none is written.
          (is (= 1 (count-if (lambda (name) (search "replication-" name))
                             (%fd-tx-names g))))
          (%fd-call-with-session
           g 0
           (lambda (client session)
             (declare (ignore session))
             (is (equal (append old new) (%fd-take client 5)))
             (is (null (%fd-next client 1/2)))))
          (%fd-call-with-session
           g (second old)
           (lambda (client session)
             (declare (ignore session))
             (is (equal (append (last old) new) (%fd-take client 3)))
             (is (null (%fd-next client 1/2))))))))))

(test an-older-master-s-leftover-file-reaches-its-slave
  "A .txn file that an older engine's kill left, and that no replication
log holds: the open applies it and logs it, as that engine's would."
  (with-temp-directory (dir)
    (let ((old nil))
      (%fd-with-opened (g (%fd-make-master dir))
        (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
        (%fd-close g)
        (setf old (%fd-age g :logged 2)))
      (is (= 3 (length old)))
      (%fd-with-opened (g (%fd-open-master dir))
        (is (= (third old) (%fd-mark g)))
        (is (not (find "txn" (%fd-tx-names g)
                       :key (lambda (name) (pathname-type name))
                       :test #'equal)))
        (%sv-commit "n0")
        (let ((new (%fd-log-ids g)))
          (is (= 1 (length new)))
          (%fd-call-with-session
           g 0
           (lambda (client session)
             (declare (ignore session))
             (is (equal (append old new) (%fd-take client 4)))
             (is (null (%fd-next client 1/2))))))))))

(test what-is-sent-rises-past-an-older-store-s-logs
  "A record of the commit log below the older logs' last id, as a spell
as a plain store leaves one, is not sent after them: no feed held it."
  (with-temp-directory (dir)
    (let ((records nil))
      (%fd-with-opened (g (%fd-make-master dir))
        (dotimes (i 5) (%sv-commit (format nil "r~D" i)))
        (%fd-close g)
        (let* ((tx (graph-db::persistent-transaction-directory g))
               (log (graph-db::open-commit-log tx)))
          (setf records (%lg-kinds log))
          (graph-db::close-commit-log log)
          (dolist (file (uiop:directory-files tx))
            (delete-file file))
          ;; The third stays in the commit log; the others are the
          ;; older engine's.
          (destructuring-bind (id kind body) (third records)
            (declare (ignore kind))
            (let ((log (graph-db::open-commit-log tx)))
              (graph-db::commit-log-append log id body
                                           (graph-db::crc32c body))
              (graph-db::close-commit-log log)))
          (%sv-write-file
           (graph-db::replication-log-pathname g (first (first records)))
           (%sv-octets (loop for (id nil body) in records
                             for n from 1
                             unless (= n 3)
                               collect (%fd-with-id id body))))))
      (%fd-with-opened (g (%fd-open-master dir))
        (%sv-commit "n0")
        (let ((ids (mapcar #'first records))
              (new (%fd-mark g)))
          (%fd-call-with-session
           g 0
           (lambda (client session)
             (declare (ignore session))
             (is (equal (list (first ids) (second ids) (fourth ids)
                              (fifth ids) new)
                        (%fd-take client 5)))
             (is (null (%fd-next client 1/2))))))))))

(test a-plain-store-s-records-feed-its-slaves
  (with-temp-directory (dir)
    (let ((ids nil))
      (%fd-with-opened (g (make-graph *ix-graph-name* (namestring dir)
                                      :buffer-pool-size 1000))
        (dotimes (i 3) (%sv-commit (format nil "p~D" i)))
        (setf ids (%fd-log-ids g)))
      (is (= 3 (length ids)))
      (%fd-with-opened (g (%fd-open-master dir))
        (%fd-call-with-session
         g (first ids)
         (lambda (client session)
           (declare (ignore session))
           (is (equal (rest ids) (%fd-take client 2)))
           (is (null (%fd-next client 1/2)))))))))

(test a-master-in-doubt-sends-what-was-flushed-and-no-more
  "The note on GH #10078: what a log wrote again after a flush that
failed is sent after the next open."
  (with-temp-directory (dir)
    (let ((flushed nil))
      (%fd-with-opened (g (%fd-make-master dir))
        (%sv-commit "d0")
        (%sv-commit "d1")
        (setf flushed (%fd-log-ids g))
        (%fd-call-with-session
         g 0
         (lambda (client session)
           (declare (ignore session))
           (is (equal flushed (%fd-take client 2)))
           (%du-call-with-failing-log-flushes
            g (lambda ()
                (is (%du-signals-p 'graph-db:commit-not-durable
                                   (lambda () (%sv-commit "d2"))))))
           (is (null (%fd-next client 1))))))
      (%fd-with-opened (g (%fd-open-master dir))
        (let ((all (%fd-log-ids g)))
          (is (= 3 (length all)))
          (%fd-call-with-session
           g (second flushed)
           (lambda (client session)
             (declare (ignore session))
             (is (equal (last all) (%fd-take client 1))))))))))

(defun %fd-open-segments ()
  "The commit-log segments this process has open, where that can be
seen: on Linux.  => their names, and whether it could be seen."
  (let ((fds (probe-file "/proc/self/fd/")))
    (values (and fds
                 (loop for fd in (directory "/proc/self/fd/*"
                                            :resolve-symlinks nil)
                       for target = (ignore-errors
                                     (namestring (truename fd)))
                       when (and target
                                 (cl-ppcre:scan "log-[0-9A-F]{16}\\.vgl$"
                                                target))
                         collect target))
            (and fds t))))

(test a-session-ends-with-its-store
  (%fd-with-master (g dir)
    (%sv-commit "s0")
    (%fd-call-with-session
     g 0
     (lambda (client session)
       (is (= 1 (length (%fd-take client 1))))
       (is (> 2 (%lg-seconds (lambda () (%fd-close g)))))
       (is (%lg-wait-until (lambda () (not (bt:thread-alive-p session)))
                           3))
       (multiple-value-bind (open seen-p) (%fd-open-segments)
         (if seen-p
             (is (null (remove-if-not
                        (lambda (name) (search (namestring dir) name))
                        open)))
             (skip "This system does not show a process's open files")))))))

(test a-commit-reaches-a-slave-at-each-level
  (dolist (level '(:strict :flushed :relaxed))
    (%fd-with-master (g dir :durability level)
      (%sv-commit "before")
      (%fd-call-with-session
       g (%fd-mark g)
       (lambda (client session)
         (declare (ignore session))
         (%sv-commit "after")
         (is (eql (%fd-mark g) (%fd-next client 5)) "~S" level))))))
