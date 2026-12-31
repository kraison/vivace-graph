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
      ;; Its segments, and the note that the log is a feed.
      (is (member graph-db::*log-feed-name* names :test #'string=))
      (is (every (lambda (name)
                   (or (string= name graph-db::*log-feed-name*)
                       (cl-ppcre:scan "^log-[0-9A-F]{16}\\.vgl$" name)))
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
           (let ((reads 0))
             (%lg-call-with-reads
              (lambda () (incf reads))
              (lambda ()
                (is (equal due (%fd-take client 200)))
                ;; Each once.
                (is (null (%fd-next client 1/2)))
                (is (plusp reads) "the reads are counted")
                ;; Idle, it waits for a flush: it does not read the
                ;; disk.
                (setf reads 0)
                (sleep 1.2)
                (is (zerop reads)))))))))))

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
    ;; Such an engine kept no log, and no note that one feeds.
    (dolist (file (uiop:directory-files tx))
      (when (or (equal "vgl" (pathname-type file))
                (equal graph-db::*log-feed-name* (file-namestring file)))
        (delete-file file)))
    ;; It made a replication log at each open, and its last one may
    ;; hold nothing.
    (unless left
      (%sv-write-file
       (graph-db::replication-log-pathname
        g (1+ (first (first (last old)))))
       (graph-db::make-byte-vector 0)))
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
          ;; No new replication log is made, and none is written: the
          ;; two are the older engine's, the last of them empty.
          (is (= 2 (count-if (lambda (name) (search "replication-" name))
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

(test a-master-opened-plain-keeps-its-feed
  "A store that has fed is a feed whatever opens it: an open as a plain
store, by a script or by MIGRATE-GRAPH's read of its source, and a
commit there, retire none of its segments."
  (with-temp-directory (dir)
    (%fd-with-opened (g (%fd-make-master dir))
      (%sv-commit "m0"))
    (%fd-with-opened (g (%fd-open-master dir))
      (%sv-commit "m1"))
    (%fd-with-opened (g (open-graph *ix-graph-name* (namestring dir)
                                    :buffer-pool-size 1000))
      (%sv-commit "p0"))
    (%fd-with-opened (g (open-graph *ix-graph-name* (namestring dir)
                                    :buffer-pool-size 1000))
      nil)
    (%fd-with-opened (g (%fd-open-master dir))
      (let ((ids (%fd-log-ids g)))
        (is (= 3 (length ids)))
        (%fd-call-with-session
         g 0
         (lambda (client session)
           (declare (ignore session))
           (is (equal ids (%fd-take client 3)))))))))

(test a-commit-that-leaves-before-its-wait-is-flushed-soon
  "A time limit that was held off leaves from the commit itself, before
the wait for the flush: the commit stands, and nobody would flush it on
an idle master, so no slave would be sent it."
  (%fd-with-master (g dir)
    (%sv-commit "before")
    (%fd-call-with-session
     g (%fd-mark g)
     (lambda (client session)
       (declare (ignore session))
       (%af-call-swapping
        'graph-db::await-durable
        (lambda (old)
          (declare (ignore old))
          (lambda (tx)
            (declare (ignore tx))
            (error 'cs-time-limit)))
        (lambda ()
          (is (%du-signals-p 'cs-time-limit
                             (lambda () (%sv-commit "late"))))))
       (is (eql (%fd-mark g) (%fd-next client 5)))
       (is (= (%fd-mark g)
              (graph-db::commit-log-flushed-id
               (graph-db::commit-log g))))))))

(test a-session-stops-between-two-records
  "It looks at the flag before each record of a backlog, not only once
the backlog is sent."
  (%fd-with-master (g dir :durability :relaxed)
    ;; 24 MiB: more than the socket takes while nobody reads.
    (dotimes (i 12)
      (with-transaction ()
        (make-ix-claim :ns "ops" :rel "at"
                       :key (format nil "~D~A" i
                                    (make-string (expt 2 20)
                                                 :initial-element #\a)))))
    (graph-db::commit-log-flush (graph-db::commit-log g))
    (%fd-call-with-session
     g 0
     (lambda (client session)
       (is (not (null (%fd-next client 30))))
       (sleep 1/2)
       (setf (graph-db::stop-replication-p g) t)
       (let ((more (loop for id = (ignore-errors (%fd-next client 3))
                         while id count id)))
         (is (< more 11) "~D more arrived after the stop" more))
       (is (%lg-wait-until (lambda () (not (bt:thread-alive-p session)))
                           5))))))

(test a-session-ends-at-a-record-it-cannot-read
  "A flushed record that is damaged where it lies: the session sends
what is before it, says so, and ends, where it would look again a
thousand times a second."
  (%fd-with-master (g dir)
    (dotimes (i 3) (%sv-commit (format nil "x~D" i)))
    (let* ((log (graph-db::commit-log g))
           (records (%lg-kinds log))
           (file (graph-db::log-segment-file
                  (first (last (graph-db::commit-log-segments log)))))
           ;; Inside the second record's body, past its header.
           (offset (+ graph-db::+log-header-size+
                      graph-db::+log-record-head+
                      (length (third (first records)))
                      graph-db::+log-record-head+ 40)))
      (with-open-file (out file :direction :output :if-exists :overwrite
                                :element-type '(unsigned-byte 8))
        (file-position out offset)
        (write-sequence (make-array 4 :element-type '(unsigned-byte 8)
                                      :initial-element 255)
                        out))
      (%fd-call-with-session
       g 0
       (lambda (client session)
         ;; The session closes the connection when it ends.
         (is (equal (list (first (first records)))
                    (loop for id = (ignore-errors (%fd-next client 2))
                          while id collect id)))
         (is (%lg-wait-until (lambda () (not (bt:thread-alive-p session)))
                             5)))))))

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
       ;; A close that waited for the session would not come back.  The
       ;; bound is wide: the listener is joined within a second, and a
       ;; busy disk held one close for 2.1 s (GH #10096).
       (is (> 10 (%lg-seconds (lambda () (%fd-close g)))))
       (is (%lg-wait-until (lambda () (not (bt:thread-alive-p session)))
                           3))
       (multiple-value-bind (open seen-p) (%fd-open-segments)
         (if seen-p
             (is (null (remove-if-not
                        (lambda (name) (search (namestring dir) name))
                        open)))
             (skip "This system does not show a process's open files")))))))

(test a-session-ends-when-its-slave-has-left
  "Nobody tells it to: its next writes find the connection gone."
  (%fd-with-master (g dir)
    (%sv-commit "l0")
    (%fd-call-with-session
     g 0
     (lambda (client session)
       (is (= 1 (length (%fd-take client 1))))
       (usocket:socket-close client)
       (loop repeat 20
             while (bt:thread-alive-p session)
             for i from 0
             do (%sv-commit (format nil "gone~D" i))
                (sleep 1/4))
       (is (not (bt:thread-alive-p session)))))))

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

;;; --- A slave, beside a stub master ----------------------------------------

(defun %fd-slave (dir port &rest keys)
  "The slave in DIR, made if it is not there, of a master on PORT."
  (apply (if (probe-file (merge-pathnames "heap.dat" dir))
             #'open-graph
             #'make-graph)
         *ix-graph-name* (namestring dir)
         :slave-p t :master-host "127.0.0.1" :replication-port port
         :replication-key "k" :buffer-pool-size 1000 keys))

(defmacro %fd-with-slave ((g stub ended-by dir &rest keys)
                          (handshake &rest sessions) &body body)
  "BODY with G and *GRAPH* the slave in DIR, of STUB, which serves
SESSIONS, and (ENDED-BY) the error that ended its following, or NIL;
closed after it, with the store kept."
  `(let* ((,stub (%sv-start-stub ,handshake (list ,@sessions)))
          (,g (%fd-slave ,dir (%sv-port ,stub) ,@keys))
          (*graph* ,g))
     (flet ((,ended-by () (graph-db:replication-ended-by ,g)))
       (declare (ignorable (function ,ended-by)))
       (unwind-protect (progn ,@body)
         (%sv-stop-stub ,stub)
         (when (graph-db::graph-open-p ,g)
           (close-graph ,g :snapshot-p nil))
         (collect-garbage)))))

(defun %fd-send (socket &rest txs)
  "Send SOCKET each of TXS, (ID . PACKETS)."
  (dolist (tx txs)
    (apply #'%sv-send socket (rest tx))))

(defun %fd-body (tx)
  "The record's body of TX, (ID . PACKETS), as a slave keeps it."
  (%sv-octets (rest tx)))

(test a-slave-has-one-log-with-its-master-s-ids
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2 1))
    (with-temp-directory (dir)
      (%fd-with-slave (g stub ended-by dir)
          (handshake (lambda (s) (apply #'%fd-send s txs)))
        (is-true (%sv-reaches g (first (third txs))))
        (is (null (ended-by)))
        (let ((names (%fd-tx-names g)))
          (is (every (lambda (name)
                       (cl-ppcre:scan "^log-[0-9A-F]{16}\\.vgl$" name))
                     names)
              "~S" names))
        (is (equal (mapcar #'first txs) (%fd-log-ids g)))
        (is (equal (list 4 '(4 nil) (first (third txs))) (%ra-state g))))
      (is (= graph-db::+log-storage-version+
             (%du-version (namestring dir)))))))

(test a-slave-killed-before-its-mark-finishes-at-its-open
  "A record of its log above its mark is applied by its open, before it
asks its master for more."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 1))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (declare (ignore tx1 tx2))
      (with-temp-directory (dir)
        (let ((slave nil))
          (%fd-with-slave (g stub ended-by dir)
              (handshake (lambda (s) (apply #'%fd-send s txs)))
            (is-true (%sv-reaches g id2))
            (setf slave g))
          (is (= id2 (leave-last-commit-to-replay slave)))
          (%fd-with-slave (g stub ended-by dir)
              (handshake #'identity)
            (is (= id2 (%fd-mark g)))
            (is-true (%sv-wait (lambda () (%sv-asked-ids stub))))
            (is (equal (list id2) (%sv-asked-ids stub)))
            (is (equal (list 2 '(2 nil) id2) (%ra-state g)))
            (is (null (ended-by)))
            (is (not (= id1 id2)))))))))

(test a-slave-killed-before-its-mark-counts-the-record-once
  "The counts of a record are made and its mark is not: the slave's open
applies the record again, and must not count an update or a delete
twice.  So a slave records its count plan before it writes, as a commit
does.  The count journal's design took a slave to have no log of its own
to replay (docs/superpowers/specs/2026-12-03-count-replay-design.md,
section 3); tests/commit-kill.sh with CK_ROLE=slave found it.  The
store is commit-steps-tests', copied where the kill would come."
  (let ((after (%du-after)))
    (with-temp-directory (dir)
      (with-temp-directory (copy)
        (let* ((g (%cs-make :slave (namestring dir)))
               (*graph* g)
               (receiving nil))
          (unwind-protect
               (progn
                 (%af-call-swapping
                  'graph-db::persist-highest-transaction-id
                  (lambda (old)
                    (lambda (id graph)
                      ;; What a kill here would leave.
                      (when receiving
                        (graph-db::%copy-directory-tree (namestring dir)
                                                        (namestring copy)))
                      (funcall old id graph)))
                  (lambda ()
                    (%cs-receive g (lambda (apply)
                                     (setf receiving t)
                                     (unwind-protect (funcall apply)
                                       (setf receiving nil))))))
                 (is (equal after (%cs-state g))))
            (%cs-close g)))
        (let* ((g (%cs-open :slave (namestring copy)))
               (*graph* g))
          (unwind-protect
               (let ((state (%cs-state g)))
                 (is (equal (getf after :counts) (getf state :counts)))
                 (is (equal after state)))
            (%cs-close g)))))))

(test a-slave-whose-apply-fails-takes-no-more
  "The model's rule (docs/tla/Commit.tla, SlaveStops): its mark is below
a record of its log, and the next record's apply would put the mark past
it.  Not after its replication is started again either."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 1 1))
    (destructuring-bind ((id1 . tx1) (id2 . tx2) (id3 . tx3)) txs
      (declare (ignore tx1 tx2 tx3))
      (with-temp-directory (dir)
        (let ((fail t))
          (%af-call-swapping
           'graph-db::apply-replicated-transaction
           (lambda (old)
             (lambda (transaction graph)
               (when (and fail
                          (= id2 (graph-db::transaction-id transaction)))
                 (error '%sv-apply-failed))
               (funcall old transaction graph)))
           (lambda ()
             (%fd-with-slave (g stub ended-by dir)
                 (handshake (lambda (s) (apply #'%fd-send s txs))
                            (lambda (s) (apply #'%fd-send s (rest txs))))
               (is-true (%sv-wait #'ended-by))
               (is (typep (ended-by) '%sv-apply-failed))
               (is (not (null (graph-db::store-stopped g))))
               (is (= id1 (%fd-mark g)))
               (is (equal (list id1 id2) (%fd-log-ids g)))
               ;; Started again without an open, by its application.
               (setf fail nil)
               ;; The start drops the first error.
               (graph-db::start-replication g)
               (is-true (%sv-wait
                         (lambda ()
                           (typep (ended-by)
                                  'graph-db:store-not-accepting-error))))
               (is (= id1 (%fd-mark g)))
               (is (equal (list id1 id2) (%fd-log-ids g))))
             ;; Closed and opened, it finishes the record and goes on.
             (%fd-with-slave (g stub ended-by dir)
                 (handshake (lambda (s) (%fd-send s (third txs))))
               (is-true (%sv-reaches g id3))
               (is (equal (list id2) (%sv-asked-ids stub)))
               (is (equal (list 3 '(3 nil) id3) (%ra-state g)))
               (is (null (ended-by)))))))))))

(test a-stopped-slave-takes-no-record
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (with-temp-directory (dir)
      (let ((slave nil))
        (%fd-with-slave (g stub ended-by dir)
            (handshake (lambda (s)
                         (%sv-wait (lambda () slave))
                         (apply #'%fd-send s txs)))
          (graph-db::stop-store g "a test stopped it")
          (setf slave g)
          (is-true (%sv-wait #'ended-by))
          (is (typep (ended-by) 'graph-db:store-not-accepting-error))
          (is (= 0 (%fd-mark g)))
          (is (null (%fd-log-ids g))))))))

(test a-slave-drops-a-record-it-has
  "By its log, not only by its mark: a record that is appended and not
applied is in the log, and a second copy cannot follow it."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 1))
    (destructuring-bind (tx1 tx2) txs
      (with-temp-directory (dir)
        (%fd-with-slave (g stub ended-by dir)
            (handshake)
          (is-true (graph-db::apply-received-record g (first tx1)
                                                    (%fd-body tx1)))
          (is (null (graph-db::apply-received-record g (first tx1)
                                                     (%fd-body tx1))))
          (is (equal (list (first tx1)) (%fd-log-ids g)))
          (is (equal (list 1 '(1 nil) (first tx1)) (%ra-state g)))
          ;; Appended, and the apply left out: above the mark.
          (%af-call-swapping
           'graph-db::apply-replicated-transaction
           (lambda (old) (declare (ignore old)) (constantly nil))
           (lambda ()
             (graph-db::apply-received-record g (first tx2)
                                              (%fd-body tx2))))
          (is (= (first tx1) (%fd-mark g)))
          (is (null (graph-db::apply-received-record g (first tx2)
                                                     (%fd-body tx2))))
          (is (equal (list (first tx1) (first tx2)) (%fd-log-ids g))))))))

(test a-slave-keeps-a-second-copy-out-of-its-log
  "GH #504's, which a master that sends from one log no longer makes: a
transaction that comes twice is applied once.  In the files' engine the
second copy was a file, marked before it had its name
\(tests/applied-flag-tests.lisp, until GH #10078); here it is no record,
so no open can apply it over what came after."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (with-temp-directory (dir)
        (let ((slave nil) (seen '()))
          (%af-call-swapping
           'graph-db::apply-replicated-transaction
           (lambda (old)
             (lambda (transaction graph)
               (push (graph-db::transaction-id transaction) seen)
               (funcall old transaction graph)))
           (lambda ()
             (%fd-with-slave (g stub ended-by dir)
                 (handshake
                  (lambda (s)
                    (%sv-wait (lambda () slave))
                    (apply #'%sv-send s tx1)
                    (%sv-reaches slave id1)
                    (apply #'%sv-send s tx2)
                    (%sv-reaches slave id2)
                    (apply #'%sv-send s tx1)
                    ;; And one more, so that the copy is past.
                    (apply #'%sv-send s tx2)))
               (setf slave g)
               (is-true (%sv-reaches g id2))
               (sleep 1/2)
               (is (equal (list id1 id2) (reverse seen)))
               (is (equal (list id1 id2) (%fd-log-ids g)))
               (is (equal (list 3 '(3 nil) id2) (%ra-state g)))
               (is (null (ended-by)))))))))))

(test a-slave-without-a-commit-log-takes-nothing
  "One made as an engine before the log made it: this engine has no
other way to keep what it is sent."
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind (tx) txs
      (with-temp-directory (dir)
        (let ((graph-db::*commits-to-files-p* t))
          (%fd-with-slave (g stub ended-by dir)
              (handshake)
            (is (null (graph-db::commit-log g)))
            (signals error
              (graph-db::apply-received-record g (first tx)
                                               (%fd-body tx)))
            (is (= 0 (%fd-mark g)))))))))

(test a-strict-slave-flushes-before-it-applies
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind ((id . tx)) txs
      (declare (ignore tx))
      (with-temp-directory (dir)
        (let ((slave nil))
          (%fd-with-slave (g stub ended-by dir :durability :strict)
              (handshake (lambda (s)
                           (%sv-wait (lambda () slave))
                           (apply #'%fd-send s txs)))
            (let ((held
                    (%fd-call-with-held-flushes
                     g (lambda (let-through)
                         (setf slave g)
                         (is-true
                          (%sv-wait
                           (lambda ()
                             (= id (graph-db::commit-log-appended-id
                                    (graph-db::commit-log g))))))
                         (sleep 1/2)
                         ;; In its log, and nobody reads it.
                         (is (= 0 (%fd-mark g)))
                         (is (= 0 (first (%ra-state g))))
                         (funcall let-through)
                         (is-true (%sv-reaches g id))))))
              (is (plusp held)))
            (is (equal (list 1 '(1 nil) id) (%ra-state g)))
            (is (null (ended-by)))))))))

(test a-slave-that-is-not-strict-waits-for-no-flush
  "Nothing returns to a caller on a slave: at the other levels the log's
own thread flushes, within its interval."
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind ((id . tx)) txs
      (declare (ignore tx))
      (dolist (level '(:flushed :relaxed))
        (with-temp-directory (dir)
          (let ((slave nil))
            (%fd-with-slave (g stub ended-by dir :durability level)
                (handshake (lambda (s)
                             (%sv-wait (lambda () slave))
                             (apply #'%fd-send s txs)))
              (%fd-call-with-held-flushes
               g (lambda (let-through)
                   (setf slave g)
                   ;; Applied with its flush still held.
                   (is-true (%sv-reaches g id) "~S" level)
                   (is (= 0 (graph-db::commit-log-flushed-id
                             (graph-db::commit-log g))))
                   (funcall let-through)
                   (is-true
                    (%sv-wait
                     (lambda ()
                       (= id (graph-db::commit-log-flushed-id
                              (graph-db::commit-log g)))))
                    "~S" level))))))))))

(test a-slave-s-filter-holds-at-its-replay
  (multiple-value-bind (handshake txs) (%sv-recording '(1 1))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (declare (ignore tx1 tx2))
      (flet ((first-only (node)
               (string= "t0-0" (slot-value node 'key))))
        (with-temp-directory (dir)
          (let ((slave nil))
            (%fd-with-slave (g stub ended-by dir
                               :replication-filter #'first-only)
                (handshake (lambda (s) (apply #'%fd-send s txs)))
              (is-true (%sv-reaches g id2))
              (is (equal (list 1 '(1 nil) id2) (%ra-state g)))
              (setf slave g))
            (leave-last-commit-to-replay slave)
            (%fd-with-slave (g stub ended-by dir
                               :replication-filter #'first-only)
                (handshake #'identity)
              (is (equal (list 1 '(1 nil) id2) (%ra-state g)))
              (is (not (= id1 id2))))))))))

(test a-slave-whose-append-is-refused-connects-again
  "Nothing is appended and nothing applied: the connection ends, and the
record comes with the next."
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind ((id . tx)) txs
      (declare (ignore tx))
      (with-temp-directory (dir)
        (let ((slave nil) (failed 0))
          (flet ((session (s)
                   (%sv-wait (lambda () slave))
                   (apply #'%fd-send s txs)))
            (%sv-with-reconnect-delay (1/10)
              (%fd-with-slave (g stub ended-by dir)
                  (handshake #'session #'session)
                (let ((fd (graph-db::commit-log-fd
                           (graph-db::commit-log g))))
                  (%lg-call-with-writes
                   (lambda (old descriptor octets offset)
                     (when (and (= fd descriptor) (= 1 (incf failed)))
                       (error "no room"))
                     (funcall old descriptor octets offset))
                   (lambda ()
                     (setf slave g)
                     (is-true (%sv-reaches g id)))))
                (is (<= 1 failed))
                (is (equal (list 0 0) (%sv-asked-ids stub)))
                (is (equal (list id) (%fd-log-ids g)))
                (is (equal (list 1 '(1 nil) id) (%ra-state g)))
                (is (null (ended-by)))))))))))

(test a-slave-retires-its-segments
  "As a plain store does: it feeds nobody."
  (multiple-value-bind (handshake txs)
      (%sv-recording (make-list 40 :initial-element 3))
    (let ((size graph-db::*log-segment-size*)
          (last (first (first (last txs)))))
      (with-temp-directory (dir)
        (unwind-protect
             (progn
               ;; For the slave's thread too.
               (setf graph-db::*log-segment-size* 4096)
               (%fd-with-slave (g stub ended-by dir)
                   (handshake (lambda (s) (apply #'%fd-send s txs)))
                 (is-true (%sv-reaches g last))
                 ;; As it goes, since GH #10080: its log's thread is
                 ;; asked at each new segment.
                 (is-true (%lg-wait-until
                           (lambda ()
                             (plusp (graph-db::commit-log-starts-above
                                     (graph-db::commit-log g))))
                           5)))
               (%fd-with-slave (g stub ended-by dir)
                   (handshake #'identity)
                 (is (= last (%fd-mark g)))
                 (is (>= 2 (length (%fd-tx-names g))))
                 (is (= 120 (first (%ra-state g))))))
          (setf graph-db::*log-segment-size* size))))))

(test nothing-was-sent-that-a-power-loss-takes
  "The spec's test 3, for the feed: four threads commit to a relaxed
master while a slave reads.  Whatever has arrived is at or below the
log's flushed id, which is what a power loss leaves."
  (%fd-with-master (g dir :durability :relaxed)
    (let ((log (graph-db::commit-log g))
          (system graph-db::*system-directory*)
          (registry graph-db::*type-registry*)
          (ids '()) (ahead '()))
      (%fd-call-with-session
       g 0
       (lambda (client session)
         (declare (ignore session))
         (let ((writers
                 (loop for w below 4
                       collect (let ((w w))
                                 (bt:make-thread
                                  (lambda ()
                                    (let ((*graph* g)
                                          (graph-db::*system-directory*
                                            system)
                                          (graph-db::*type-registry*
                                            registry))
                                      (dotimes (i 50)
                                        (%sv-commit
                                         (format nil "w~D-~D" w i)))))
                                  :name "feed test writer")))))
           (loop repeat 200
                 for id = (%fd-next client 30)
                 while id
                 do (push id ids)
                    (unless (<= id (graph-db::commit-log-flushed-id log))
                      (push id ahead)))
           (mapc #'bt:join-thread writers))))
      (is (= 200 (length ids)))
      (is (apply #'> ids) "they arrive in the log's order")
      (is (null ahead) "~D arrived before the log had them on the disk"
          (length ahead)))))

;;; --- What a master's log lets go of (GH #10080) ---------------------------
;;; The spec's section 17.  Segments of 4,096 octets; a keep size of 0
;;; unless a test says: a master's own default keeps every segment.

(defun %fd-segments (g)
  "The names of the segments of G's log, the oldest first."
  (sort (remove-if-not (lambda (name) (cl-ppcre:scan "^log-.*\\.vgl$" name))
                       (%fd-tx-names g))
        #'string<))

(defun %fd-commits (count)
  "Make COUNT commits of four claims to *GRAPH*, each flushed: seven or
so fill a segment of 4,096 octets.  => their ids."
  (loop repeat count
        do (%sv-commit "r" 4)
        collect (%fd-mark *graph*)))

(defun %fd-call-gated (name function)
  "Call FUNCTION with a function that lets the engine's calls of NAME
through: until it is called, each waits."
  (let ((gate (bt:make-semaphore)))
    (%af-call-swapping
     name
     (lambda (old)
       (lambda (&rest arguments)
         (bt:wait-on-semaphore gate :timeout 60)
         (apply old arguments)))
     (lambda ()
       (unwind-protect
            (funcall function
                     (lambda () (bt:signal-semaphore gate :count 10000)))
         (bt:signal-semaphore gate :count 10000))))))

(defun %fd-kept-octets (g)
  "The octets of records in each segment of G's log, the oldest first."
  (mapcar (lambda (segment)
            (- (graph-db::log-segment-end segment) 40))
          (graph-db::commit-log-segments (graph-db::commit-log g))))

(test a-master-lets-go-of-what-its-slave-was-sent
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (%fd-with-master (g dir :log-keep-size 0)
      (%fd-call-with-session
       g 0
       (lambda (client session)
         (declare (ignore session))
         (let ((due (%fd-commits 120)))
           (is (equal due (%fd-take client 120)))
           (is (null (%fd-next client 1/2)))
           ;; The session's own segment alone: it asked when it read
           ;; on into it.
           (is-true (%lg-wait-until
                     (lambda () (= 1 (length (%fd-segments g)))) 5))
           (is (= (first (last due)) (first (last (%fd-log-ids g)))))))))))

(test a-master-keeps-what-a-slow-slave-has-not-had
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (%fd-with-master (g dir :log-keep-size 0)
      (%fd-call-gated
       'graph-db::send-log-record
       (lambda (let-through)
         (%fd-call-with-session
          g 0
          (lambda (client session)
            (declare (ignore session))
            (let ((due (%fd-commits 120)))
              (is (< 4 (length (%fd-segments g))))
              ;; It was sent nothing: each roll asked, and none went.
              (is (= 0 (graph-db::retire-log g)))
              (is (equal due (%fd-log-ids g)))
              (is (= 0 (graph-db::feed-starts-above g)))
              (funcall let-through)
              (is (equal due (%fd-take client 120)))
              (is-true (%lg-wait-until
                        (lambda () (>= 2 (length (%fd-segments g))))
                        5))))))))))

(test a-master-with-no-slave-keeps-its-size
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (%fd-with-master (g dir :log-keep-size 8000)
      (let ((due (%fd-commits 200)))
        (graph-db::retire-log g)
        (let ((kept (%fd-kept-octets g)))
          ;; 8,000 octets at least, and fewer without the oldest.
          (is (<= 8000 (reduce #'+ kept)) "~S" kept)
          (is (> 8000 (reduce #'+ (rest kept))) "~S" kept)
          (is (<= 2 (length kept) 3) "~S" kept))
        (is (< 0 (graph-db::feed-starts-above g) (first (last due))))
        ;; What it kept is the log's end, whole.
        (let ((ids (%fd-log-ids g)))
          (is (equal ids (last due (length ids)))))))
    (%fd-with-master (g dir :log-keep-size nil)
      (let ((due (%fd-commits 200)))
        (is (= 0 (graph-db::retire-log g)))
        (is (< 5 (length (%fd-segments g))))
        (is (equal due (%fd-log-ids g)))))))

(test a-master-keeps-its-whole-log-unless-told
  "Nothing makes a slave from a copy of its master yet (GH #10099)."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (let ((due nil))
        (%fd-with-opened (g (%fd-make-master dir))
          (is (null (graph-db::graph-log-keep-size g)))
          (%fd-call-with-session
           g 0
           (lambda (client session)
             (declare (ignore session))
             (setf due (%fd-commits 200))
             (is (equal due (%fd-take client 200)))))
          (is (= 0 (graph-db::retire-log g)))
          (is (equal due (%fd-log-ids g))))
        (%fd-with-opened (g (%fd-open-master dir))
          (is (equal due (%fd-log-ids g)))
          (is (= 0 (graph-db::feed-starts-above g))))))))

(test a-reader-is-taken-on-against-a-log-that-does-not-move
  "A retirement holds the readers' lock from its floor to its last
delete: a reader that comes meanwhile is told where the log starts
after it, not before."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (%fd-with-master (g dir :log-keep-size 0)
      (let ((told :not-yet) (reader nil) (entered nil)
            (gate (bt:make-semaphore)))
        (%af-call-swapping
         'graph-db::commit-log-retire
         (lambda (old)
           (lambda (&rest arguments)
             (setf entered t)
             (bt:wait-on-semaphore gate :timeout 60)
             (apply old arguments)))
         (lambda ()
           ;; The first roll's retirement has its floor, and waits.
           (%fd-commits 60)
           (is-true (%lg-wait-until (lambda () entered) 5))
           (setf reader
                 (bt:make-thread
                  (lambda ()
                    (graph-db::call-as-log-reader
                     g (lambda () 0)
                     (lambda (starts-above) (setf told starts-above))))
                  :name "feed test reader"))
           (sleep 0.3)
           (is (eq :not-yet told))
           (is (= 0 (graph-db::feed-starts-above g)))
           (bt:signal-semaphore gate :count 10000)
           (bt:join-thread reader)))
        (is (integerp told))
        (is (plusp told))
        ;; It is off the list again, whatever it did.
        (is (null (graph-db::log-readers g)))))))

(test a-reader-is-listed-while-it-reads
  (%fd-with-master (g dir :log-keep-size 0)
    (let ((position 7))
      (is (eq :done
              (graph-db::call-as-log-reader
               g (lambda () position)
               (lambda (starts-above)
                 (is (= 0 starts-above))
                 (is (equal '(7) (mapcar #'funcall
                                         (graph-db::log-readers g))))
                 (setf position 9)
                 (is (equal '(9) (mapcar #'funcall
                                         (graph-db::log-readers g))))
                 :done))))
      (is (null (graph-db::log-readers g)))
      (signals simple-error
        (graph-db::call-as-log-reader
         g (lambda () 0)
         (lambda (starts-above)
           (declare (ignore starts-above))
           (error "the reader failed"))))
      (is (null (graph-db::log-readers g))))))

(defun %fd-deleted-during (thunk)
  "Call THUNK.  => the names of the files the engine deleted, in order."
  (let ((names '()))
    (%af-call-swapping
     'graph-db::%delete-file
     (lambda (old)
       (lambda (file &rest keys)
         (push (file-namestring file) names)
         (apply old file keys)))
     thunk)
    (reverse names)))

(test an-older-store-s-replication-logs-go-by-the-floor
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (let ((old nil))
        (%fd-with-opened (g (%fd-make-master dir))
          (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
          (%fd-close g)
          (setf old (%fd-age g)))
        (%fd-with-opened (g (%fd-open-master dir))
          (flet ((older ()
                   (remove-if-not (lambda (name)
                                    (search "replication-" name))
                                  (%fd-tx-names g))))
            (is (= 2 (length (older))))
            (is (= (1- (first old)) (graph-db::feed-starts-above g)))
            (%fd-commits 60)
            ;; A master keeps all unless it is told.
            (is (= 0 (graph-db::retire-log g)))
            (setf (graph-db::graph-log-keep-size g) 0)
            (%fd-call-gated
             'graph-db::stream-replication-log
             (lambda (let-through)
               (%fd-call-with-session
                g (first old)
                (lambda (client session)
                  (declare (ignore session))
                  ;; Inside the older logs: they stay, and so does
                  ;; every segment.
                  (is-true (%lg-wait-until
                            (lambda () (graph-db::log-readers g)) 5))
                  (let ((segments (%fd-segments g)))
                    (is (= 0 (graph-db::retire-log g)))
                    (is (= 2 (length (older))))
                    (is (equal segments (%fd-segments g))))
                  (funcall let-through)
                  (is (= 62 (length (%fd-take client 62))))
                  (is-true (%lg-wait-until
                            (lambda () (>= 2 (length (%fd-segments g))))
                            5))))))
            (is (null (older)))
            (is (< (first (last old)) (graph-db::feed-starts-above g)))))
        ;; The oldest first, and before any segment.
        (%fd-with-opened (g (%fd-make-master (merge-pathnames "b/" dir)))
          (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
          (%fd-close g)
          (%fd-age g))
        (let ((deleted
                (%fd-deleted-during
                 (lambda ()
                   (%fd-with-opened
                       (g (%fd-open-master (merge-pathnames "b/" dir)
                                           :log-keep-size 0))
                     (%fd-commits 60))))))
          (let* ((files (remove-if-not
                         (lambda (name)
                           (or (search "replication-" name)
                               (cl-ppcre:scan "^log-.*\\.vgl$" name)))
                         deleted))
                 (logs (subseq files 0 2)))
            (is (< 2 (length files)) "~S" files)
            (is (every (lambda (name) (search "replication-" name)) logs)
                "~S" files)
            (is (string< (first logs) (second logs)))))))))

(test an-older-store-s-last-log-waits-for-the-log-to-go-on-from-it
  "A leftover .txn file is logged above the id the commit log was made
for: the last older log stays until a segment's number says more, and
the feed starts where the two together do."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (let ((old nil))
        (%fd-with-opened (g (%fd-make-master dir))
          (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
          (%fd-close g)
          (setf old (%fd-age g :logged 2)))
        (%fd-with-opened (g (%fd-open-master dir :log-keep-size 0))
          (flet ((older ()
                   (remove-if-not (lambda (name)
                                    (search "replication-" name))
                                  (%fd-tx-names g))))
            ;; The log was made above the second; the third is in the
            ;; older log alone.
            (is (= (second old)
                   (graph-db::commit-log-starts-above
                    (graph-db::commit-log g))))
            (is (= 1 (length (older))))
            (is (= (1- (first old)) (graph-db::feed-starts-above g)))
            ;; Once a segment has gone, the log's own start is past it.
            (%fd-commits 60)
            (is-true (%lg-wait-until (lambda () (null (older))) 5))
            (is (<= (third old) (graph-db::feed-starts-above g)))))))))

(test a-master-s-close-and-open-retire-by-the-floor
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (let ((due nil))
        (%fd-with-opened (g (%fd-make-master dir))
          (setf due (%fd-commits 120))
          (is (< 4 (length (%fd-segments g))))
          ;; Told at its close.
          (setf (graph-db::graph-log-keep-size g) 5000)
          (%fd-close g)
          (let ((left (length (%fd-segments g))))
            (is (<= 2 left 3) "~D segments" left)))
        (%fd-with-opened (g (%fd-open-master dir :log-keep-size nil))
          (let ((ids (%fd-log-ids g)))
            (is (equal ids (last due (length ids))))
            (is (< 0 (length ids) 120))))
        ;; And at its open.
        (%fd-with-opened (g (%fd-open-master dir :log-keep-size 0))
          (is (= 1 (length (%fd-segments g))))
          (is (= (first (last due)) (graph-db::feed-starts-above g))))))))

(test an-older-store-s-logs-count-in-the-size-kept
  "They are the feed's oldest part: they stay while what comes after
them is less than the size, and go once it is more."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (%fd-with-opened (g (%fd-make-master dir))
        (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
        (%fd-close g)
        (%fd-age g))
      (%fd-with-opened (g (%fd-open-master dir :log-keep-size 1000000))
        (flet ((older ()
                 (count-if (lambda (name) (search "replication-" name))
                           (%fd-tx-names g))))
          (is (= 2 (older)))
          (%fd-commits 30)
          (is (= 0 (graph-db::retire-log g)))
          (is (= 2 (older)))
          ;; The commit log holds more than 2,000 octets below the mark.
          (setf (graph-db::graph-log-keep-size g) 2000)
          (graph-db::retire-log g)
          (is (= 0 (older))))))))

;;; --- A slave that is behind the log's start (GH #10080) -------------------
;;; The spec's section 17: it is refused, and says so; nothing makes it
;;; again from a copy of its master yet (GH #10099).

(defun %fd-logged-during (thunk)
  "Call THUNK.  => what any thread logged meanwhile, from INFO up: the
suites run at ERROR."
  (let* ((text (make-string-output-stream))
         (root log4cl:*root-logger*)
         (level (log4cl:logger-log-level root))
         (appender (make-instance 'log4cl:fixed-stream-appender
                                  :stream text
                                  :layout (make-instance
                                           'log4cl:simple-layout))))
    (log4cl:add-appender root appender)
    (log4cl:set-log-level root log4cl:+log-level-info+)
    (unwind-protect (funcall thunk)
      (log4cl:set-log-level root level)
      (log4cl:remove-appender root appender))
    (get-output-stream-string text)))

(defun %fd-ends-p (session)
  (%lg-wait-until (lambda () (not (bt:thread-alive-p session))) 5))

(test a-slave-behind-the-log-s-start-is-sent-nothing
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (%fd-with-master (g dir :log-keep-size 0)
      (%fd-commits 60)
      (graph-db::retire-log g)
      (let ((start (graph-db::feed-starts-above g)))
        (is (plusp start))
        (is (= start (getf (graph-db::handshake-plist g)
                           :log-starts-above)))
        (dolist (from (list 0 (1- start)))
          (let ((said
                  (%fd-logged-during
                   (lambda ()
                     (%fd-call-with-session
                      g from
                      (lambda (client session)
                        (is-true (%fd-ends-p session) "from ~D" from)
                        ;; Closed, with nothing sent.
                        (is (null (ignore-errors
                                   (%fd-next client 1/2)))
                            "from ~D" from)))))))
            (is (search (format nil "at transaction ~D" from) said)
                "~S" said)
            (is (search (format nil "starts above ~D" start) said)
                "~S" said)))
        (is (null (graph-db::log-readers g)))))))

(test a-slave-at-the-log-s-start-is-fed
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (%fd-with-master (g dir :log-keep-size 0)
      (%fd-commits 60)
      (graph-db::retire-log g)
      (let ((start (graph-db::feed-starts-above g))
            (due (%fd-log-ids g)))
        (is (plusp start))
        (is (plusp (length due)))
        (is (< start (first due)))
        (%fd-call-with-session
         g start
         (lambda (client session)
           (declare (ignore session))
           (is (equal due (%fd-take client (length due))))))))))

(defun %fd-recorded (count)
  "A master's handshake and COUNT transactions of its log."
  (%sv-recording (make-list count :initial-element 1)))

(test a-slave-that-is-behind-stops-and-says-so
  (let ((handshake (copy-list (%fd-recorded 0))))
    (setf (getf handshake :log-starts-above) 5)
    (with-temp-directory (dir)
      (%fd-with-slave (g stub ended-by dir)
          (handshake #'identity #'identity)
        (is-true (%sv-wait #'ended-by))
        (let ((c (ended-by)))
          (is (typep c 'graph-db:slave-behind-error))
          (when (typep c 'graph-db:slave-behind-error)
            (is (= 0 (graph-db:slave-behind-error-have c)))
            (is (= 5 (graph-db:slave-behind-error-starts-above c)))
            (is (search "made again" (princ-to-string c)))))
        (is (not (%sv-following-p g)))
        ;; It closed that connection, and made no other.
        (sleep (* 2.5 graph-db::*slave-reconnect-delay*))
        (is (equal '(:closed) (%sv-asked-ids stub)))))))

(test a-slave-ignores-a-start-it-is-not-below
  (multiple-value-bind (handshake txs) (%fd-recorded 3)
    (let ((last (first (first (last txs))))
          (handshake (copy-list handshake)))
      (with-temp-directory (dir)
        (%fd-with-slave (g stub ended-by dir)
            (handshake (lambda (s) (apply #'%fd-send s txs)))
          (is-true (%sv-reaches g last)))
        ;; Exactly at the start: it has all that went.
        (setf (getf handshake :log-starts-above) last)
        (%fd-with-slave (g stub ended-by dir)
            (handshake #'identity)
          (is-true (%sv-wait (lambda () (%sv-asked stub)) 5))
          (is (equal (list last) (%sv-asked-ids stub)))
          (is (null (ended-by))))))))

(test a-handshake-without-a-start-is-an-older-master-s
  (let ((handshake (copy-list (%fd-recorded 0))))
    (is-true (remf handshake :log-starts-above)
             "this engine's master says where its log starts")
    (with-temp-directory (dir)
      (%fd-with-slave (g stub ended-by dir)
          (handshake #'identity)
        (is-true (%sv-wait (lambda () (%sv-asked stub)) 5))
        (is (equal '(0) (%sv-asked-ids stub)))
        (is (null (ended-by)))))))

(test a-slave-behind-an-older-store-s-logs-is-refused
  "A store that was plain before an older engine made it a master: its
replication logs begin above its first transaction.  A slave below
them was sent what they hold, with a gap."
  (with-temp-directory (dir)
    (let ((old nil))
      (%fd-with-opened (g (%fd-make-master dir))
        (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
        (%fd-close g)
        (let* ((tx (graph-db::persistent-transaction-directory g))
               (log (graph-db::open-commit-log tx))
               (records (%lg-kinds log)))
          (graph-db::close-commit-log log)
          (setf old (%fd-age g))
          ;; The first of them was never logged.
          (delete-file (graph-db::replication-log-pathname g (first old)))
          (%sv-write-file
           (graph-db::replication-log-pathname g (second old))
           (%sv-octets (loop for (id nil body) in (rest records)
                             collect (%fd-with-id id body))))))
      (%fd-with-opened (g (%fd-open-master dir))
        (%sv-commit "n0")
        (is (= (1- (second old)) (graph-db::feed-starts-above g)))
        (is (plusp (graph-db::feed-starts-above g)))
        (%fd-call-with-session
         g 0
         (lambda (client session)
           (is-true (%fd-ends-p session))
           (is (null (ignore-errors (%fd-next client 1/2))))))
        (%fd-call-with-session
         g (1- (second old))
         (lambda (client session)
           (declare (ignore session))
           (is (equal (append (rest old) (list (%fd-mark g)))
                      (%fd-take client 3)))))))))

(defun %fd-without-last-record (tx)
  "Leave the commit log in TX, a closed store's, without its last record,
as a power loss can.  => that record's id."
  (let* ((log (graph-db::open-commit-log tx))
         (records (%lg-kinds log)))
    (graph-db::close-commit-log log)
    (graph-db::delete-commit-log-segments tx)
    (let ((log (graph-db::open-commit-log tx)))
      (loop for (id kind body) in (butlast records)
            do (graph-db::commit-log-append log id body
                                            (graph-db::crc32c body)
                                            :kind kind))
      (graph-db::close-commit-log log))
    (first (first (last records)))))

(test an-id-is-drawn-above-a-mark-with-no-record
  "The mark's file outlived its record in a power loss, and a pull's
frontier may have been that mark: the id is not given again
\(docs/tla/README.md, \"a mark that a power loss takes back\")."
  (with-temp-directory (dir)
    (let ((lost nil))
      (%fd-with-opened (g (%fd-make-master dir))
        (dotimes (i 3) (%sv-commit (format nil "c~D" i)))
        (%fd-close g)
        (setf lost (%fd-without-last-record
                    (graph-db::persistent-transaction-directory g))))
      (%fd-with-opened (g (%fd-open-master dir))
        (is (= lost (%fd-mark g)))
        (is (= 2 (length (%fd-log-ids g))))
        (%sv-commit "next")
        (is (< lost (%fd-mark g)))
        (is (< lost (first (last (%fd-log-ids g)))))))))

(test a-kill-before-each-delete-of-a-retirement
  "An older engine's replication logs, then segments, the oldest first:
a copy of the store as a kill before each delete leaves it opens, says
where its feed starts, and sends every transaction above that."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (let ((all nil) (copies '()))
        (%fd-with-opened (g (%fd-make-master dir))
          (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
          (%fd-close g)
          (setf all (%fd-age g)))
        (unwind-protect
             (progn
               (%fd-with-opened (g (%fd-open-master dir))
                 (setf all (append all (%fd-commits 40)))
                 (setf (graph-db::graph-log-keep-size g) 0)
                 (%af-call-swapping
                  'graph-db::%delete-file
                  (lambda (old)
                    (lambda (file &rest keys)
                      (let ((name (file-namestring file))
                            (copy (make-temp-directory)))
                        (graph-db::%copy-directory-tree (namestring dir)
                                                        copy)
                        (push (cons name copy) copies))
                      (apply old file keys)))
                  (lambda () (graph-db::retire-log g))))
               (setf copies (reverse copies))
               ;; Two older logs first, then segments.
               (is (< 4 (length copies)))
               (is (every (lambda (copy) (search "replication-" (car copy)))
                          (subseq copies 0 2)))
               (is (notany (lambda (copy) (search "replication-" (car copy)))
                           (nthcdr 2 copies)))
               (let ((starts '()))
                 (loop for (name . copy) in copies
                       do (%fd-with-opened
                              (g (%fd-open-master copy
                                                  :if-not-closed :recover))
                            (let* ((start (graph-db::feed-starts-above g))
                                   (due (remove-if (lambda (id)
                                                     (<= id start))
                                                   all)))
                              (push start starts)
                              (%fd-call-with-session
                               g start
                               (lambda (client session)
                                 (declare (ignore session))
                                 (is (equal due
                                            (%fd-take client (length due)))
                                     "before ~A, from ~D" name start)
                                 (is (null (%fd-next client 1/4))
                                     "before ~A" name))))))
                 ;; The start only moves on, and did.
                 (is (apply #'>= starts))
                 (is (< (first (last starts)) (first starts)))))
          (loop for (nil . copy) in copies
                do (ignore-errors (%delete-temp-directory copy))))))))

(test a-session-whose-segment-went-ends
  "Its floor keeps that from happening.  If a segment goes all the same
with a record the session has not had, the session ends and says why:
the slave connects again, and is looked at as any other."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (%fd-with-master (g dir)
      (let ((first (%fd-commits 3))
            (gate (bt:make-semaphore))
            (calls 0)
            (said nil))
        (%af-call-swapping
         'graph-db::stream-log-records
         (lambda (old)
           (lambda (graph session)
             ;; The first read goes through; the next ones wait.
             (when (< 1 (incf calls))
               (bt:wait-on-semaphore gate :timeout 60))
             (funcall old graph session)))
         (lambda ()
           (setf said
                 (%fd-logged-during
                  (lambda ()
                    (%fd-call-with-session
                     g 0
                     (lambda (client session)
                       (is (equal first (%fd-take client 3)))
                       (is-true (%lg-wait-until (lambda () (< 1 calls)) 5))
                       ;; Past its place, and the segments go under it.
                       (%fd-commits 40)
                       (is (plusp (graph-db::commit-log-retire
                                   (graph-db::commit-log g)
                                   (%fd-mark g))))
                       (bt:signal-semaphore gate :count 10000)
                       (is-true (%fd-ends-p session))
                       (is (null (ignore-errors
                                  (%fd-next client 1/2)))))))))))
        (is (search "was retired before its reader had all of it" said)
            "~S" said)))))

(test a-close-that-cannot-have-its-floor-retires-nothing
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (let ((due nil))
        (%fd-with-opened (g (%fd-make-master dir :log-keep-size 0))
          ;; Nothing goes while it runs either.
          (%af-call-swapping
           'graph-db::log-retire-floor
           (lambda (old)
             (declare (ignore old))
             (lambda (&rest arguments)
               (declare (ignore arguments))
               (error "the floor cannot be read")))
           (lambda ()
             (setf due (%fd-commits 30))
             (is (< 2 (length (%fd-segments g))))
             (finishes (%fd-close g))
             ;; Nor does an open fail for it.
             (%fd-with-opened (g (%fd-open-master dir :log-keep-size 0))
               (is (equal due (%fd-log-ids g)))))))
        (%fd-with-opened (g (%fd-open-master dir))
          (is (equal due (%fd-log-ids g))))))))

(test an-older-log-goes-once-its-reader-is-past-it
  "Two of them with records: a reader inside the second keeps it, and
lets the first go; one that another program holds stays for the next
time, with all after it."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (let ((old nil))
        (%fd-with-opened (g (%fd-make-master dir))
          (dotimes (i 4) (%sv-commit (format nil "o~D" i)))
          (%fd-close g)
          (let* ((tx (graph-db::persistent-transaction-directory g))
                 (log (graph-db::open-commit-log tx))
                 (records (%lg-kinds log)))
            (graph-db::close-commit-log log)
            (setf old (%fd-age g))
            ;; The first two in one log, the others in the next.
            (flet ((write-log (records)
                     (%sv-write-file
                      (graph-db::replication-log-pathname
                       g (first (first records)))
                      (%sv-octets (loop for (id nil body) in records
                                        collect (%fd-with-id id body))))))
              (write-log (subseq records 0 2))
              (write-log (subseq records 2)))
            (delete-file (graph-db::replication-log-pathname
                          g (1+ (fourth old))))))
        (%fd-with-opened (g (%fd-open-master dir))
          (flet ((older ()
                   (sort (remove-if-not (lambda (name)
                                          (search "replication-" name))
                                        (%fd-tx-names g))
                         #'string<)))
            (let ((both (older)))
              (is (= 2 (length both)))
              (setf (graph-db::graph-log-keep-size g) 0)
              (graph-db::call-as-log-reader
               g (lambda () (third old))
               (lambda (starts-above)
                 (is (= (1- (first old)) starts-above))
                 ;; Held: nothing goes, and it is no error.
                 (%af-call-swapping
                  'graph-db::%delete-file
                  (lambda (old-function)
                    (lambda (file &rest keys)
                      (if (search "replication-" (file-namestring file))
                          (error "~A is held" file)
                          (apply old-function file keys))))
                  (lambda ()
                    (is (= 0 (graph-db::retire-log g)))
                    (is (equal both (older)))))
                 ;; The first, which the reader is past; not the
                 ;; second, which it is inside.
                 (graph-db::retire-log g)
                 (is (equal (rest both) (older)))
                 (is (= (second old) (graph-db::feed-starts-above g)))))
              (graph-db::retire-log g)
              (is (null (older)))
              ;; Read again, not remembered (GH #10110).
              (is (= 0 (graph-db::older-feed-end g))))))))))

;;; --- What the review of #10080 found --------------------------------------

(test an-older-master-opened-plain-keeps-its-replication-logs
  "An older engine wrote no note that its store feeds: its replication
logs say so.  An open as a plain store, by a script or by
MIGRATE-GRAPH's read of its source, lets none of them go."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (let ((old nil) (plain nil))
        (%fd-with-opened (g (%fd-make-master dir))
          (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
          (%fd-close g)
          (setf old (%fd-age g))
          (is (not (member graph-db::*log-feed-name* (%fd-tx-names g)
                           :test #'string=))))
        (dotimes (i 2)
          (%fd-with-opened (g (open-graph *ix-graph-name* (namestring dir)
                                          :buffer-pool-size 1000))
            (when (zerop i)
              (setf plain (%fd-commits 20)))
            (graph-db::retire-log g)
            (is (= 2 (count-if (lambda (name) (search "replication-" name))
                               (%fd-tx-names g))))
            (is (equal plain (%fd-log-ids g)))))
        (%fd-with-opened (g (%fd-open-master dir))
          (is (= (1- (first old)) (graph-db::feed-starts-above g)))
          (%fd-call-with-session
           g 0
           (lambda (client session)
             (declare (ignore session))
             (is (equal (append old plain) (%fd-take client 23))))))))))

(test an-older-engine-s-store-comes-through
  "The spec's test 6 as a whole: a master of an engine before the log,
with a .txn file left and a slave inside its replication logs.  Opened
by this engine, the slave gets the leftover commit and the rest in
order; when it has them, and the store is told to keep none, the older
logs go."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (let ((old nil))
        (%fd-with-opened (g (%fd-make-master dir))
          (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
          (%fd-close g)
          (setf old (%fd-age g :logged 2)))
        (%fd-with-opened (g (%fd-open-master dir :log-keep-size 0))
          (flet ((older ()
                   (remove-if-not (lambda (name)
                                    (search "replication-" name))
                                  (%fd-tx-names g))))
            (is (= (third old) (%fd-mark g)))
            (is (= 1 (length (older))))
            (%fd-call-with-session
             g (first old)
             (lambda (client session)
               (declare (ignore session))
               (let ((new (%fd-commits 40)))
                 (is (equal (append (rest old) new)
                            (%fd-take client 42)))
                 (is (null (%fd-next client 1/2)))
                 (is-true (%lg-wait-until
                           (lambda ()
                             (and (null (older))
                                  (= 1 (length (%fd-segments g)))))
                           5))
                 (is (= (first (last new))
                        (first (last (%fd-log-ids g)))))))))))
      nil)))

;;; --- An older store opened first in a role that does not feed -------------
;;; GH #10109, and what its reading found.

(defun %fd-open-plain (dir &rest keys)
  (apply #'open-graph *ix-graph-name* (namestring dir)
         :buffer-pool-size 1000 keys))

(test a-leftover-file-that-a-plain-open-applies-is-fed
  "An older master's .txn file that no replication log holds, and a
first open as a plain store: its slave is sent it all the same."
  (with-temp-directory (dir)
    (let ((old nil) (plain nil))
      (%fd-with-opened (g (%fd-make-master dir))
        (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
        (%fd-close g)
        (setf old (%fd-age g :logged 2)))
      (%fd-with-opened (g (%fd-open-plain dir))
        (is (= (third old) (%fd-mark g)))
        (setf plain (%fd-commits 2)))
      (%fd-with-opened (g (%fd-open-master dir))
        (%fd-call-with-session
         g (second old)
         (lambda (client session)
           (declare (ignore session))
           (is (equal (append (last old) plain)
                      (%fd-take client 3 2)))))))))

(test an-older-plain-store-lets-go-of-its-segments
  "An engine before the commit log made a replication log at each open
of any store, and wrote in a master's and a peer's alone: an empty one
is no feed, and keeps no segment."
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (%fd-with-opened (g (make-graph *ix-graph-name* (namestring dir)
                                      :buffer-pool-size 1000))
        (%sv-commit "o0")
        (%fd-close g)
        (dolist (file (uiop:directory-files
                       (graph-db::persistent-transaction-directory g)))
          (delete-file file))
        (dolist (id '(1 2))
          (%sv-write-file (graph-db::replication-log-pathname g id)
                          (graph-db::make-byte-vector 0))))
      (%fd-with-opened (g (%fd-open-plain dir))
        (let ((new (%fd-commits 40)))
          (graph-db::retire-log g)
          ;; Five of them before the fix.
          (is (= 1 (length (%fd-segments g))))
          (is (= (first (last new)) (first (last (%fd-log-ids g)))))
          ;; And the empty files with them.
          (is (not (find-if (lambda (name) (search "replication-" name))
                            (%fd-tx-names g)))))))))

(test an-older-slave-lets-go-of-its-segments
  "The twin of the plain store above: a slave feeds nobody, and an older
engine left it an empty replication log all the same."
  (multiple-value-bind (handshake txs)
      (%sv-recording (make-list 40 :initial-element 3))
    (let ((last (first (first (last txs)))))
      (with-temp-directory (dir)
        (%tl-with ((graph-db::*log-segment-size* 4096))
          (%fd-with-slave (g stub ended-by dir) (handshake #'identity)
            (%sv-write-file (graph-db::replication-log-pathname g 1)
                            (graph-db::make-byte-vector 0)))
          (%fd-with-slave (g stub ended-by dir)
              (handshake (lambda (s) (apply #'%fd-send s txs)))
            (is-true (%sv-reaches g last))
            (is-true (%lg-wait-until
                      (lambda ()
                        (plusp (graph-db::commit-log-starts-above
                                (graph-db::commit-log g))))
                      5))
            (is (not (find-if (lambda (name) (search "replication-" name))
                              (%fd-tx-names g))))))))))

(test the-older-logs-are-read-through-once
  "GH #10110: their last id is read at the first call, and again only
after an open has logged a file it recovers, or a retirement has deleted
one of them."
  (with-temp-directory (dir)
    (let ((old nil) (reads 0))
      (%fd-with-opened (g (%fd-make-master dir))
        (dotimes (i 3) (%sv-commit (format nil "o~D" i)))
        (%fd-close g)
        (setf old (%fd-age g)))
      (%af-call-swapping
       'graph-db::read-older-feed-end
       (lambda (read)
         (lambda (graph) (incf reads) (funcall read graph)))
       (lambda ()
         (%fd-with-opened (g (%fd-open-master dir))
           (dotimes (i 5)
             (is (= (1- (first old)) (graph-db::feed-starts-above g))))
           (%fd-call-with-session
            g 0
            (lambda (client session)
              (declare (ignore session))
              (is (equal old (%fd-take client 3)))))
           (is (= 1 reads))
           ;; A file that an open recovers is logged there.
           (let* ((id (1+ (third old)))
                  (logs (graph-db::all-replication-logs g))
                  (packets (rest (first (last (%sv-log-transactions
                                               (first logs))))))
                  (file (make-pathname
                         :name (format nil "~16,'0X" id) :type "txn"
                         :defaults (first logs))))
             (%sv-write-file file (%fd-with-id id (%sv-octets packets)))
             (graph-db::log-recovered-transactions g (list file))
             (delete-file file)
             (is (= id (graph-db::older-feed-end g)))
             (is (= id (graph-db::older-feed-end g)))
             (is (= 2 reads)))))))))
