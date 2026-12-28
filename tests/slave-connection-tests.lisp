;;;; tests/slave-connection-tests.lisp -- a slave whose connection ends
;;;; (GH #549), and a master's log read while it is appended to
;;;; (GH #547).  One end is always a stub: two real ends in one image
;;;; share global state, so they are tests/replication/'s, in two
;;;; processes.  The protocol's TLA+ spec is GH #548's.

(in-package #:graph-db/test)

(def-suite slave-connection-suite
  :description "The connection between a slave and its master."
  :in graph-db-suite)

(in-suite slave-connection-suite)

;;; The schema is count-index-tests', as in replicated-apply-tests.

;;; --- What a master sends --------------------------------------------------

(defun %sv-commit (key &optional (claims 1))
  "Commit CLAIMS claims to *GRAPH* in one transaction."
  (with-transaction ()
    (dotimes (i claims)
      (make-ix-claim :ns "ops" :key (format nil "~A-~D" key i) :rel "at"))))

(defun %sv-header (packet)
  "PACKET as a transaction's header, or NIL when it is a write."
  (when (= (aref packet 9) (char-code #\t))
    (graph-db::deserialize-tx-header-vector packet)))

(defun %sv-log-transactions (file)
  "The transactions of the replication log FILE, each (ID . PACKETS)."
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (loop for packet = (graph-db::read-stream-packet in)
          while packet
          collect (let ((header (%sv-header packet)))
                    (list* (graph-db::transaction-id header) packet
                           (loop repeat (graph-db::write-count header)
                                 collect (graph-db::read-stream-packet
                                          in)))))))

(defun %sv-packets (octets)
  "OCTETS, packets end to end, as a list of packets."
  (loop with offset = 0
        while (< offset (length octets))
        collect (let ((size (graph-db::deserialize-uint64 octets offset)))
                  (prog1 (subseq octets offset (+ offset size))
                    (incf offset size)))))

(defun %sv-logged (g)
  "The transactions in the commit log of the master G, each (ID .
PACKETS) as a slave is sent them: with the id in the header."
  (let ((txs '()))
    (graph-db::map-commit-log
     (lambda (id kind body)
       (declare (ignore kind))
       (let ((packets (subseq body 0 (graph-db::record-packets-end body))))
         (graph-db::serialize-uint64 packets id
                                     graph-db::+tx-header-id-offset+)
         (push (cons id (%sv-packets packets)) txs)))
     (graph-db::commit-log g))
    (nreverse txs)))

(defmacro %sv-with-master ((g) &body body)
  "Run BODY with G and *GRAPH* a master in a scratch directory."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,g (make-graph *ix-graph-name* (namestring ,dir)
                              :master-p t :replication-port 0
                              :replication-key "k"
                              :buffer-pool-size 1000))
              (*graph* ,g))
         (unwind-protect (progn ,@body)
           (close-graph ,g :snapshot-p nil)
           (collect-garbage))))))

(defun %sv-recording (claims-per-transaction)
  "A master's handshake plist, and the transactions it logged, one for
each count in CLAIMS-PER-TRANSACTION."
  (%sv-with-master (g)
    (loop for n in claims-per-transaction
          for k from 0
          do (%sv-commit (format nil "t~D" k) n))
    (values (graph-db::handshake-plist g) (%sv-logged g))))

(defun %sv-send (socket &rest packets)
  (dolist (packet packets)
    (graph-db::write-packet packet socket)))

;;; --- A stub master, and a real slave --------------------------------------

(defstruct (%sv-stub (:conc-name %sv-))
  listener thread stop
  ;; One (TIME . %SV-AUTH's answer) a connection, the latest first.
  (asked '()))

(defun %sv-port (stub)
  (usocket:get-local-port (%sv-listener stub)))

(defun %sv-auth (stub socket)
  "What the slave answers to the handshake: its highest id, :CLOSED when
it closes the connection instead, NIL when STUB is stopped first."
  (loop until (%sv-stop stub)
        when (graph-db::wait-for-socket socket 1/5)
          return (handler-case
                     (getf (graph-db::read-plist-packet socket)
                           :highest-transaction-id)
                   (error () :closed))))

(defun %sv-serve (stub handshake sessions)
  "Accept a connection for each of SESSIONS: shake hands, note what the
slave answered, call the session on the socket and close it.  The last
one's is held open until STUB is stopped."
  (loop until (or (%sv-stop stub) (null sessions))
        when (graph-db::wait-for-socket (%sv-listener stub) 1/5)
          do (let ((socket (usocket:socket-accept
                            (%sv-listener stub)
                            :element-type '(unsigned-byte 8)))
                   (at (get-internal-real-time)))
               (unwind-protect
                    (ignore-errors
                     (graph-db::write-plist-packet handshake socket)
                     (let ((auth (%sv-auth stub socket)))
                       (push (cons at auth) (%sv-asked stub))
                       (when (integerp auth)
                         (funcall (pop sessions) socket)
                         (unless sessions
                           (loop until (%sv-stop stub)
                                 do (sleep 1/20))))))
                 (ignore-errors (usocket:socket-close socket))))))

(defun %sv-serve-keeping (stub handshake sessions)
  "As %SV-SERVE, but every connection stays open, and silent after its
session, until STUB is stopped: a master that vanished closes nothing
(GH #552)."
  (let ((open '()))
    (unwind-protect
         (loop until (%sv-stop stub)
               when (graph-db::wait-for-socket (%sv-listener stub) 1/5)
                 do (let ((socket (usocket:socket-accept
                                   (%sv-listener stub)
                                   :element-type '(unsigned-byte 8)))
                          (at (get-internal-real-time)))
                      (push socket open)
                      (ignore-errors
                       (graph-db::write-plist-packet handshake socket)
                       (let ((auth (%sv-auth stub socket)))
                         (push (cons at auth) (%sv-asked stub))
                         (when (and (integerp auth) sessions)
                           (funcall (pop sessions) socket))))))
      (dolist (socket open)
        (ignore-errors (usocket:socket-close socket))))))

(defun %sv-start-stub (handshake sessions &key keep-open)
  "A stub master on a port of its own, serving SESSIONS; with KEEP-OPEN
it never closes a connection (%SV-SERVE-KEEPING)."
  (let ((stub (make-%sv-stub
               :listener (usocket:socket-listen
                          "127.0.0.1" 0 :reuse-address t
                          :element-type '(unsigned-byte 8)))))
    (setf (%sv-thread stub)
          (bordeaux-threads:make-thread
           (lambda ()
             (if keep-open
                 (%sv-serve-keeping stub handshake sessions)
                 (%sv-serve stub handshake sessions)))
           :name "stub master"))
    stub))

(defun %sv-stop-stub (stub)
  (setf (%sv-stop stub) t)
  (when (bordeaux-threads:thread-alive-p (%sv-thread stub))
    (bordeaux-threads:join-thread (%sv-thread stub)))
  (ignore-errors (usocket:socket-close (%sv-listener stub))))

(defun %sv-make-slave (dir port)
  (make-graph *ix-graph-name* (namestring dir)
              :slave-p t :master-host "127.0.0.1"
              :replication-port port :replication-key "k"
              :buffer-pool-size 1000))

(defun %sv-following-p (g)
  (bordeaux-threads:thread-alive-p (graph-db::slave-thread g)))

(defmacro %sv-with-slave ((g stub ended-by) (handshake &rest sessions)
                          &body body)
  "Run BODY with G a slave of STUB, which serves SESSIONS, and (ENDED-BY)
the error that ended its following, or NIL."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,stub (%sv-start-stub ,handshake (list ,@sessions)))
              (,g (%sv-make-slave ,dir (%sv-port ,stub)))
              (*graph* ,g))
         (flet ((,ended-by () (graph-db:replication-ended-by ,g)))
           (declare (ignorable (function ,ended-by)))
           (unwind-protect (progn ,@body)
             (%sv-stop-stub ,stub)
             (close-graph ,g :snapshot-p nil)
             (collect-garbage)))))))

(defun %sv-wait (predicate &optional (seconds 15))
  "Wait for PREDICATE.  => its value, NIL after SECONDS without one."
  (loop repeat (* 20 seconds)
        thereis (funcall predicate)
        do (sleep 1/20)))

(defun %sv-reaches (g id)
  "Wait for the slave G to have applied the transaction ID."
  (%sv-wait (lambda () (= id (graph-db::load-highest-transaction-id g)))))

(defun %sv-asked-ids (stub)
  "The highest id the slave gave at each connection, in order."
  (reverse (mapcar #'cdr (%sv-asked stub))))

;;; --- GH #549: the connection ends -----------------------------------------

(test a-slave-reconnects-when-the-connection-ends-between-transactions
  "The slave connects again, asks from the highest id it applied, and
holds what the master committed meanwhile, each claim once."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (%sv-with-slave (g stub ended-by)
          (handshake
           (lambda (s) (apply #'%sv-send s tx1))
           (lambda (s) (apply #'%sv-send s tx2)))
        (is-true (%sv-reaches g id2) "the second transaction arrives")
        (is (null (ended-by)))
        (is (equal (list 0 id1) (%sv-asked-ids stub)))
        (is (equal (list 3 '(3 nil) id2) (%ra-state g)))))))

(test a-slave-reconnects-when-the-connection-ends-inside-a-transaction
  "After the header, after one of two writes, and inside a write: the
part is not applied, and the whole is asked for again."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (destructuring-bind (header write1 write2) tx2
        (dolist (part (list (list header)
                            (list header write1)
                            (list header write1
                                  (subseq write2 0 (floor (length write2)
                                                          2)))))
          (%sv-with-slave (g stub ended-by)
              (handshake
               (lambda (s) (apply #'%sv-send s (append tx1 part)))
               (lambda (s) (apply #'%sv-send s tx2)))
            (is-true (%sv-reaches g id2) "~D packets" (length part))
            (is (null (ended-by)))
            (is (equal (list 0 id1) (%sv-asked-ids stub)))
            (is (equal (list 3 '(3 nil) id2) (%ra-state g)))))))))

(test a-slave-reconnects-after-what-it-cannot-decode
  "A header where a write is due, as GH #547 sent one, and a write where
a header is due."
  (multiple-value-bind (handshake txs) (%sv-recording '(2))
    (destructuring-bind ((id header write1 write2)) txs
      (dolist (bad (list (list header write1 header write1 write2)
                         (list write1)))
        (%sv-with-slave (g stub ended-by)
            (handshake
             (lambda (s) (apply #'%sv-send s bad))
             (lambda (s) (%sv-send s header write1 write2)))
          (is-true (%sv-reaches g id) "~D packets" (length bad))
          (is (null (ended-by)))
          (is (equal '(0 0) (%sv-asked-ids stub)))
          (is (equal (list 2 '(2 nil) id) (%ra-state g))))))))

(test a-file-a-killed-slave-left-does-not-stop-it
  "A slave of an engine before GH #10078, killed while it received a
transaction, left that transaction's temporary file.  This engine writes
none, and takes the same transaction beside one."
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind ((id . tx)) txs
      (let ((slave nil))
        (%sv-with-slave (g stub ended-by)
            (handshake
             (lambda (s)
               (%sv-wait (lambda () slave))
               (with-open-file
                   (out (make-pathname
                         :name (format nil "~16,'0X" id)
                         :type "txn-replica-tmp"
                         :defaults (graph-db::persistent-transaction-directory
                                    slave))
                        :direction :output
                        :element-type '(unsigned-byte 8))
                 (write-sequence (first tx) out)
                 (write-sequence (second tx) out)
                 (write-sequence (second tx) out))
               (apply #'%sv-send s tx)))
          (setf slave g)
          (is-true (%sv-reaches g id))
          (is (null (ended-by)))
          (is (equal (list 1 '(1 nil) id) (%ra-state g))))))))

(defmacro %sv-with-reconnect-delay ((seconds) &body body)
  "SETF, not a binding: the slave's loop runs in another thread."
  (let ((old (gensym "OLD")))
    `(let ((,old graph-db::*slave-reconnect-delay*))
       (setf graph-db::*slave-reconnect-delay* ,seconds)
       (unwind-protect (progn ,@body)
         (setf graph-db::*slave-reconnect-delay* ,old)))))

(defun %sv-gaps (stub)
  "Seconds between one connection and the next, in order."
  (loop for (a b) on (reverse (mapcar #'car (%sv-asked stub)))
        while b
        collect (/ (- b a) internal-time-units-per-second)))

(test a-slave-waits-longer-each-time-until-a-transaction-arrives
  "Four connections that bring nothing are followed by waits that
double; one that brings a transaction, by the first wait again."
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind ((id . tx)) txs
      (%sv-with-reconnect-delay (1/5)
        (%sv-with-slave (g stub ended-by)
            (handshake #'identity #'identity #'identity #'identity
                       (lambda (s) (apply #'%sv-send s tx))
                       #'identity)
          (is-true (%sv-wait (lambda () (= 6 (length (%sv-asked stub))))))
          (is (null (ended-by)))
          (is (equal (list 0 0 0 0 0 id) (%sv-asked-ids stub)))
          (let ((gaps (%sv-gaps stub)))
            ;; At least: a millisecond clock may round a gap down.
            (is (every #'>= gaps '(19/100 39/100 79/100 159/100))
                "~S" (mapcar #'float gaps))
            (is (< (fifth gaps) 16/10) "~S" (mapcar #'float gaps))))))))

(test a-slave-closes-while-it-waits-to-reconnect
  "Nothing listens on the port, and the next attempt is a minute away."
  (with-temp-directory (dir)
    (%sv-with-reconnect-delay (60)
      (let ((g (%sv-make-slave dir 1)))
        (sleep 1/2)
        (is-true (%sv-following-p g)
                 "a refused connection does not end it")
        (let ((start (get-internal-real-time)))
          (close-graph g :snapshot-p nil)
          (is (< (/ (- (get-internal-real-time) start)
                    internal-time-units-per-second)
                 20)))
        (is (null (graph-db:replication-ended-by g)))
        (collect-garbage)))))

(test a-slave-closes-while-its-master-says-nothing
  "The master accepts the connection and never shakes hands."
  (with-temp-directory (dir)
    (let* ((listener (usocket:socket-listen "127.0.0.1" 0))
           (g (%sv-make-slave dir (usocket:get-local-port listener))))
      (unwind-protect
           (progn
             (sleep 1/2)
             (setf (graph-db::stop-replication-p g) t)
             (is-true (%sv-wait (lambda () (not (%sv-following-p g)))))
             (is (null (graph-db:replication-ended-by g))))
        ;; Closing the listener ends a loop that is still reading.
        (usocket:socket-close listener)
        (close-graph g :snapshot-p nil)
        (collect-garbage)))))

(define-condition %sv-apply-failed (error) ())

(test a-slave-stops-at-a-transaction-it-cannot-apply
  "Connecting again would bring the same transaction, so the error is
signalled, not retried."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 1))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (declare (ignore id2))
      (let ((slave nil))
        (%sv-with-slave (g stub ended-by)
            (handshake
             (lambda (s)
               (apply #'%sv-send s tx1)
               (%sv-wait (lambda () slave))
               (%sv-reaches slave id1)
               (setf (graph-db::replication-filter slave)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (error '%sv-apply-failed)))
               (apply #'%sv-send s tx2))
             #'identity)
          (setf slave g)
          (is-true (%sv-wait #'ended-by))
          (is (typep (ended-by) '%sv-apply-failed))
          (is (equal '(0) (%sv-asked-ids stub)) "it did not connect again")
          (is (= id1 (graph-db::load-highest-transaction-id g))))))))

(test a-slave-stops-at-a-master-of-another-schema
  (let ((handshake (copy-list (%sv-recording '()))))
    (setf (getf handshake :schema-digest) "another")
    (%sv-with-slave (g stub ended-by) (handshake #'identity #'identity)
      (is-true (%sv-wait #'ended-by))
      (is (typep (ended-by) 'graph-db::invalid-handshake-data-error))
      (is-true (%sv-wait (lambda () (%sv-asked stub)) 5)
               "and it closes the connection")
      (is (equal '(:closed) (%sv-asked-ids stub))))))

(test a-slave-that-cannot-go-on-keeps-its-error-and-ends-its-thread
  "GH #10097: the error does not leave the thread, which would end an
image whose debugger is off; the graph keeps it, and a new start drops
it and follows again once its cause is gone."
  (let* ((right (%sv-recording '()))
         (handshake (copy-list right)))
    (setf (getf handshake :schema-digest) "another")
    (with-temp-directory (dir)
      (let* ((stub (%sv-start-stub handshake (list #'identity #'identity)))
             (g (%sv-make-slave dir (%sv-port stub))))
        (unwind-protect
             (progn
               (is-true (%sv-wait (lambda () (not (%sv-following-p g)))))
               (is (typep (graph-db:replication-ended-by g)
                          'graph-db::invalid-handshake-data-error))
               (is (null (graph-db::store-stopped g))
                   "the store goes on serving reads")
               (setf (getf handshake :schema-digest)
                     (getf right :schema-digest))
               (graph-db::start-replication g)
               (is-true (%sv-wait
                         (lambda () (member 0 (%sv-asked-ids stub)))))
               (is-true (%sv-following-p g))
               (is (null (graph-db:replication-ended-by g))))
          (%sv-stop-stub stub)
          (close-graph g :snapshot-p nil)
          (collect-garbage))))))

(test a-plain-store-has-no-replication-thread-to-end
  (with-test-graph (g)
    (is (null (graph-db:replication-ended-by g)))))

(test a-master-whose-port-is-taken-keeps-the-error
  "GH #10097: its listener's thread ends, with the error kept; the image
and the store live."
  (let ((other (graph-db::listen-on-port 0)))
    (unwind-protect
         (with-temp-directory (dir)
           (let ((g (make-graph *ix-graph-name* (namestring dir)
                                :master-p t :replication-key "k"
                                :replication-port
                                (usocket:get-local-port other)
                                :buffer-pool-size 1000)))
             (unwind-protect
                  (progn
                    (is-true (%sv-wait
                              (lambda ()
                                (graph-db:replication-ended-by g))))
                    (is (typep (graph-db:replication-ended-by g)
                               'usocket:address-in-use-error))
                    (is (null (graph-db::store-stopped g))))
               (close-graph g :snapshot-p nil)
               (collect-garbage))))
      (usocket:socket-close other))))

(test a-new-slave-counts-what-arrives-while-it-is-made
  "GH #550: MAKE-GRAPH builds the count indexes by a scan.  A
transaction whose claim the scan meets, and which then counts it too,
counts it twice.  The apply is held after its write until the build is
done, and the build until there is such a write or two seconds pass."
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind ((id . tx)) txs
      (let ((written nil) (built nil)
            (install #'graph-db::install-count-indexes))
        (unwind-protect
             (progn
               (setf graph-db::*after-apply-tx-writes-hook*
                     (lambda ()
                       (setf written t)
                       (%sv-wait (lambda () built)))
                     (fdefinition 'graph-db::install-count-indexes)
                     (lambda (graph)
                       (%sv-wait (lambda () written) 2)
                       (funcall install graph)
                       (setf built t)))
               (%sv-with-slave (g stub ended-by)
                   (handshake (lambda (s) (apply #'%sv-send s tx)))
                 (is-true (%sv-reaches g id))
                 (is-true (and written built) "the hold took effect")
                 (is (null (ended-by)))
                 (is (equal (list 1 '(1 nil) id) (%ra-state g)))))
          (setf (fdefinition 'graph-db::install-count-indexes) install
                graph-db::*after-apply-tx-writes-hook* nil))))))

;;; --- GH #547: the log is read while it is appended to ---------------------

(defmacro %sv-with-socket-pair ((client server) &body body)
  "Run BODY with CLIENT and SERVER the two ends of one connection."
  (let ((listener (gensym "LISTENER")))
    `(let* ((,listener (usocket:socket-listen
                        "127.0.0.1" 0 :element-type '(unsigned-byte 8)))
            (,client (usocket:socket-connect
                      "127.0.0.1" (usocket:get-local-port ,listener)
                      :element-type '(unsigned-byte 8)))
            (,server (usocket:socket-accept
                      ,listener :element-type '(unsigned-byte 8))))
       (unwind-protect (progn ,@body)
         (ignore-errors (usocket:socket-close ,client))
         (ignore-errors (usocket:socket-close ,server))
         (usocket:socket-close ,listener)))))

(defun %sv-octets (packets)
  (apply #'concatenate '(vector (unsigned-byte 8)) packets))

(defun %sv-arrived (client server)
  "Close SERVER.  => every octet it had sent to CLIENT."
  (usocket:socket-close server)
  (let ((stream (usocket:socket-stream client)))
    (coerce (loop for octet = (read-byte stream nil)
                  while octet collect octet)
            '(vector (unsigned-byte 8)))))

(defun %sv-write-file (path octets)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

(test a-log-cut-anywhere-is-sent-as-whole-transactions
  "A log of two transactions cut at every octet of the second: the
first is sent and nothing of the second, until it is all there."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2))
    (declare (ignore handshake))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (declare (ignore id2))
      (let* ((first (%sv-octets tx1))
             (all (%sv-octets (append tx1 tx2)))
             (wrong '()))
        (with-temp-directory (dir)
          (let ((log (merge-pathnames "cut.log" dir)))
            (loop for cut from (length first) to (length all)
                  for due = (if (= cut (length all)) all first)
                  do (%sv-write-file log (subseq all 0 cut))
                     (%sv-with-socket-pair (client server)
                       (let ((ended (handler-case
                                        (progn
                                          (graph-db::stream-replication-log
                                           server log id1)
                                          nil)
                                      (error (c) c))))
                         (unless (and (null ended)
                                      (equalp due (%sv-arrived client
                                                               server)))
                           (push cut wrong)))))))
        (is (null wrong) "~D of ~D cuts" (length wrong)
            (1+ (- (length all) (length first))))))))

(defun %sv-call-with-append (g append fun)
  "Call FUN with APPEND, a function of a descriptor, octets and an
offset, in place of what writes to G's commit log, or to the replication
log of a store without one."
  (let ((write #'graph-db::%posix-pwrite-octets)
        (log (if (graph-db::commit-log g)
                 (graph-db::commit-log-fd (graph-db::commit-log g))
                 (graph-db::replication-log
                  (graph-db::transaction-manager g)))))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%posix-pwrite-octets)
                 (lambda (fd octets offset)
                   (funcall (if (eql fd log) append write)
                            fd octets offset)))
           (funcall fun))
      (setf (fdefinition 'graph-db::%posix-pwrite-octets) write))))

(defun %sv-write-part (fd octets offset end)
  "Write OCTETS to END, or all but -END of them, at OFFSET of FD."
  (let* ((size (length octets))
         (end (if (minusp end) (+ size end) (min end size)))
         (part (graph-db::make-byte-vector end)))
    (cffi:with-pointer-to-vector-data (ptr (replace part octets))
      (graph-db::%posix-pwrite fd ptr end offset))))

(defun %sv-read-packet (socket)
  "READ-PACKET, or an error when nothing comes in ten seconds."
  (unless (graph-db::wait-for-socket socket 10)
    (error "Nothing arrived"))
  (graph-db::read-packet socket))

(defun %sv-kinds-until (id socket kinds)
  "Write to KINDS the type code of each packet from SOCKET, to the
header of the transaction ID."
  (loop for packet = (%sv-read-packet socket)
        for header = (%sv-header packet)
        do (write-char (code-char (aref packet 9)) kinds)
        until (and header (= id (graph-db::transaction-id header)))))

(defun %sv-session-during-append (g cut)
  "Connect to the master G, which holds one transaction, while it has
appended CUT octets of a second, of two claims; then commit a third.
=> the kinds of the packets that arrive, as a string, to the third's
header, and the error that stopped them, if one did."
  (let ((reached (bordeaux-threads:make-semaphore))
        (go-on (bordeaux-threads:make-semaphore))
        (finished nil)
        (system-directory graph-db::*system-directory*)
        (type-registry graph-db::*type-registry*)
        (first-id (graph-db::load-highest-transaction-id g)))
    (%sv-call-with-append
     g
     (lambda (fd octets offset)
       (unless finished
         (%sv-write-part fd octets offset cut)
         (bordeaux-threads:signal-semaphore reached)
         (bordeaux-threads:wait-on-semaphore go-on))
       (%sv-write-part fd octets offset (length octets)))
     (lambda ()
       (%sv-with-socket-pair (client server)
         (let ((commit (bordeaux-threads:make-thread
                        (lambda ()
                          (let ((graph-db::*system-directory*
                                  system-directory)
                                (graph-db::*type-registry* type-registry)
                                (*graph* g))
                            (%sv-commit "during" 2)))))
               (session nil))
           (flet ((finish-append ()
                    (setf finished t)
                    (bordeaux-threads:signal-semaphore go-on)
                    (when (bordeaux-threads:thread-alive-p commit)
                      (bordeaux-threads:join-thread commit))))
             (unwind-protect
                  (with-output-to-string (kinds)
                    (bordeaux-threads:wait-on-semaphore reached)
                    (graph-db::write-plist-packet
                     (list :replication-key "k" :highest-transaction-id 0)
                     client)
                    (setf session
                          (bordeaux-threads:make-thread
                           (graph-db::make-slave-session-handler g server)))
                    (handler-case
                        (progn
                          (%sv-read-packet client) ; the handshake
                          (%sv-kinds-until first-id client kinds)
                          (sleep 1/2)   ; the session reaches the tail
                          (finish-append)
                          (%sv-commit "after")
                          (%sv-kinds-until
                           (graph-db::load-highest-transaction-id g)
                           client kinds))
                      (error (c) (format kinds " ~A" (type-of c)))))
               (finish-append)
               (graph-db::broadcast-to-slaves :shutdown g)
               (when (and session
                          (bordeaux-threads:thread-alive-p session))
                 (bordeaux-threads:join-thread session))))))))))

(test a-slave-that-connects-during-an-append-is-sent-it-once-and-whole
  "The append to the commit log paused before the record's first octet,
inside its head and after it, with the body still to come (GH #547 for
the replication log, #10078)."
  ;; Two writes of one length: a claim differs from the next in one digit.
  (let* ((tx (rest (second (nth-value 1 (%sv-recording '(1 2))))))
         (header (length (first tx)))
         (write (length (second tx))))
    (dolist (cut (list 0 5 header (+ header 20) (+ header write)))
      (%sv-with-master (g)
        (%sv-commit "before")
        (is (string= "tctcct" (%sv-session-during-append g cut))
            "~D octets in" cut)))))

(test a-log-is-sent-from-the-id-asked-for
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2 1))
    (declare (ignore handshake))
    (with-temp-directory (dir)
      (let ((log (merge-pathnames "whole.log" dir)))
        (%sv-write-file log (%sv-octets (mapcan #'copy-list
                                                (mapcar #'rest txs))))
        (loop for (tx . later) on txs
              for due = (%sv-octets (append (rest tx)
                                            (mapcan #'copy-list
                                                    (mapcar #'rest later))))
              do (%sv-with-socket-pair (client server)
                   (is-true (graph-db::stream-replication-log
                             server log (first tx)))
                   (is (equalp due (%sv-arrived client server)))))))))

(defun %sv-cut-log-then-another (g txs cut)
  "Give G two replication logs: one of the first of TXS and the first CUT
octets of the second, and one of the third.  => the first one's octets."
  (destructuring-bind ((id1 . tx1) (id2 . tx2) (id3 . tx3)) txs
    (declare (ignore id2))
    (flet ((log-file (id)
             (make-pathname
              :name (format nil "replication-~16,'0X" id) :type "log"
              :defaults (graph-db::persistent-transaction-directory g))))
      (mapc #'delete-file (graph-db::all-replication-logs g))
      (%sv-write-file (log-file id1)
                      (%sv-octets (list (%sv-octets tx1)
                                        (subseq (%sv-octets tx2) 0 cut))))
      (%sv-write-file (log-file id3) (%sv-octets tx3)))
    (%sv-octets tx1)))

(test a-log-a-killed-master-left-cut-is-not-passed-over
  "GH #551: part of a transaction at the end of any log but the last is
not being appended: its master was killed.  To go on to the next log would drop
that transaction without a word.  Cut inside the header, after it, and
inside the write."
  (let ((txs (nth-value 1 (%sv-recording '(1 1 1)))))
    (dolist (cut '(5 34 60))
      (with-temp-directory (dir)
        (let ((g (make-graph *ix-graph-name* (namestring dir)
                             :buffer-pool-size 1000)))
          (unwind-protect
               (let ((whole (%sv-cut-log-then-another g txs cut)))
                 (%sv-with-socket-pair (client server)
                   (signals error
                     (graph-db::stream-logged-transactions
                      g (make-instance 'graph-db::slave-session
                                       :socket server
                                       :highest-transaction-id 0)))
                   (is (equalp whole (%sv-arrived client server))
                       "~D octets in: the first transaction alone" cut)))
            (close-graph g :snapshot-p nil)
            (collect-garbage)))))))

;;; --- GH #10011: what a wait on a socket sees ------------------------------

(defun %sv-octets-of (count)
  (make-array count :element-type '(unsigned-byte 8) :initial-element 7))

(defun %sv-read-octets (socket count)
  "=> how many of COUNT octets SOCKET gave before its end."
  (read-sequence (%sv-octets-of count) (usocket:socket-stream socket)))

(test a-wait-sees-what-the-stream-holds
  "The first read takes all 8 octets off the socket."
  (%sv-with-socket-pair (client server)
    (%sv-send server (%sv-octets-of 8))
    (is (= 4 (%sv-read-octets client 4)))
    (is-true (graph-db::wait-for-socket client 1))
    (is (= 4 (%sv-read-octets client 4)))))

(test a-wait-sees-the-end
  (%sv-with-socket-pair (client server)
    (usocket:socket-close server)
    (is-true (graph-db::wait-for-socket client 5))
    (signals graph-db::eof-socket-error (graph-db::read-packet client))))

(test a-wait-ends-in-time
  (%sv-with-socket-pair (client server)
    (is-true server)
    (let ((start (get-internal-real-time)))
      (is (null (graph-db::wait-for-socket client 3/10)))
      ;; A coarse clock may round it down a little.
      (is (< 28/100
             (/ (- (get-internal-real-time) start)
                internal-time-units-per-second)
             2)))))

(test a-wait-sees-a-connection-to-accept
  (let ((listener (usocket:socket-listen "127.0.0.1" 0
                                         :element-type '(unsigned-byte 8)))
        (client nil) (server nil))
    (unwind-protect
         (progn
           (is (null (graph-db::wait-for-socket listener 1/10)))
           (setf client (usocket:socket-connect
                         "127.0.0.1" (usocket:get-local-port listener)
                         :element-type '(unsigned-byte 8)))
           (is-true (graph-db::wait-for-socket listener 5))
           (setf server (usocket:socket-accept
                         listener :element-type '(unsigned-byte 8)))
           (%sv-send client (%sv-octets-of 3))
           (is (= 3 (%sv-read-octets server 3))))
      (dolist (socket (list client server listener))
        (when socket (usocket:socket-close socket))))))

(test two-transactions-in-one-write-both-arrive
  "GH #10011: the second is in the stream's buffer, not at the socket."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (declare (ignore id1))
      (%sv-with-slave (g stub ended-by)
          (handshake (lambda (s)
                       (%sv-send s (%sv-octets (append tx1 tx2)))))
        (is-true (%sv-reaches g id2))
        (is (null (ended-by)))
        (is (equal '(0) (%sv-asked-ids stub)))
        (is (equal (list 3 '(3 nil) id2) (%ra-state g)))))))

(defun %sv-reset-on-close (socket)
  "Have SOCKET's connection reset when it is closed, as when its process
is killed: SO_LINGER, for 0 seconds.  => true"
  (let ((type #+win32 :uint16 #-win32 :int)
        (fd (graph-db::%socket-fd socket)))
    (cffi:with-foreign-object (linger type 2)
      (setf (cffi:mem-aref linger type 0) 1
            (cffi:mem-aref linger type 1) 0)
      (zerop (cffi:foreign-funcall
              "setsockopt" graph-db::socket-fd fd
              :int graph-db::+sol-socket+ :int #+linux 13 #-linux #x80
              :pointer linger :uint32 (* 2 (cffi:foreign-type-size type))
              :int)))))

(test a-slave-reconnects-after-a-reset
  "GH #10011: a master killed half way through sending a transaction."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (let ((slave nil) (reset-p nil))
        (%sv-with-slave (g stub ended-by)
            (handshake
             (lambda (s)
               (%sv-wait (lambda () slave))
               (apply #'%sv-send s tx1)
               ;; A reset drops what is not read yet.
               (%sv-reaches slave id1)
               (apply #'%sv-send s (butlast tx2))
               (setf reset-p (%sv-reset-on-close s)))
             (lambda (s) (apply #'%sv-send s tx2)))
          (setf slave g)
          (is-true (%sv-reaches g id2))
          (is-true reset-p)
          (is (null (ended-by)))
          (is (equal (list 0 id1) (%sv-asked-ids stub)))
          (is (equal (list 3 '(3 nil) id2) (%ra-state g))))))))

(test a-large-transaction-arrives-in-pieces
  "GH #10011: with pauses longer than one wait."
  (let ((key (make-string (expt 2 20) :initial-element #\a)))
    (multiple-value-bind (handshake txs)
        (%sv-with-master (g)
          (with-transaction () (make-ix-claim :ns "ops" :key key :rel "at"))
          (values (graph-db::handshake-plist g) (%sv-logged g)))
      (destructuring-bind ((id . tx)) txs
        (let* ((all (%sv-octets tx))
               (size (ceiling (length all) 7)))
          (%sv-with-slave (g stub ended-by)
              (handshake
               (lambda (s)
                 (loop for start from 0 below (length all) by size
                       for n from 1
                       do (%sv-send s (subseq all start
                                              (min (length all)
                                                   (+ start size))))
                          (when (<= n 2) (sleep 12/10)))))
            ;; CCL took most of 15 seconds.
            (is-true (%sv-wait (lambda () (= id (%sv-highest g))) 60))
            (is (null (ended-by)))
            (is (equal '(0) (%sv-asked-ids stub)))
            (is (equal (list key)
                       (map-vertices #'ix-key g :collect-p t
                                     :vertex-type 'ix-claim)))))))))

;;; --- GH #10011: the port a master or a hub listens on --------------------

(defun %sv-reaches-listener-p (listener)
  "True when a connection to LISTENER is accepted."
  (let ((client (usocket:socket-connect
                 "127.0.0.1" (usocket:get-local-port listener)
                 :element-type '(unsigned-byte 8))))
    (unwind-protect
         (when (graph-db::wait-for-socket listener 5)
           (usocket:socket-close
            (usocket:socket-accept listener
                                   :element-type '(unsigned-byte 8)))
           t)
      (usocket:socket-close client))))

(test a-taken-port-is-refused
  "By a second master, and by a hub, and the first goes on."
  (let* ((listener (graph-db::listen-on-port 0))
         (port (usocket:get-local-port listener)))
    (unwind-protect
         (progn
           (signals usocket:address-in-use-error
             (usocket:socket-close (graph-db::listen-on-port port)))
           (loop for (class . function)
                   in '((graph-db::master-graph
                         . graph-db::server-accept-loop)
                        (graph-db::peer-graph
                         . graph-db::peer-server-accept-loop))
                 ;; Stopped: a loop that does get the port ends.
                 for graph = (make-instance class :replication-port port
                                                  :stop-replication-p t)
                 do (signals usocket:address-in-use-error
                      (funcall function graph)))
           (is-true (%sv-reaches-listener-p listener)))
      (usocket:socket-close listener))))

(test a-port-taken-on-one-address-is-refused
  "And a program that comes later gets no address of ours: on Windows both
would listen, and one of them get the connections."
  #+darwin (skip "BSD lets two listeners share a port like this")
  #-darwin
  (flet ((program (port)
           (usocket:socket-listen "127.0.0.1" port
                                  :element-type '(unsigned-byte 8))))
    (let ((other (program 0)))
      (unwind-protect
           (signals usocket:address-in-use-error
             (usocket:socket-close
              (graph-db::listen-on-port (usocket:get-local-port other))))
        (usocket:socket-close other)))
    (let ((ours (graph-db::listen-on-port 0)))
      (unwind-protect
           (progn
             (signals error
               (usocket:socket-close
                (program (usocket:get-local-port ours))))
             (is-true (%sv-reaches-listener-p ours)))
        (usocket:socket-close ours)))))

(test a-listener-hands-over-each-connection
  "To a thread of its own, until replication stops; the port is free then."
  (let* ((port (let ((listener (graph-db::listen-on-port 0)))
                 (prog1 (usocket:get-local-port listener)
                   (usocket:socket-close listener))))
         (graph (make-instance 'graph-db::master-graph
                               :replication-port port))
         (got '())
         (loop (bordeaux-threads:make-thread
                (lambda ()
                  (graph-db::accept-connections
                   graph
                   (lambda (g socket)
                     (lambda ()
                       (write-byte 42 (usocket:socket-stream socket))
                       (finish-output (usocket:socket-stream socket))
                       (usocket:socket-close socket)
                       (push (list g (bordeaux-threads:thread-name
                                      (bordeaux-threads:current-thread)))
                             got)))
                   "a session")))))
    (unwind-protect
         (loop repeat 2
               for client = (graph-db::connect-slave-to-master
                             "127.0.0.1" port)
               do (is (= 42 (read-byte (usocket:socket-stream client))))
                  (usocket:socket-close client))
      (setf (graph-db::stop-replication-p graph) t)
      (bordeaux-threads:join-thread loop))
    (is-true (%sv-wait (lambda () (= 2 (length got)))))
    (is (equal (list (list graph "a session") (list graph "a session"))
               got))
    (usocket:socket-close (graph-db::listen-on-port port))))

(test a-port-just-closed-is-taken-again
  "While a connection to the listener before is still open."
  (let* ((first (graph-db::listen-on-port 0))
         (port (usocket:get-local-port first))
         (client (usocket:socket-connect "127.0.0.1" port
                                         :element-type '(unsigned-byte 8)))
         (server (usocket:socket-accept first
                                        :element-type '(unsigned-byte 8)))
         (second nil))
    (unwind-protect
         (progn
           (usocket:socket-close first)
           (setf second (graph-db::listen-on-port port))
           (is-true (%sv-reaches-listener-p second)))
      (dolist (socket (list client server second))
        (when socket (usocket:socket-close socket))))))

;;; --- GH #10011: errors that are part of the work -------------------------

(test a-write-to-a-slave-that-left-is-known-as-one
  "So the master ends that session quietly."
  (flet ((left-p (condition)
           (typep condition 'graph-db::broken-pipe-error)))
    #+ccl (skip "CCL's condition has another form (GH #10073)")
    #-ccl
    (%sv-with-socket-pair (client server)
      (usocket:socket-close client)
      (let ((condition (handler-case
                           (loop repeat 50
                                 do (%sv-send server (%sv-octets-of 100))
                                    (sleep 1/50))
                         (error (c) c))))
        (is (left-p condition) "~S" condition)))
    (is (not (left-p (make-condition 'end-of-file
                                     :stream *standard-input*))))
    (is (not (left-p (make-condition 'simple-error :format-control "x"
                                                   :format-arguments '()))))))

#+win32
(test an-unreachable-master-is-tried-again
  "Windows' numbers for no route to the host and for a host that is down,
which usocket has no conditions for there.  No permission is final."
  (flet ((retried-p (code)
           (typep (make-condition 'sb-bsd-sockets:socket-error
                                  :errno code :syscall "connect")
                  'graph-db::retryable-network-error)))
    (is-true (retried-p 10065))
    (is-true (retried-p 10064))
    (is-false (retried-p 10013))))

;;; --- The master's side of the handshake -----------------------------------

(test a-master-survives-a-handshake-that-fails
  "GH #549: a slave that closes the connection instead of answering, and
one with the wrong key.  The session ends without an error, which would
end a master run with --non-interactive, and closes its connection."
  (%sv-with-master (g)
    (%sv-with-socket-pair (client server)
      (usocket:socket-close client)
      (finishes
        (funcall (graph-db::make-slave-session-handler g server)))
      (is (null (graph-db::slaves g))))
    (%sv-with-socket-pair (client server)
      (graph-db::write-plist-packet
       (list :replication-key "wrong" :highest-transaction-id 0) client)
      (finishes
        (funcall (graph-db::make-slave-session-handler g server)))
      (is (null (graph-db::slaves g)))
      (%sv-read-packet client)          ; the handshake
      (signals graph-db::eof-socket-error
        (%sv-read-packet client)))))

;;; --- GH #552: a master that vanishes without closing ----------------------

(defun %sv-getsockopt (fd level name)
  "getsockopt(2) of an int option on FD."
  (cffi:with-foreign-objects ((v :int) (len :uint32))
    ;; Windows writes one octet of a flag.
    (setf (cffi:mem-ref v :int) 0
          (cffi:mem-ref len :uint32) (cffi:foreign-type-size :int))
    (assert (zerop (cffi:foreign-funcall "getsockopt" graph-db::socket-fd fd
                                         :int level :int name :pointer v
                                         :pointer len :int)))
    (cffi:mem-ref v :int)))

(test a-replication-connection-probes-a-silent-far-end
  "TCP keep-alive is on, with the times asked for, so a far end that
vanishes without closing is noticed (GH #552)."
  #-(or linux darwin win32) (skip "no keep-alive times on this system")
  #+(or linux darwin win32)
  (%sv-with-socket-pair (client server)
    (is-true server)
    (graph-db::%enable-keepalive client '(:idle 7 :interval 3 :count 4))
    (let ((fd (graph-db::%socket-fd client)))
      (is (plusp (%sv-getsockopt fd graph-db::+sol-socket+
                                 graph-db::+so-keepalive+)))
      (is (= 7 (%sv-getsockopt fd graph-db::+ipproto-tcp+
                               graph-db::+tcp-keepidle+)))
      (is (= 3 (%sv-getsockopt fd graph-db::+ipproto-tcp+
                               graph-db::+tcp-keepintvl+)))
      (is (= 4 (%sv-getsockopt fd graph-db::+ipproto-tcp+
                               graph-db::+tcp-keepcnt+))))))

(test keep-alive-can-be-left-to-the-system
  (%sv-with-socket-pair (client server)
    (is-true server)
    (is (eq client (graph-db::%enable-keepalive client nil)))
    #+(or linux darwin win32)
    (is (= 0 (%sv-getsockopt (graph-db::%socket-fd client)
                             graph-db::+sol-socket+
                             graph-db::+so-keepalive+)))))

(test a-slave-turns-keep-alive-on-when-it-connects
  "The slave's own connection to its master gets keep-alive (GH #552)."
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind ((id1 . tx1)) txs
      (let* ((sockets '())
             (original (fdefinition 'graph-db::%enable-keepalive)))
        (setf (fdefinition 'graph-db::%enable-keepalive)
              (lambda (socket &rest args)
                (push socket sockets)
                (apply original socket args)))
        (unwind-protect
             (%sv-with-slave (g stub ended-by)
                 (handshake (lambda (s) (apply #'%sv-send s tx1)))
               (is-true (%sv-reaches g id1))
               (is (= 1 (length sockets))))
          (setf (fdefinition 'graph-db::%enable-keepalive) original))))))

(test a-device-connection-to-its-hub-probes-a-silent-far-end
  "CONNECT-SLAVE-TO-MASTER, a device's connection to its hub for a sync,
turns keep-alive on with *REPLICATION-KEEPALIVE*'s times (GH #552)."
  #-(or linux darwin win32) (skip "no keep-alive times on this system")
  #+(or linux darwin win32)
  (let ((listener (usocket:socket-listen "127.0.0.1" 0
                                         :element-type '(unsigned-byte 8))))
    (unwind-protect
         (let ((socket (graph-db::connect-slave-to-master
                        "127.0.0.1" (usocket:get-local-port listener)
                        :attempts 2)))
           (unwind-protect
                (let ((fd (graph-db::%socket-fd socket))
                      (spec graph-db::*replication-keepalive*))
                  (is (plusp (%sv-getsockopt fd graph-db::+sol-socket+
                                             graph-db::+so-keepalive+)))
                  (is (= (getf spec :idle)
                         (%sv-getsockopt fd graph-db::+ipproto-tcp+
                                         graph-db::+tcp-keepidle+))))
             (usocket:socket-close socket)))
      (usocket:socket-close listener))))

(defun %sv-highest (g)
  (graph-db::load-highest-transaction-id g))

(defun %sv-nft (&rest args)
  (uiop:run-program (cons "nft" args) :error-output :output))

(test a-slave-notices-a-master-that-vanished
  "Every packet between the slave and its master is dropped while the
connection is idle, as when the master's host loses power: no FIN, no
reset.  The slave notices by keep-alive, connects again once packets
flow, and gets a transaction only the new connection carries.  Without
keep-alive it would wait on the old one for good (GH #552).  Needs a
network namespace in which nft may drop packets:
tests/slave-keepalive.sh."
  (if (not (equal (uiop:getenv "VG_NETNS") "1"))
      (skip "needs a network namespace: tests/slave-keepalive.sh")
      (multiple-value-bind (handshake txs) (%sv-recording '(1 1))
        (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
          (let ((old graph-db::*replication-keepalive*))
            (setf graph-db::*replication-keepalive*
                  '(:idle 1 :interval 1 :count 2))
            (unwind-protect
                 (with-temp-directory (dir)
                   (%sv-with-reconnect-delay (1)
                     (progn
                       (let* ((stub (%sv-start-stub
                                     handshake
                                     (list (lambda (s)
                                             (apply #'%sv-send s tx1))
                                           (lambda (s)
                                             (apply #'%sv-send s tx2)))
                                     :keep-open t))
                              (port (format nil "~D" (%sv-port stub)))
                              (g (%sv-make-slave dir (%sv-port stub)))
                              (*graph* g))
                         (unwind-protect
                              (progn
                                (is-true (%sv-reaches g id1))
                                (%sv-nft "add" "table" "inet" "vg552")
                                (%sv-nft "add" "chain" "inet" "vg552" "out"
                                         (concatenate
                                          'string "{ type filter hook "
                                          "output priority 0 ; }"))
                                (%sv-nft "add" "rule" "inet" "vg552" "out"
                                         "tcp" "dport" port "drop")
                                (%sv-nft "add" "rule" "inet" "vg552" "out"
                                         "tcp" "sport" port "drop")
                                (sleep 6)
                                (%sv-nft "delete" "table" "inet" "vg552")
                                (is-true (%sv-wait
                                          (lambda () (= id2 (%sv-highest g)))
                                          30)
                                         "the slave connected again")
                                (is (= 2 (length (%sv-asked stub))))
                                (is (null (graph-db:replication-ended-by
                                           g))))
                           (ignore-errors
                            (%sv-nft "delete" "table" "inet" "vg552"))
                           (%sv-stop-stub stub)
                           (close-graph g :snapshot-p nil)
                           (collect-garbage))))))
              (setf graph-db::*replication-keepalive* old)))))))
