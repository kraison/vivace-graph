(in-package :graph-db)

(defvar *replication-protocol-version* 2)

;;; Catching EPIPE: ugh. But I don't think there's a better way on
;;; SBCL
(defun broken-pipe-error-p (condition)
  "True when CONDITION comes from a write to a far end that has closed."
  #-win32 (and (typep condition 'simple-condition)
               (equalp (last (simple-condition-format-arguments condition))
                       '("Broken pipe")))
  ;; Its text is in the user's language there (GH #10011).
  #+win32 (and (typep condition 'stream-error)
               (not (typep condition 'end-of-file))))

(deftype broken-pipe-error ()
  '(satisfies broken-pipe-error-p))

(defun check-packet-type (packet type-code)
  (let ((type-code-offset 9))
    (assert (<= type-code-offset (length packet)))
    (assert (= (aref packet type-code-offset)
               type-code))))

(define-condition replication-network-error (error) ())
(define-condition short-socket-read-error (replication-network-error) ()
  (:report "The connection ended part way through a read"))
(define-condition eof-socket-error (replication-network-error) ()
  (:report "The connection was closed"))

(alexandria:define-constant +replication-buffer-size+ 4096)

(defun simple-socket-read (socket buffer length)
  "Read LENGTH octets from SOCKET into BUFFER[0,LENGTH).  READ-SEQUENCE is
  permitted to return short of LENGTH without having reached end-of-file, and
  some implementations do -- notably ECL on Bionic (Android) returns whatever a
  single recv() delivered rather than blocking to fill -- so LOOP until the
  buffer is filled or a genuine EOF is hit.  If the very first read returns zero
  octets, signals EOF-SOCKET-ERROR.  EOF after a partial fill signals
  SHORT-SOCKET-READ-ERROR.  Returns LENGTH."
  (let ((stream (usocket:socket-stream socket))
        (pos 0))
    (loop
       (let ((n (read-sequence buffer stream :start pos :end length)))
         (cond ((>= n length)
                (return length))
               ((= n pos)               ; no progress -> end of file
                (error (if (zerop pos)
                           'eof-socket-error
                           'short-socket-read-error)))
               (t
                (setf pos n)))))))

(defun read-packet (socket)
  ;; TODO: Accept a buffer argument to avoid consing?
  (let* ((buffer (make-byte-vector +replication-buffer-size+)))
    (simple-socket-read socket buffer 8)
    ;; TODO: Sanity check packet size?
    (let* ((packet-size (deserialize-uint64 buffer 0))
           (packet (make-byte-vector packet-size))
           (packet-offset 0))
      (flet ((add-to-packet (buffer packet length)
               (replace packet buffer :start1 packet-offset
                        :end2 length)
               (incf packet-offset length)))
        (add-to-packet buffer packet 8)
        (multiple-value-bind (whole-buffers remainder)
            (truncate (- packet-size 8) +replication-buffer-size+)
          (dotimes (i whole-buffers)
            (simple-socket-read socket buffer +replication-buffer-size+)
            (add-to-packet buffer packet +replication-buffer-size+))
          (when (plusp remainder)
            (simple-socket-read socket buffer remainder)
            (add-to-packet buffer packet remainder))))
      packet)))

(defun write-packet (packet socket &key (start 0) end)
  (write-sequence packet (usocket:socket-stream socket)
                  :start start
                  :end end)
  (force-output (usocket:socket-stream socket)))


;;; Plist packets (for auth and whatever else)

(define-condition plist-too-fancy-error (error)
  ((plist
    :initarg :plist
    :reader plist-to-fancy-plist)))

(deftype unfancy-plist-element ()
  '(or number string keyword boolean))

(defun unfancy-plist-element-p (object)
  (typep object 'unfancy-plist-element))

(defun check-packet-plist (plist)
  (unless (every #'unfancy-plist-element-p plist)
    (error 'plist-too-fancy-error)))

(defun serialize-packet-plist (plist)
  (check-packet-plist plist)
  (with-standard-io-syntax
    (babel:string-to-octets (write-to-string plist)
                            :encoding :utf-8)))

(defun deserialize-packet-plist (octets &key (offset 0))
  (with-standard-io-syntax
    (let ((*read-eval* nil))
      (values (read-from-string (babel:octets-to-string octets
                                                        :encoding :utf-8
                                                        :start offset))))))

;;; 8 bytes of size, 1 byte flag, 1 byte type, payload.

(alexandria:define-constant +plist-packet-header-size+ (+ 8 1 1))
(alexandria:define-constant +plist-packet-type-code+
    (char-code #\p))

(defun serialize-plist-packet (plist)
  (let* ((payload (serialize-packet-plist plist))
         (size (+ (length payload) +plist-packet-header-size+))
         (packet (make-byte-vector size))
         (offset 0))
    (serialize-uint64 packet size offset)
    (incf offset 8)
    ;; Flags (unused)
    (setf (aref packet offset) 0)
    (incf offset)
    ;; Type
    (setf (aref packet offset) +plist-packet-type-code+)
    (incf offset)
    ;; Payload
    (replace packet payload :start1 offset)
    packet))

(defun deserialize-plist-packet (packet)
  (check-packet-type packet +plist-packet-type-code+)
  (deserialize-packet-plist packet :offset 10))

(defun read-plist-packet (socket)
  (deserialize-plist-packet (read-packet socket)))

(defun write-plist-packet (plist socket)
  (write-packet (serialize-plist-packet plist) socket))

;;;
;;; Slave/master communication
;;;
;;; The master accepts new connections on the replication port.
;;;
;;; An incoming slave connection gets an initial packet from the
;;; master that provides the master's protocol version, graph name,
;;; and schema digest.
;;;
;;; If the slave can't match all three, the slave disconnects
;;; immediately.
;;;
;;; Otherwise, the slave sends a reply packet with the replication key
;;; and highest transaction id it has. This is the last communication
;;; from the slave to the master.
;;;
;;; If the master accepts the replication key, it sends every
;;; transaction above the slave's highest id: what an older engine left
;;; in replication logs, then the commit log's records, each once it is
;;; flushed (GH #10078).
;;;
;;; Then the master waits for the log's next flush and sends what that
;;; brought.
;;;
;;; The master and slave may disconnect from each other without
;;; communication at any time. Each communication loop only continues
;;; as long as STOP-REPLICATION-P is false. A slave that loses its
;;; master connects again (SLAVE-LOOP).
;;;
;;; The master accept loop, each slave session's streaming loop and the
;;; slave's receiving loop each run in a thread of their own; the last
;;; is a thread of the slave image (<name>-repl-slave-thread), not a
;;; separate process.

(defgeneric handshake-plist (graph)
  (:documentation "Return the plist of handshake info for GRAPH.  A
master's says where its feed starts, in a key that a slave of an older
engine ignores (GH #10080).")
  (:method (graph)
    (list :name (symbol-name (graph-name graph))
          :schema-digest (schema-digest
                          (schema graph))
          :protocol-version
          *replication-protocol-version*))
  (:method ((graph master-graph))
    (append (call-next-method)
            (list :log-starts-above (feed-starts-above graph)))))

(define-condition invalid-auth-data-error (error) ()
  (:report "The slave's replication key is not the master's"))

(define-condition invalid-handshake-data-error (error)
  ((field
    :initarg :field
    :reader invalid-handshake-data-error-field)
   (expected
    :initarg :expected
    :reader invalid-handshake-data-error-expected)
   (actual
    :initarg :actual
    :reader invalid-handshake-data-error-actual))
  (:report
   (lambda (condition stream)
     (format stream "Invalid handshake value ~S for ~S, expected ~S"
             (invalid-handshake-data-error-actual condition)
             (invalid-handshake-data-error-field condition)
             (invalid-handshake-data-error-expected condition)))))

(define-condition slave-behind-error (error)
  ;; The slave's: its master's log no longer holds what it lacks (GH
  ;; #10080; the spec's section 17).
  ((have :initarg :have :reader slave-behind-error-have)
   (starts-above :initarg :starts-above
                 :reader slave-behind-error-starts-above))
  (:report
   (lambda (c s)
     (format s "This slave has transaction ~D and its master's log starts ~
above ~D: the transactions between are gone, so it is to be made again ~
from a copy of its master (GH #10099 for how)."
             (slave-behind-error-have c)
             (slave-behind-error-starts-above c)))))

(defclass slave-session ()
  ((socket
    :initarg :socket
    :reader socket)
   (mailbox
    :initarg :mailbox
    :reader mailbox)
   (highest-transaction-id
    :initarg :highest-transaction-id
    :accessor highest-transaction-id
    :documentation "The slave's highest id, then the last id it was
    sent.")
   (place
    :accessor session-place
    :initform nil
    :documentation "Where MAP-COMMIT-LOG goes on for this session."))
  (:default-initargs
   :socket nil
    :mailbox (make-mailbox)
    :highest-transaction-id 0))

(defgeneric add-slave-session (session graph)
  (:method (session graph)
    (with-recursive-lock-held ((slaves-lock graph))
      (pushnew session (slaves graph)))))

(defgeneric remove-slave-session (session graph)
  (:method (session graph)
    (with-recursive-lock-held ((slaves-lock graph))
      (setf (slaves graph) (remove session (slaves graph))))))

(defgeneric broadcast-to-slaves (object graph)
  (:method (object graph)
    (dolist (session (slaves graph))
      (send-message (mailbox session) object))))

(defgeneric end-all-sessions (tx graph)
  (:method (tx graph)
    (broadcast-to-slaves :shutdown graph)))

(defgeneric check-client-auth-plist (plist graph)
  (:documentation "Check the validity of the client
  authentication/metadata plist PLIST against GRAPH.")
  (:method (plist graph)
    (unless (equal (getf plist :replication-key)
                   (replication-key graph))
      (error 'invalid-auth-data-error))))

(defgeneric initiate-slave-session (graph socket)
  (:method (graph socket)
    (write-plist-packet (handshake-plist graph) socket)
    (let ((auth-plist (read-plist-packet socket)))
      (check-client-auth-plist auth-plist graph)
      (make-instance 'slave-session
                     :socket socket
                     :highest-transaction-id
                     (getf auth-plist :highest-transaction-id)))))

;;; A master sends from its commit log, up to the flushed id: nothing
;;; leaves the process before it is on the disk (GH #10078; the spec's
;;; section 7; docs/tla/Commit.tla, "NotSent").

;; A test holds it up; ECL would compile a same-file call directly.
(declaim (notinline send-log-record))
(defun send-log-record (socket id body)
  "Write the packets of BODY, a record's, to SOCKET with ID in the
header: the log's own header has 0."
  (let ((header (subseq body 0 +tx-header-size+)))
    (serialize-uint64 header id +tx-header-id-offset+)
    (write-sequence header (usocket:socket-stream socket))
    (write-packet body socket :start +tx-header-size+
                              :end (record-packets-end body))))

;; A test holds it up; ECL would compile a same-file call directly.
(declaim (notinline stream-log-records))
(defun stream-log-records (graph session)
  "Send SESSION's slave each transaction of GRAPH's commit log above the
last id it was sent, up to the flushed one, or until GRAPH's replication
is stopped.  => how many, and the id it was to reach, or NIL."
  (let* ((log (commit-log graph))
         (upto (and log (commit-log-flushed-id log)))
         (count 0))
    (when (and upto (< (highest-transaction-id session) upto))
      (let ((before (car (session-place session))))
        (setf (session-place session)
              (map-commit-log
               (lambda (id kind body)
                 ;; A backlog can be long: the stop is seen between two
                 ;; records, and the segment is let go of.
                 (when (stop-replication-p graph)
                   (return-from stream-log-records (values count nil)))
                 (when (or (= kind +log-transaction+)
                           (= kind +log-peer-op+))
                   (send-log-record (socket session) id body)
                   (incf count))
                 (setf (highest-transaction-id session) id))
               log
               :above (highest-transaction-id session)
               :upto upto
               :from (session-place session)))
        ;; It read on into another segment: the one it left may go
        ;; (GH #10080).
        (unless (eql before (car (session-place session)))
          (commit-log-retire-soon log))))
    (values count upto)))

(defun await-feed (graph session)
  "Wait until GRAPH's log is flushed past what SESSION was sent, for a
second at most.  A log that has stopped is looked at now and then."
  (let ((log (commit-log graph)))
    (if (and log (not (commit-log-stopped-p log)))
        (commit-log-wait-flushed log (highest-transaction-id session) 1)
        (sleep 1/4))))

(defun feed-slave-session (graph session)
  "Send SESSION's slave what an older engine logged, then GRAPH's commit
log as it grows, until the session or the store's replication ends."
  (stream-logged-transactions graph session)
  (setf (highest-transaction-id session)
        (max (highest-transaction-id session)
             (older-feed-end graph)))
  (loop
    (when (stop-replication-p graph)
      (return))
    (multiple-value-bind (sent upto)
        (handler-case (stream-log-records graph session)
          (broken-pipe-error ()
            (return))
          ;; Its floor keeps that from happening; it connects again
          ;; and is looked at as any slave (the spec's section 17).
          (commit-log-segment-gone-error (c)
            (log:warn "A slave's session with ~A ends: ~A"
                      (graph-name graph) c)
            (return)))
      ;; A flushed record that cannot be read: looking again would find
      ;; the same.
      (when (and upto (< (highest-transaction-id session) upto))
        (log:error "The commit log of ~A cannot be read past transaction ~
~D, and holds ~D: this slave is sent no more"
                   (graph-name graph)
                   (highest-transaction-id session) upto)
        (return))
      ;; Only when idle: the wait would hold a record up (SBCL's
      ;; mailbox takes no wait of 0).
      (when (and (zerop sent)
                 (eq :shutdown
                     (receive-message (mailbox session) :timeout 1/1000)))
        (log:info "Shutting down slave ~A" session)
        (return)))
    (await-feed graph session)))

(defun make-slave-session-handler (graph socket)
  "Returns a function that can be called to handle a new slave session
on SOCKET.  It logs an error rather than signal it, the handshake's
included: whatever connects to the port decides those (GH #549)."
  (lambda ()
    (log:info "Starting slave session")
    (let ((session nil))
      (handler-case
          (unwind-protect
               (progn
                 (setf session (initiate-slave-session graph socket))
                 (log:info "Slave session ~A initiated" session)
                 (add-slave-session session graph)
                 ;; A reader of the log by the last id it was sent: no
                 ;; segment above that goes meanwhile (GH #10080).
                 (call-as-log-reader
                  graph (lambda () (highest-transaction-id session))
                  (lambda (starts-above)
                    ;; Looked at again here, under the lock that a
                    ;; retirement holds: the handshake was sent before.
                    (if (< (highest-transaction-id session) starts-above)
                        (log:warn "A slave at transaction ~D is sent ~
nothing: the log of ~A starts above ~D, and it is to be made again"
                                  (highest-transaction-id session)
                                  (graph-name graph) starts-above)
                        (feed-slave-session graph session)))))
            (log:info "Cleaning up slave session ~A" session)
            (when session
              (remove-slave-session session graph))
            (ignore-errors (usocket:socket-close socket)))
        (error (c)
          (log:error "~:[A slave's handshake~;~:*~A~] erred: ~A"
                     session c))))))

(defun %socket-fd (socket)
  "The file descriptor of the usocket SOCKET, or NIL on a Lisp where it
is not known here."
  (let ((s (usocket:socket socket)))
    (declare (ignorable s))
    #+(or sbcl ecl) (sb-bsd-sockets:socket-file-descriptor s)
    #+ccl (ccl:socket-os-fd s)
    #-(or sbcl ecl ccl) nil))

;; A Windows socket is a handle.
(cffi:defctype socket-fd #+win32 :uint64 #-win32 :int)

(defconstant +sol-socket+ #+(or darwin win32) #xffff #-(or darwin win32) 1)
#+win32 (defconstant +so-exclusiveaddruse+ -5)
#+win32 (defconstant +ipproto-ipv6+ 41)
#+win32 (defconstant +ipv6-v6only+ 27)

(defun %setsockopt-int (fd level name value)
  "setsockopt(2) of an int option.  => true when it took."
  (cffi:with-foreign-object (v :int)
    (setf (cffi:mem-ref v :int) value)
    (zerop (cffi:foreign-funcall "setsockopt" socket-fd fd :int level
                                 :int name :pointer v
                                 :uint32 (cffi:foreign-type-size :int)
                                 :int))))

;; NOTINLINE: tests swap it (CLAUDE.md engine traps).
(declaim (notinline wait-for-socket))
(defun wait-for-socket (socket seconds)
  "Wait up to SECONDS for the usocket SOCKET to have something to read, its
end or an error included, or a connection to accept.  => true then, else
NIL."
  #-win32 (and (usocket:wait-for-input socket :timeout seconds :ready-only t)
               t)
  ;; usocket's misses what the stream holds, and the far end's closing
  ;; (GH #10011).
  #+win32 (or (and (typep socket 'usocket:stream-usocket)
                   (listen (usocket:socket-stream socket)))
              (%socket-ready-p (%socket-fd socket) seconds)))

#+win32
(defun %address-octets (address)
  "The octets of ADDRESS, as USOCKET:SOCKET-LISTEN takes it: a name, digits, or
the octets.  NIL is every IPv4 address.  Signals when there is none."
  (cond ((null address) #(0 0 0 0))
        ((not (stringp address)) address)
        ;; USOCKET finds no IPv6 digits here, and then listens everywhere
        ;; (GH #10012).
        ((string= address "::") (make-array 16 :initial-element 0))
        ((find #\: address) (usocket:ipv6-host-to-vector address))
        (t (usocket:get-host-by-name address))))

#+win32
(defun %check-every-address (port octets)
  "Signal when another program listens on PORT of every address, IPv4's or,
when addresses have 16 OCTETS, IPv6's, or of both kinds.  Windows would give a
server on a single address that program's connections (GH #10012)."
  (flet ((try (class octets both-p)
           ;; An error of another kind says nothing: no IPv6 here, or a
           ;; port that the bind to come will be refused too.
           (let ((socket (ignore-errors
                          (make-instance class :type :stream
                                               :protocol :tcp))))
             (when socket
               (unwind-protect
                    (handler-case
                        (progn
                          (when both-p
                            (%setsockopt-int
                             (sb-bsd-sockets:socket-file-descriptor socket)
                             +ipproto-ipv6+ +ipv6-v6only+ 0))
                          (sb-bsd-sockets:socket-bind
                           socket (make-array octets :initial-element 0)
                           port))
                      (sb-bsd-sockets:address-in-use-error (e) (error e))
                      (error ()))
                 (sb-bsd-sockets:socket-close socket))))))
    (if (= 16 octets)
        (try 'sb-bsd-sockets:inet6-socket 16 nil)
        (try 'sb-bsd-sockets:inet-socket 4 nil))
    (try 'sb-bsd-sockets:inet6-socket 16 t)))

#+win32
(defun %listen-exclusively (port &key address (backlog 5))
  "A listener for octets on PORT of ADDRESS, where two programs may share a
port, one of them on a single address, unless one asks for it alone.  USOCKET
cannot ask (GH #10011)."
  (let* ((host (%address-octets address))
         (socket (make-instance (if (= 16 (length host))
                                    'sb-bsd-sockets:inet6-socket
                                    'sb-bsd-sockets:inet-socket)
                                :type :stream :protocol :tcp))
         (listening-p nil))
    (unwind-protect
         (usocket:with-mapped-conditions ()
           (%check-every-address port (length host))
           (unless (%setsockopt-int (sb-bsd-sockets:socket-file-descriptor
                                     socket)
                                    +sol-socket+ +so-exclusiveaddruse+ 1)
             (error "Port ~D cannot be had alone: setsockopt failed." port))
           (sb-bsd-sockets:socket-bind socket host port)
           (sb-bsd-sockets:socket-listen socket backlog)
           (prog1 (usocket::make-stream-server-socket
                   socket :element-type '(unsigned-byte 8))
             (setf listening-p t)))
      (unless listening-p
        (sb-bsd-sockets:socket-close socket)))))

(defun listen-on-port (port)
  "=> a listener for octets on PORT of every address of this machine.
Signals USOCKET:ADDRESS-IN-USE-ERROR when another has the port."
  ;; The element type here too: on CCL an accepted socket has its
  ;; listener's, and a character stream cannot carry the packets.
  #-win32 (usocket:socket-listen usocket:*wildcard-host* port
                                 :reuse-address t
                                 :element-type '(unsigned-byte 8))
  #+win32 (%listen-exclusively port))

(defun accept-connections (graph make-handler name)
  "Listen on GRAPH's replication port until its replication is stopped.
Each connection gets a thread called NAME, which runs the function that
MAKE-HANDLER returns for GRAPH and the socket."
  (let ((listener (listen-on-port (replication-port graph))))
    (unwind-protect
         (loop until (stop-replication-p graph)
               when (wait-for-socket listener 1)
                 do (let ((socket (usocket:socket-accept
                                   listener
                                   :element-type '(unsigned-byte 8))))
                      (log:debug "Got a connection: ~A" socket)
                      (bordeaux-threads:make-thread
                       (funcall make-handler graph socket) :name name)))
      (usocket:socket-close listener))))

(defun server-accept-loop (graph)
  "The master GRAPH's: a session for each slave that connects."
  (accept-connections graph 'make-slave-session-handler "slave session"))

(defgeneric check-handshake-plist (plist graph)
  (:documentation "Check the validity of the handshake plist for
  GRAPH. Called by the slave.")
  (:method (plist graph)
    (let ((valid-plist (handshake-plist graph)))
      (dolist (field '(:name :schema-digest :protocol-version) t)
        (let ((expected (getf valid-plist field))
              (actual (getf plist field)))
          (unless (equal expected actual)
            (error 'invalid-handshake-data-error
                   :field field
                   :expected expected
                   :actual actual))))
      ;; An older master says nothing of where its log starts.
      (let ((starts-above (getf plist :log-starts-above))
            (have (load-highest-transaction-id graph)))
        (when (and (integerp starts-above) (< have starts-above))
          (error 'slave-behind-error :have have
                                     :starts-above starts-above)))
      t)))


;;; Slave connecting to master

(defgeneric auth-plist (graph)
  (:documentation "Return the authentication/metadata plist for slave
  graph GRAPH.")
  (:method (graph)
    (list :replication-key (replication-key graph)
          :highest-transaction-id
          (load-highest-transaction-id graph))))

(defgeneric initiate-master-session (graph socket)
  (:method (graph socket)
    (let ((handshake-plist (read-plist-packet socket)))
      (log:debug "Got handshake plist ~A" handshake-plist)
      (check-handshake-plist handshake-plist graph)
      (write-plist-packet (auth-plist graph) socket))))

#+win32
(defun %host-unreachable-p (condition)
  "True for the errors of a host that is down or has no route to it, which
usocket has no conditions for on Windows (GH #10011)."
  (and (typep condition 'sb-bsd-sockets:socket-error)
       (member (sb-bsd-sockets::socket-error-errno condition)
               '(10064 10065))
       t))

(deftype retryable-network-error ()
  "A network connection attempt that signals one of these errors may
  be retried."
  '(or
    usocket:ns-host-not-found-error
    usocket:connection-refused-error usocket:network-unreachable-error
    usocket:host-unreachable-error usocket:network-down-error
    usocket:host-down-error usocket:timeout-error
    #+win32 (satisfies %host-unreachable-p)))

;;; A connection whose far end vanishes without a FIN or a reset -- its host
;;; lost power, a firewall dropped the state -- never becomes readable, so
;;; a reader waits on it for good.  TCP keep-alive has the kernel probe an
;;; idle connection and fail it when the probes go unanswered (GH #552).

(defparameter *replication-keepalive* '(:idle 60 :interval 10 :count 5)
  "Keep-alive on a slave's connection to its master and a device's to its
hub: seconds idle before the first probe, seconds between probes, probes
unanswered before the connection fails -- a vanished far end is noticed
in IDLE + INTERVAL * COUNT seconds.  NIL leaves the platform's default,
which on Linux and Windows waits about two hours (GH #552).")

(defconstant +so-keepalive+ #+(or darwin win32) 8 #-(or darwin win32) 9)
(defconstant +ipproto-tcp+ 6)
(defconstant +tcp-keepidle+
  #+darwin #x10 #+win32 3 #-(or darwin win32) 4) ; macOS: TCP_KEEPALIVE
(defconstant +tcp-keepintvl+ #+darwin #x101 #+win32 17 #-(or darwin win32) 5)
(defconstant +tcp-keepcnt+ #+darwin #x102 #+win32 16 #-(or darwin win32) 6)

;; NOTINLINE: a test counts the calls by swapping it (CLAUDE.md engine traps).
(declaim (notinline %enable-keepalive))
(defun %enable-keepalive (socket &optional (spec *replication-keepalive*))
  "Turn TCP keep-alive on for the usocket SOCKET, with SPEC's times (see
*REPLICATION-KEEPALIVE*); SPEC NIL keeps the platform's.  A refusal is
logged, not signalled: the connection works without it (GH #552)."
  (let ((fd (%socket-fd socket)))
    (when (and fd spec #+(or linux darwin win32) t
               #-(or linux darwin win32) nil)
      (unless (and (%setsockopt-int fd +sol-socket+ +so-keepalive+ 1)
                   (%setsockopt-int fd +ipproto-tcp+ +tcp-keepidle+
                                    (getf spec :idle))
                   (%setsockopt-int fd +ipproto-tcp+ +tcp-keepintvl+
                                    (getf spec :interval))
                   (%setsockopt-int fd +ipproto-tcp+ +tcp-keepcnt+
                                    (getf spec :count)))
        (log:warn "TCP keep-alive not set on fd ~A: a far end that ~
vanishes may not be noticed (GH #552)" fd))))
  socket)

(defun connect-slave-to-master (host port &key (attempts 10))
  "Connect to the master server for GRAPH. On successful network
connection, authenticates and returns the socket. In the event of a
retryable network error, retries with an exponential retry timeout."
  (let ((timeout 1)
        (attempt 1))
    (loop
      (when (<= attempts attempt)
        (error "Failed to connect to master ~A:~A after ~A attempts"
               host port attempts))
      (handler-case
          (let* ((socket (%enable-keepalive
                          (usocket:socket-connect
                           host port :element-type '(unsigned-byte 8))))
                 (stream (usocket:socket-stream socket)))
            (unless (open-stream-p stream)
              (error "Unable to connect"))
            (return socket))
        (retryable-network-error (condition)
          (log:info "Slave connection attempt ~A failed with ~A, ~
                     retrying in ~A second~:P"
                    attempt
                    condition
                    timeout)
          (sleep timeout)
          (incf timeout timeout)
          (incf attempt))
        (error (condition)
          (error "Failed to connect to master ~A:~A: ~A"
                 host port condition))))))

(declaim (notinline apply-replicated-transaction)) ; a test swaps it
(defun apply-replicated-transaction (transaction graph)
  "Apply TRANSACTION, which the master sent, to the slave GRAPH, unless
GRAPH has applied it already.  => true when it was applied.  An apply
is not idempotent, and a master of the files' engine sent a transaction
twice while a slave caught up (GH #504).  The master sends in id order,
so one at or below the highest id applied is a second copy."
  (let ((id (transaction-id transaction)))
    (cond ((<= id (load-highest-transaction-id graph))
           (log:info "Dropping transaction ~D from the master: at or ~
below the highest applied" id)
           nil)
          (t
           (apply-transaction transaction graph)
           t))))

;;; A slave appends what it is sent to its own commit log, then applies
;;; it and advances its mark; its open applies the records above the
;;; mark (GH #10078; the spec's section 7; docs/tla/Commit.tla, "Take",
;;; "SApply", "SReplay").

(defun apply-received-record (graph id body
                              &optional (writes
                                         (writes (load-tx-octets body))))
  "Append the transaction ID, whose header and writes are BODY, to the
slave GRAPH's commit log, and apply it; WRITES are BODY's, decoded.  =>
true; NIL, with nothing done, when the log or the mark has ID already.
A :STRICT slave flushes before the apply; otherwise the log's thread
does, soon.  An error after the append stops GRAPH: its mark is below a
record of its log, and no later record may pass it.  Signals
STORE-NOT-ACCEPTING-ERROR for a store that has stopped, LOG-APPEND-ERROR
when nothing was appended."
  (let ((log (commit-log graph))
        (crc (crc32c body))
        (strict-p (eq :strict (graph-durability graph)))
        (transaction (make-instance 'replicated-transaction
                                    :graph graph
                                    :transaction-id id
                                    :writes writes))
        (applied-p nil))
    (unless log
      (error "~A is a slave without a commit log: it takes nothing"
             (graph-name graph)))
    (with-warnings-after
      ;; The lock keeps the append out of what a failed flush writes
      ;; again (commit-log.lisp, %REWRITE-UNFLUSHED).
      (with-transaction-manager-lock ((transaction-manager graph))
        (check-store-not-stopped graph)
        (cond ((<= id (max (load-highest-transaction-id graph)
                           (commit-log-highest-id log)))
               (log:info "Dropping transaction ~D from the master: the ~
log or the mark has it" id))
              (t
               (with-id-file (graph)
                 (holding-off-interrupts
                   (let ((appended-p nil))
                     (unwind-protect
                          (progn
                            (commit-log-append log id body crc)
                            (setf appended-p t)
                            (when strict-p
                              (commit-log-flush log))
                            (apply-replicated-transaction transaction
                                                          graph)
                            (setf applied-p t))
                       (when (and appended-p (not applied-p))
                         (stop-store
                          graph
                          "its master's record was not applied whole")))))))))
      (when (and applied-p (not strict-p))
        (commit-log-flush-soon log)))
    applied-p))

(defparameter *slave-reconnect-delay* 1
  "Seconds a slave waits before it connects to its master again.  The
wait doubles, up to *SLAVE-RECONNECT-MAX-DELAY*, each time a connection
brings no transaction.  Set it globally: the slave has its own thread.")

(defparameter *slave-reconnect-max-delay* 60
  "The longest a slave waits, in seconds, before it connects again.")

(defun wait-for-master (socket graph)
  "Wait until there is something to read from SOCKET, its end included.
=> true then, NIL when GRAPH's replication is stopped first."
  (loop until (stop-replication-p graph)
        thereis (wait-for-socket socket 1)))

(defun receive-record (socket graph)
  "Read a transaction from SOCKET.  => its id; its header and writes as
they came, joined: its record's body; and its writes, decoded here, so
that what cannot be decoded ends the connection and no more (GH #549).
Nothing is written.  Signals DISK-ROOM-LOW-ERROR before the writes are
read when GRAPH's disk has no room for them (GH #10011)."
  (let ((packet (read-packet socket)))
    (check-packet-type packet +tx-header-type-code+)
    (let ((header (deserialize-tx-header-vector packet)))
      (check-disk-room graph (+ (length packet) (write-size header)))
      (let ((packets (loop repeat (write-count header)
                           collect (read-packet socket))))
        (values (transaction-id header)
                (apply #'join-octets packet packets)
                (mapcar #'deserialize-tx-write-vector packets))))))

(defun follow-master (graph)
  "Connect the slave GRAPH to its master and apply what it sends, until
the connection ends or replication is stopped.  => how many transactions
arrived.  An error in connecting, or in reading or decoding what it
sends, ends the connection, and so does a record that GRAPH's log
refused.  One that connecting again would only repeat is signalled: a
handshake that does not match, a master whose log starts above what
GRAPH has (SLAVE-BEHIND-ERROR), a failed apply, a store that has stopped
\(GH #549, #10078)."
  (let ((socket nil) (received 0))
    (flet ((from-master (function)
             (handler-case (funcall function)
               ((and error (not invalid-handshake-data-error)
                     (not slave-behind-error))
                 (c)
                 (log:warn "The session with the master ~A:~A ended: ~A"
                           (master-host graph) (replication-port graph) c)
                 (return-from follow-master received)))))
      (unwind-protect
           (progn
             (from-master
              (lambda ()
                (setf socket (%enable-keepalive
                              (usocket:socket-connect
                               (master-host graph) (replication-port graph)
                               :element-type '(unsigned-byte 8))))
                (when (wait-for-master socket graph)
                  (initiate-master-session graph socket)
                  (log:info "Master session initiated"))))
             (loop while (from-master
                          (lambda () (wait-for-master socket graph)))
                   do (multiple-value-bind (id body writes)
                          (from-master
                           (lambda () (receive-record socket graph)))
                        ;; Refused, with nothing appended: it comes
                        ;; again with the next connection.
                        (handler-case
                            (apply-received-record graph id body writes)
                          (log-append-error (c)
                            (from-master (lambda () (error c)))))
                        (incf received)))
             received)
        (when socket
          (ignore-errors (usocket:socket-close socket)))))))

(defgeneric slave-loop (graph)
  (:documentation
   "This function is called in a slave to connect to a master and
   receive transaction packets.  It connects again whenever the
   connection ends, from the highest transaction id applied, until
   replication is stopped.")
  (:method (graph)
    ;; Bind *graph* for this slave thread: the transaction deserializers
    ;; (deserialize-edge-head etc.) default their :graph arg to *graph* when
    ;; resolving node type-ids against the schema, and a fresh thread has it
    ;; unbound.
    (let ((*graph* graph)
          (delay *slave-reconnect-delay*))
      (loop
        (when (plusp (follow-master graph))
          (setf delay *slave-reconnect-delay*))
        ;; In short sleeps: STOP-REPLICATION waits for this thread.
        (loop for left = delay then (- left 1/4)
              until (or (<= left 0) (stop-replication-p graph))
              do (sleep (min left 1/4)))
        (when (stop-replication-p graph)
          (log:info "Replication stopping")
          (return))
        (setf delay (min (* 2 delay) *slave-reconnect-max-delay*))))))


;;; Starting/stopping replication

(defun make-replication-thread (graph name function)
  "A thread called NAME that calls FUNCTION, a part of GRAPH's
replication.  An error that leaves FUNCTION is logged and kept for
REPLICATION-ENDED-BY, and the thread ends: unhandled, it would end an
image whose debugger is off (GH #10097)."
  (bordeaux-threads:make-thread
   (lambda ()
     (handler-case (funcall function)
       (error (c)
         (setf (replication-ended-by graph) c)
         (log:error "The thread ~S ended: ~A" name c))))
   :name name))

;; Base no-op start/stop-replication methods on the plain GRAPH class moved to
;; graph-class.lisp (graph-db/core) so the embeddable core can open a graph
;; without this network-transport file.  Only the master/slave methods remain.
(defmethod start-replication ((graph master-graph) &key (package :graph-db))
  (declare (ignore package))
  (check-replicable graph)                      ; GH #186
  (setf (stop-replication-p graph) nil
        (replication-ended-by graph) nil)
  (setf (replication-listener graph)
        (make-replication-thread
         graph (format nil "server listener for ~A" (graph-name graph))
         (lambda () (server-accept-loop graph)))))

(defmethod stop-replication ((graph master-graph))
  (setf (stop-replication-p graph) t)
  (broadcast-to-slaves :shutdown graph)
  (let ((listener (replication-listener graph)))
    (when (and (threadp listener)
               (thread-alive-p listener))
      (join-thread listener))))

(defmethod start-replication ((graph slave-graph) &key package)
  (declare (ignore package))
  (check-replicable graph)                      ; GH #186
  (setf (stop-replication-p graph) nil
        (replication-ended-by graph) nil)
  (setf (slave-thread graph)
        (make-replication-thread
         graph (format nil "~A-repl-slave-thread" (graph-name graph))
         (lambda () (slave-loop graph)))))

(defmethod stop-replication ((graph slave-graph))
  (setf (stop-replication-p graph) t)
  (when (and (threadp (slave-thread graph))
             (thread-alive-p (slave-thread graph)))
    (join-thread (slave-thread graph))))
