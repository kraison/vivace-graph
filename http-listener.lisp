;;;; Serving a clack app over HTTP: the listener START-REST and
;;;; START-GUI share (GH #614).

(in-package :graph-db)

;; SBCL's streams on Windows keep no time limit, and what a client has not
;; read yet is thrown away when a server closes with input unread (GH #10012).
#+win32
(progn
  (defvar *linger-seconds* 2
    "How long a connection that the server closes still takes what the client
sends, and drops it.")

  (defvar *linger-limit* 32
    "How many connections at once do so.  The others are closed at once, and
a client that was still sending may miss its answer: each that waits has a
thread, and anybody can open one (GH #10089).")

  (defvar *lingering* 0
    "How many do so now.  Changed under *LINGER-LOCK*.")
  (defvar *linger-lock* (bordeaux-threads:make-lock "lingering"))

  (defclass %timed-stream (sb-gray:fundamental-binary-input-stream
                           sb-gray:fundamental-binary-output-stream)
    ((socket-stream :initarg :socket-stream :reader %socket-stream)
     (seconds :initarg :seconds :reader %idle-limit)
     (buffer :initform (make-array 16384 :element-type '(unsigned-byte 8))
             :reader %input)
     (start :initform 0 :accessor %input-start)
     (end :initform 0 :accessor %input-end))
    (:documentation "Octets both ways over SOCKET-STREAM, an SBCL socket's
stream that nothing else reads.  A wait for input longer than SECONDS signals
SB-SYS:IO-TIMEOUT, as SBCL's stream does elsewhere; NIL waits for ever."))

  (defun %receive (stream seconds)
    "Fill STREAM's input, which is used up, with what comes within SECONDS.
Returns true, NIL at the end, and :TIMEOUT."
    (let ((handle (sb-sys:fd-stream-fd (%socket-stream stream)))
          (buffer (%input stream)))
      (if (and seconds (not (%socket-ready-p handle seconds)))
          :timeout
          (let ((n (cffi:with-pointer-to-vector-data (pointer buffer)
                     (cffi:foreign-funcall
                      "recv" socket-fd handle :pointer pointer
                      :int (length buffer) :int 0 :int))))
            (when (minusp n)
              (error 'sb-int:simple-stream-error
                     :stream (%socket-stream stream)
                     :format-control "The connection was lost (error ~D)."
                     :format-arguments
                     (list (cffi:foreign-funcall "WSAGetLastError" :int))))
            (setf (%input-start stream) 0
                  (%input-end stream) n)
            (plusp n)))))

  (defun %input-p (stream)
    "Wait for input.  NIL at its end."
    (or (< (%input-start stream) (%input-end stream))
        (case (%receive stream (%idle-limit stream))
          ((nil) nil)
          (:timeout (error 'sb-sys:io-timeout
                           :stream (%socket-stream stream) :direction :input
                           :seconds (%idle-limit stream)))
          (t t))))

  (defmethod sb-gray:stream-read-byte ((stream %timed-stream))
    (if (%input-p stream)
        (prog1 (aref (%input stream) (%input-start stream))
          (incf (%input-start stream)))
        :eof))

  (defmethod sb-gray:stream-read-sequence ((stream %timed-stream) sequence
                                           &optional (start 0) end)
    (let ((end (or end (length sequence))))
      (loop while (and (< start end) (%input-p stream))
            do (let* ((from (%input-start stream))
                      (n (min (- end start) (- (%input-end stream) from))))
                 (replace sequence (%input stream)
                          :start1 start :end1 end
                          :start2 from :end2 (+ from n))
                 (incf (%input-start stream) n)
                 (incf start n)))
      start))

  (defmethod sb-gray:stream-listen ((stream %timed-stream))
    (or (< (%input-start stream) (%input-end stream))
        (eq t (%receive stream 0))))

  (defmethod sb-gray:stream-write-byte ((stream %timed-stream) octet)
    (write-byte octet (%socket-stream stream)))

  (defmethod sb-gray:stream-write-sequence ((stream %timed-stream) sequence
                                            &optional (start 0) end)
    (write-sequence sequence (%socket-stream stream) :start start :end end))

  (defmethod sb-gray:stream-force-output ((stream %timed-stream))
    (force-output (%socket-stream stream)))

  (defmethod sb-gray:stream-finish-output ((stream %timed-stream))
    (finish-output (%socket-stream stream)))

  (defun %linger (stream)
    "Say that no more comes, then drop what the client sends until it closes,
for *LINGER-SECONDS* at most.  Not only when input waits: some can be on its
way."
    (cffi:foreign-funcall "shutdown"
                          socket-fd (sb-sys:fd-stream-fd
                                     (%socket-stream stream))
                          :int 1        ; SD_SEND
                          :int)
    (loop with end = (+ (get-internal-real-time)
                        (* *linger-seconds* internal-time-units-per-second))
          for left = (/ (- end (get-internal-real-time))
                        internal-time-units-per-second)
          while (and (plusp left) (eq t (%receive stream left)))))

  (defun %may-linger-p ()
    "Count one more that waits, unless *LINGER-LIMIT* do.  => true if so."
    (bordeaux-threads:with-lock-held (*linger-lock*)
      (when (< *lingering* *linger-limit*)
        (incf *lingering*))))

  (defmethod close ((stream %timed-stream) &key abort)
    (when (%may-linger-p)
      (unwind-protect (ignore-errors (%linger stream))
        (bordeaux-threads:with-lock-held (*linger-lock*)
          (decf *lingering*))))
    (close (%socket-stream stream) :abort abort)
    (call-next-method))

  (defclass %windows-acceptor (clack.handler.hunchentoot::clack-acceptor)
    ()
    (:documentation "Has its port alone, and %TIMED-STREAMs."))

  (defmethod hunchentoot:start-listening ((acceptor %windows-acceptor))
    (setf (hunchentoot::acceptor-listen-socket acceptor)
          (%listen-exclusively
           (hunchentoot:acceptor-port acceptor)
           :address (hunchentoot:acceptor-address acceptor)
           :backlog (hunchentoot:acceptor-listen-backlog acceptor)))
    (values))

  (defmethod hunchentoot:initialize-connection-stream
      ((acceptor %windows-acceptor) stream)
    ;; Set here for its 503 too, which closes the stream bound outside.
    (setf hunchentoot::*hunchentoot-stream*
          (make-instance '%timed-stream
                         :socket-stream stream
                         :seconds (hunchentoot:acceptor-read-timeout
                                   acceptor))))

  (defmethod hunchentoot:stop :before ((acceptor %windows-acceptor) &key soft)
    "Hunchentoot connects to wake the thread that accepts.  Refused, when that
thread has seen the flag and left, this takes Windows 2 s; and USOCKET cannot
connect to an IPv6 address here, so that thread would wait for ever."
    (declare (ignore soft))
    (let ((thread (hunchentoot::acceptor-process
                   (hunchentoot::acceptor-taskmaster acceptor))))
      (multiple-value-bind (address port)
          (usocket:get-local-name
           (hunchentoot::acceptor-listen-socket acceptor))
        (bordeaux-threads:with-lock-held
            ((hunchentoot::acceptor-shutdown-lock acceptor))
          (setf (hunchentoot::acceptor-shutdown-p acceptor) t))
        (loop repeat 3
              while (bordeaux-threads:thread-alive-p thread)
              do (sleep 0.01))
        (when (and (= 16 (length address))
                   (bordeaux-threads:thread-alive-p thread))
          (let ((socket (make-instance 'sb-bsd-sockets:inet6-socket
                                       :type :stream :protocol :tcp)))
            (unwind-protect
                 (ignore-errors
                  (sb-bsd-sockets:socket-connect
                   socket
                   (if (every #'zerop address)
                       (usocket:ipv6-host-to-vector "::1")
                       address)
                   port))
              (sb-bsd-sockets:socket-close socket))))))))

(defvar *request-secrets* '()
  "Strings that the report of this request's failure must not show.")

(defun %without-secrets (text)
  "TEXT with *** for each of *REQUEST-SECRETS*, printed by ~A or by ~S."
  (dolist (secret *request-secrets* text)
    (when (and (stringp secret) (plusp (length secret)))
      (let ((quoted (prin1-to-string secret)))
        (dolist (form (list (subseq quoted 1 (1- (length quoted))) secret))
          (setf text (cl-ppcre:regex-replace-all
                      (cl-ppcre:quote-meta-chars form) text "***")))))))

(defun %running-functions ()
  "The names, as strings, of the functions this thread is in, the newest
first.  Not their arguments: a handler's are the request, its password
with it.  NIL on a Lisp but SBCL."
  #+sbcl
  (let ((names '())
        (*print-pretty* nil))
    (sb-debug:map-backtrace
     (lambda (frame)
       (push (prin1-to-string
              (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)))
             names))
     :count 100)
    (nreverse names)))

(defun %log-failure (condition env)
  "Log that the request of ENV, a clack environment, failed with CONDITION."
  ;; Bound first: LOG:ERROR evaluates its arguments deep in the logger.
  (let ((text (%without-secrets
               (or (ignore-errors (princ-to-string condition))
                   (prin1-to-string (type-of condition)))))
        (functions (%running-functions)))
    (log:error "HTTP: ~A ~S failed: ~A~{~%  ~A~}"
               (getf env :request-method) (getf env :path-info)
               text functions)))

(defun %reporting-failures (app debug)
  "The clack APP, which answers 500 when it fails, and logs it without
what the request carried.  Lack's own report prints the request whole,
and Clack's the error as it is (GH #10088).  With DEBUG what it signals
goes on, to the debugger."
  (lambda (env)
    (flet ((failed (condition)
             (%log-failure condition env)
             (list 500 '() (list "Internal Server Error")))
           (run () (funcall app env)))
      (block nil
        (handler-bind ((error (lambda (condition)
                                (let ((answer (failed condition)))
                                  (unless debug (return answer))))))
          (if debug
              (run)
              ;; No ERROR: a full stack or heap, a time limit.  Nobody
              ;; else takes it before the debugger, which ends a server
              ;; that has none (GH #10106).  Logged once unwound: there
              ;; may be no stack left to do it on.
              (handler-case (run)
                ((and serious-condition (not error)) (condition)
                  (failed condition)))))))))

(defun start-http-listener (app &key (port 5000) (address "127.0.0.1")
                                  debug silent)
  "Serve the clack APP through Hunchentoot on ADDRESS:PORT as
CLACK:CLACKUP does, and return the started acceptor.  Unlike CLACKUP it
binds in the caller: it returns once the socket listens, and a bind
error (USOCKET:ADDRESS-IN-USE-ERROR for a taken port) signals here (GH
#614).  DEBUG defaults to NIL, not CLACKUP's T: a handler's error then
answers 500 instead of entering the debugger in its worker thread (GH
#618).  Stop it with STOP-HTTP-LISTENER."
  (clack.handler.hunchentoot::initialize)
  (let ((acceptor
          (make-instance #+win32 '%windows-acceptor
                         #-win32 'clack.handler.hunchentoot::clack-acceptor
                         :app (%reporting-failures (lack:builder app) debug)
                         :debug debug
                         :address address
                         :port port
                         :access-log-destination nil
                         :error-template-directory nil)))
    (hunchentoot:start acceptor)
    (unless silent
      (format t "~&Hunchentoot server is started.~%Listening on ~A:~A.~%"
              address port))
    acceptor))

(defun stop-http-listener (listener)
  "Stop LISTENER, from START-HTTP-LISTENER or CLACK:CLACKUP: a host may
keep CLACKUP's handler in *CLACK-APP* for STOP-REST (GH #614).  A
stopped one is left alone.  Returns T."
  (if (typep listener 'hunchentoot:acceptor)
      ;; A second stop joins the listener thread again: on CCL that
      ;; blocks for good (GH #433).
      (when (hunchentoot:started-p listener)
        (hunchentoot:stop listener))
      (clack:stop listener))
  t)
