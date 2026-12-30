;;;; End-to-end tests for the REST layer (rest.lisp) over REAL HTTP.
;;;;
;;;; Unlike rest-tests.lisp -- which calls the request handlers in-process with a
;;;; hand-built params alist -- these start an actual server with START-REST and
;;;; drive it with DRAKMA, so they exercise the full path: routing, the
;;;; auth/graph wrappers, query- and form-parameter parsing, and (crucially) the
;;;; JSON request-body reader for ad-hoc pattern queries, none of which the
;;;; in-process tests touch.
;;;;
;;;; AUTH-REST-USER normally shells out to htpasswd/openssl; WITH-HTTP-REST stubs
;;;; it to a fixed user/password verdict so both the 200 and 401 paths run.
;;;;
;;;; Reuses the g-person / g-knows schema and the friendsOf def-query + the
;;;; make-a-knows-b-and-c helper from rest-tests.lisp.

(in-package #:graph-db/test)

(def-suite rest-http-suite
  :description "REST endpoints exercised end-to-end over real HTTP."
  :in graph-db-suite)

(in-suite rest-http-suite)

;; A FIXED port is a cross-run contaminator on a shared host exactly like a fixed
;; temp path, but fails worse: a second concurrent run either cannot bind, or its
;; requests reach the FIRST run's server and read that run's graph.  Ask the OS
;; for a free port per server instead.
(defparameter *http-test-port* 17893)

(defun free-tcp-port ()
  "An unused loopback port: bind port 0, read what the OS assigned, release it."
  (let ((s (usocket:socket-listen "127.0.0.1" 0 :reuse-address t)))
    (unwind-protect (usocket:get-local-port s)
      (usocket:socket-close s))))

;; A trivial procedure to exercise the /procedure route over HTTP.
(def-rest-procedure :echo (msg)
  (json:encode-json-to-string (list (cons :echo msg))))

(defmacro with-http-rest ((&key (user "u") (pass "p")) &body body)
  "Start a real REST server on *HTTP-TEST-PORT* with AUTH-REST-USER stubbed to
accept USER/PASS, run BODY, then stop the server and restore auth."
  (let ((saved (gensym "AUTH")))
    `(let ((,saved (symbol-function 'graph-db::auth-rest-user))
           (*http-test-port* (free-tcp-port)))
       (unwind-protect
            (progn
              (setf (symbol-function 'graph-db::auth-rest-user)
                    (lambda (u p) (and (string= u ,user) (string= p ,pass))))
              (graph-db:start-rest *http-test-port*)
              ,@body)
         (ignore-errors (graph-db:stop-rest))
         (setf (symbol-function 'graph-db::auth-rest-user) ,saved)))))

(defun http-url (path)
  (format nil "http://127.0.0.1:~D~A" *http-test-port* path))

(defun graph-path (suffix)
  "A path under the test graph, e.g. (graph-path \"/query/friendsOf\")."
  (format nil "/graph/~A~A" (rest-graph-name) suffix))

(defun http-json (path &key (method :get) parameters content)
  "Make an HTTP request and return (values decoded-json status-code).  DRAKMA
returns 4xx/5xx without signaling, so the status is always available."
  (multiple-value-bind (body status)
      (drakma:http-request (http-url path)
                           :method method
                           :parameters parameters
                           :content content
                           :content-type (when content "application/json"))
    (let ((string (cond ((null body) "")
                        ((stringp body) body)
                        (t (flexi-streams:octets-to-string
                            body :external-format :utf-8)))))
      (values (when (plusp (length string))
                (ignore-errors (json:decode-json-from-string string)))
              status))))

(defun auth-params (&rest extra)
  (append '(("username" . "u") ("password" . "p")) extra))

(defun %rest-port-accepts-p (port)
  "True when a TCP connect to loopback PORT is accepted now."
  (handler-case
      (progn (usocket:socket-close (usocket:socket-connect "127.0.0.1" port))
             t)
    (usocket:connection-refused-error () nil)))

(defun %rest-wait-until (thunk &optional (seconds 10))
  "Poll THUNK every 50 ms for up to SECONDS; its last value."
  (loop with end = (+ (get-internal-real-time)
                      (* seconds internal-time-units-per-second))
        for value = (funcall thunk)
        until (or value (> (get-internal-real-time) end))
        do (sleep 0.05)
        finally (return value)))

(defun %rest-status-at-once (path)
  "The status of a GET of PATH, sent with no connect timeout, so a
refused connect fails at once (GH #614).  Drakma takes
:CONNECTION-TIMEOUT only on the Lisps named; elsewhere its connect
blocks, which a refusal also ends at once."
  (nth-value 1 (apply #'drakma:http-request (http-url path)
                      #+(or abcl clisp lispworks mcl openmcl sbcl)
                      '(:connection-timeout nil)
                      #-(or abcl clisp lispworks mcl openmcl sbcl)
                      '())))

(test start-rest-listens-before-it-returns
  "A request sent the moment START-REST returns is answered (GH #614)."
  (let ((*http-test-port* (free-tcp-port)))
    (unwind-protect
         (progn
           (graph-db:start-rest *http-test-port*)
           (is (integerp (%rest-status-at-once "/"))))
      (ignore-errors (graph-db:stop-rest)))))

(test start-rest-listens-only-on-loopback
  "START-REST's socket is bound to loopback, not to every interface
(GH #614)."
  (let ((*http-test-port* (free-tcp-port)))
    (unwind-protect
         (progn
           (graph-db:start-rest *http-test-port*)
           (is (equalp #(127 0 0 1)
                       (usocket:get-local-address
                        (hunchentoot::acceptor-listen-socket
                         graph-db::*clack-app*)))))
      (ignore-errors (graph-db:stop-rest)))))

(test start-rest-on-a-taken-port-signals
  "START-REST on a port another socket holds signals in the caller
(GH #614)."
  (let ((holder (usocket:socket-listen "127.0.0.1" 0)))
    (unwind-protect
         (signals usocket:address-in-use-error
           (graph-db:start-rest (usocket:get-local-port holder)))
      (usocket:socket-close holder))))

(test stop-rest-stops-what-start-rest-started
  "STOP-REST closes the port START-REST opened, and a second STOP-REST
does nothing (GH #614)."
  (let ((port (free-tcp-port)))
    (unwind-protect
         (progn
           (graph-db:start-rest port)
           (is-true (%rest-port-accepts-p port))
           (graph-db:stop-rest)
           (is-false (%rest-port-accepts-p port))
           (finishes (graph-db:stop-rest)))
      (ignore-errors (graph-db:stop-rest)))))

(test stop-rest-stops-a-clackup-handler
  "STOP-REST still stops a handler from CLACK:CLACKUP, which a host
that serves its own app may store in *CLACK-APP* (GH #614)."
  (let* ((port (free-tcp-port))
         (handler (clack:clackup (lambda (env)
                                   (declare (ignore env))
                                   '(200 () ("ok")))
                                 :port port :debug nil :silent t)))
    (unwind-protect
         (progn
           (is-true (%rest-wait-until
                     (lambda () (%rest-port-accepts-p port))))
           (graph-db:stop-rest handler)
           (is-true (%rest-wait-until
                     (lambda () (not (%rest-port-accepts-p port))))))
      (ignore-errors (clack:stop handler)))))

(test http-get-graph-returns-schema
  "GET /graph/<g> returns the schema JSON over HTTP."
  (with-test-graph (g)
    (declare (ignore g))
    (with-http-rest ()
      (multiple-value-bind (j status) (http-json (graph-path "") :parameters (auth-params))
        (is (= 200 status))
        (is (string-equal "graph" (princ-to-string (cdr (assoc :type j)))))))))

(test http-post-then-get-vertex
  "POST a vertex and GET it back over HTTP."
  (with-test-graph (g)
    (declare (ignore g))
    (with-http-rest ()
      (multiple-value-bind (j status)
          (http-json (graph-path "/vertex/gPerson")
                     :method :post :parameters (auth-params '("name" . "Alice")))
        (is (= 200 status))
        (let ((id (cdr (assoc :id j))))
          (is-true id)
          (multiple-value-bind (j2 s2)
              (http-json (graph-path (format nil "/vertex/~A" id)) :parameters (auth-params))
            (is (= 200 s2))
            (is (string= "Alice" (cdr (assoc :name j2))))))))))

;; A procedure that signals, as a handler with a bug would (GH #618).
(def-rest-procedure :fail-on-purpose (reason)
  (error "GH #618: a REST procedure failing on purpose for a test~@[: ~A~]"
         reason))

(defun %rest-answer-within (seconds thunk)
  "THUNK's values as a list when it returns within SECONDS, else
(:NO-ANSWER).  It runs in a thread of its own, left behind when a
request never answers, and sees this thread's *HTTP-TEST-PORT* (GH
#618)."
  (let* ((none (list :no-answer))
         (answer none))
    (bt:make-thread
     (lambda ()
       (setf answer (handler-case (multiple-value-list (funcall thunk))
                      (error (e) (list :error (type-of e))))))
     :initial-bindings (acons '*http-test-port* *http-test-port*
                              bt:*default-special-bindings*))
    (%rest-wait-until (lambda () (not (eq answer none))) seconds)
    answer))

(test a-rest-procedure-that-signals-answers-500
  "A procedure whose body signals answers 500, and the server goes on
serving (GH #618)."
  (with-test-graph (g)
    (declare (ignore g))
    (with-http-rest ()
      (is (eql 500 (second (%rest-answer-within
                            5 (lambda ()
                                (http-json (graph-path
                                            "/procedure/failOnPurpose")
                                           :method :post
                                           :parameters (auth-params)))))))
      (is (eql 200 (second (%rest-answer-within
                            5 (lambda ()
                                (http-json (graph-path "")
                                           :parameters (auth-params))))))))))

(test a-rest-route-that-signals-answers-500
  "Any route on *REST-APP* that signals answers 500, and the server
goes on serving (GH #618)."
  (with-http-rest ()
    (setf (ningle:route graph-db::*rest-app* "/fail-on-purpose")
          (lambda (params)
            (declare (ignore params))
            (error "GH #618: a REST route failing on purpose for a test")))
    (is (eql 500 (second (%rest-answer-within
                          5 (lambda () (http-json "/fail-on-purpose"))))))
    (is (integerp (second (%rest-answer-within
                           5 (lambda () (http-json "/"))))))))

(test http-procedure-echo
  "POST /graph/<g>/procedure/echo runs a def-rest-procedure over HTTP."
  (with-test-graph (g)
    (declare (ignore g))
    (with-http-rest ()
      (multiple-value-bind (j status)
          (http-json (graph-path "/procedure/echo")
                     :method :post :parameters (auth-params '("msg" . "hi")))
        (is (= 200 status))
        (is (string= "hi" (cdr (assoc :echo j))))))))

(test http-def-query-friends
  "POST /graph/<g>/query/friendsOf runs a named def-query over HTTP."
  (with-test-graph (g)
    (declare (ignore g))
    (make-a-knows-b-and-c)
    (with-http-rest ()
      (multiple-value-bind (j status)
          (http-json (graph-path "/query/friendsOf")
                     :method :post :parameters (auth-params '("name" . "A")))
        (is (= 200 status))
        (is (equal '("B" "C")
                   (sort (mapcar (lambda (row) (cdr (assoc :friend-name row))) j)
                         #'string<)))))))

(test http-pattern-query-json-body
  "POST /graph/<g>/query with a JSON body runs an ad-hoc pattern query --
exercises the request-body reader the in-process tests bypass."
  (with-test-graph (g)
    (declare (ignore g))
    (make-a-knows-b-and-c)
    (with-http-rest ()
      ;; auth in the query string, since the body carries the query DSL
      (multiple-value-bind (j status)
          (http-json (graph-path "/query?username=u&password=p")
                     :method :post
                     :content "{\"match\":[{\"vertex\":\"?p\",\"type\":\"gPerson\"},
                                          {\"edge\":\"gKnows\",\"from\":\"?p\",\"to\":\"?f\"}],
                                \"where\":[{\"slot\":\"?p\",\"name\":\"name\",\"value\":\"A\"},
                                           {\"slot\":\"?f\",\"name\":\"name\",\"bind\":\"?fn\"}],
                                \"select\":[\"?fn\"]}")
        (is (= 200 status))
        (is (equal '("B" "C")
                   (sort (mapcar (lambda (row) (cdr (assoc :fn row))) j) #'string<)))))))

(test http-pattern-query-ndjson
  "A pattern query with format=ndjson streams newline-delimited JSON over HTTP."
  (with-test-graph (g)
    (declare (ignore g))
    (make-a-knows-b-and-c)              ; A, B, C
    (with-http-rest ()
      (multiple-value-bind (body status)
          (drakma:http-request
           (http-url (graph-path "/query?username=u&password=p"))
           :method :post :content-type "application/json"
           :content "{\"match\":[{\"vertex\":\"?p\",\"type\":\"gPerson\"}],
                      \"where\":[{\"slot\":\"?p\",\"name\":\"name\",\"bind\":\"?n\"}],
                      \"select\":[\"?n\"],\"format\":\"ndjson\"}")
        (is (= 200 status))
        (let* ((string (if (stringp body) body
                           (flexi-streams:octets-to-string body :external-format :utf-8)))
               (lines (remove "" (uiop:split-string string :separator '(#\Newline))
                              :test #'string=)))
          (is (= 3 (length lines)) "one JSON object per result row")
          (is (every (lambda (l) (assoc :n (json:decode-json-from-string l))) lines)))))))

(test http-bad-credentials-401
  "Wrong credentials yield 401 over HTTP."
  (with-test-graph (g)
    (declare (ignore g))
    (with-http-rest ()
      (multiple-value-bind (j status)
          (http-json (graph-path "")
                     :parameters '(("username" . "u") ("password" . "wrong")))
        (declare (ignore j))
        (is (= 401 status))))))

(test http-unknown-graph-404
  "An unknown graph name yields 404 over HTTP."
  (with-http-rest ()
    (multiple-value-bind (j status)
        (http-json "/graph/noSuchGraph" :parameters (auth-params))
      (declare (ignore j))
      (is (= 404 status)))))

(test rest-vertex-redirects-a-moved-id
  "GET /graph/:g/vertex/:id returns 301 with Location when moved."
  (with-test-graph (g)
    (let* ((a (with-transaction () (make-g-person :name "A")))
           (b (with-transaction () (make-g-person :name "B")))
           (e (with-transaction () (make-g-knows :from a :to b)))
           (old-id (string-id a))
           (old-uuid (id a))
           (method (defmethod graph-db:resolve-moved-node
                       ((graph (eql g)) id)
                     (if (equalp id old-uuid)
                         e
                         (call-next-method)))))
      (with-transaction () (mark-deleted a))
      (unwind-protect
           (with-http-rest ()
             (multiple-value-bind (body status headers)
                 (drakma:http-request
                  (http-url (graph-path (format nil "/vertex/~A" old-id)))
                  :parameters (auth-params)
                  :redirect nil)
               (declare (ignore body))
               (is (= 301 status))
               (let ((loc (cdr (assoc :location headers))))
                 (is (stringp loc))
                 (is (search (format nil "/edge/~A" (string-id e)) loc))
                 ;; The redirect can be followed: the moved node answers.
                 (multiple-value-bind (body2 status2)
                     (drakma:http-request (http-url loc)
                                          :parameters (auth-params))
                   (declare (ignore body2))
                   (is (= 200 status2))))))
        (remove-method #'graph-db:resolve-moved-node method)))))

;;; --- GH #10012: the listener's port and its connections ------------------

(defun %http-hello (env)
  (declare (ignore env))
  '(200 (:content-type "text/plain") ("hello")))

(defun %http-count (env)
  "An app that reads the whole body, if there is one, and answers its length."
  (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8)))
        (count 0))
    (when (or (getf env :content-length)
              (gethash "transfer-encoding" (getf env :headers)))
      (loop for n = (read-sequence buffer (getf env :raw-body))
            while (plusp n)
            do (incf count n)))
    (list 200 '(:content-type "text/plain") (list (format nil "~D" count)))))

(defun %http-serve (app &key (port 0) (address "127.0.0.1") (idle-limit 20))
  "A listener for APP, which ends a connection idle for IDLE-LIMIT seconds."
  (let ((hunchentoot:*default-connection-timeout* idle-limit))
    (graph-db::start-http-listener app :port port :address address
                                       :silent t)))

(defmacro with-listener ((var port &rest arguments) &body body)
  "BODY with a listener in VAR, made by %HTTP-SERVE of ARGUMENTS, and its
port in PORT."
  `(let* ((,var (%http-serve ,@arguments))
          (,port (hunchentoot:acceptor-port ,var)))
     (declare (ignorable ,port))
     (unwind-protect (progn ,@body)
       (graph-db::stop-http-listener ,var))))

(defun %http-connect (port &optional (address "127.0.0.1"))
  (usocket:socket-connect address port :element-type '(unsigned-byte 8)))

(defmacro with-http-client ((var port) &body body)
  `(let ((,var (%http-connect ,port)))
     (unwind-protect (progn ,@body)
       (ignore-errors (usocket:socket-close ,var)))))

(defun %http-lines (&rest lines)
  "LINES, each with its end, and the empty one that ends a head."
  (let ((end (coerce '(#\Return #\Newline) 'string)))
    (with-output-to-string (out)
      (dolist (line (append lines '("")))
        (write-string line out)
        (write-string end out)))))

(defun %http-send (socket &rest parts)
  "Send PARTS, strings or numbers of octets, down SOCKET."
  (let ((stream (usocket:socket-stream socket)))
    (dolist (part parts)
      (write-sequence (if (integerp part)
                          (make-array part :element-type '(unsigned-byte 8)
                                           :initial-element 32)
                          (map '(vector (unsigned-byte 8)) #'char-code part))
                      stream))
    (finish-output stream)))

(defun %http-until-closed (socket seconds)
  "What SOCKET gets within SECONDS, a string, and true when the far end
closed it by then, or reset it."
  (let ((end (+ (get-internal-real-time)
                (* seconds internal-time-units-per-second)))
        (text (make-string-output-stream)))
    (flet ((next ()
             ;; CCL's wait may end early.
             (loop for left = (/ (- end (get-internal-real-time))
                                 internal-time-units-per-second)
                   while (plusp left)
                   when (graph-db::wait-for-socket socket left)
                     return (read-byte (usocket:socket-stream socket) nil)
                   finally (return :late))))
      (loop for octet = (handler-case (next) (error () nil))
            while (integerp octet)
            do (write-char (code-char octet) text)
            finally (return (values (get-output-stream-string text)
                                    (null octet)))))))

(defun %http-status (text)
  "The status in TEXT, an answer, or NIL."
  (when (eql 0 (search "HTTP/1." text))
    (parse-integer text :start 9 :end 12)))

(defun %http-body (text)
  (let ((end (search (coerce '(#\Return #\Newline #\Return #\Newline) 'string)
                     text)))
    (when end (subseq text (+ end 4)))))

(defun %http-get (port &optional (address "127.0.0.1"))
  "The body of a GET of PORT, on a connection of its own."
  (let ((socket (%http-connect port address)))
    (unwind-protect
         (progn
           (%http-send socket (%http-lines "GET / HTTP/1.0"))
           (%http-body (%http-until-closed socket 10)))
      (usocket:socket-close socket))))

(defun %http-worker-p (socket)
  "True while the server has a thread for the client SOCKET."
  (let ((name (format nil "hunchentoot-worker-127.0.0.1:~D"
                      (usocket:get-local-port socket))))
    (find name (bt:all-threads) :key #'bt:thread-name :test #'equal)))

(test a-taken-port-is-refused-to-a-server
  "By any program's listener and by another server of ours, which goes on."
  (dolist (address '("127.0.0.1" "0.0.0.0"))
    (dolist (options '(() (:reuse-address t)))
      (let ((holder (apply #'usocket:socket-listen address 0 options)))
        (unwind-protect
             (signals usocket:address-in-use-error
               (graph-db::stop-http-listener
                (%http-serve '%http-hello :address address
                             :port (usocket:get-local-port holder))))
          (usocket:socket-close holder))))
    (with-listener (first port '%http-hello :address address)
      (signals usocket:address-in-use-error
        (graph-db::stop-http-listener
         (%http-serve '%http-count :address address :port port)))
      (is (equal "hello" (%http-get port))))))

#+sbcl
(defun %listen-on-any (port family &optional alone-p)
  "A listener on PORT of every address, for :IPV4, :IPV6 or :BOTH, or NIL
where the host has no IPv6.  ALONE-P asks Windows for the port alone."
  (declare (ignorable alone-p))
  (let ((socket (make-instance (if (eq family :ipv4)
                                   'sb-bsd-sockets:inet-socket
                                   'sb-bsd-sockets:inet6-socket)
                               :type :stream :protocol :tcp)))
    (handler-case
        (progn
          #+win32
          (when alone-p
            (graph-db::%setsockopt-int
             (sb-bsd-sockets:socket-file-descriptor socket)
             graph-db::+sol-socket+ graph-db::+so-exclusiveaddruse+ 1))
          (unless (eq family :ipv4)
            ;; IPPROTO_IPV6, and IPV6_V6ONLY.
            (graph-db::%setsockopt-int
             (sb-bsd-sockets:socket-file-descriptor socket)
             41 #+win32 27 #-win32 26 (if (eq family :both) 0 1)))
          (sb-bsd-sockets:socket-bind
           socket
           (make-array (if (eq family :ipv4) 4 16) :initial-element 0) port)
          (sb-bsd-sockets:socket-listen socket 5)
          socket)
      (error (e)
        (sb-bsd-sockets:socket-close socket)
        (if (eq family :ipv4) (error e) nil)))))

#+(and sbcl (not darwin))
(test a-port-taken-on-every-address-is-refused-to-a-server
  "One on a single address would take that program's connections.  macOS
allows that."
  (loop for (family alone-p . addresses)
          in '((:ipv4 nil "127.0.0.1" "0.0.0.0")
               (:ipv6 nil "::1" "::")
               (:both nil "127.0.0.1" "0.0.0.0" "::1")
               #+win32 (:ipv4 t "127.0.0.1")
               #+win32 (:both t "127.0.0.1" "::1"))
        for holder = (%listen-on-any 0 family alone-p)
        when holder
          do (flet ((start (address port)
                      (graph-db::stop-http-listener
                       (%http-serve '%http-hello :address address
                                                 :port port))))
               (let ((port (nth-value
                            1 (sb-bsd-sockets:socket-name holder))))
                 (unwind-protect
                      (dolist (address addresses)
                        (signals usocket:address-in-use-error
                          (start address port)))
                   (sb-bsd-sockets:socket-close holder))
                 ;; Nothing of the refusals, or of a start, stays behind.
                 (dotimes (i 2)
                   (finishes (start (first addresses) port))))))
  ;; And one of ours on every address.
  (with-listener (server port '%http-hello :address "0.0.0.0")
    (signals usocket:address-in-use-error
      (graph-db::stop-http-listener
       (%http-serve '%http-hello :address "127.0.0.1" :port port)))
    (is (equal "hello" (%http-get port)))))

#+sbcl
(defun %http-get-ipv6 (port)
  "The body of a GET of PORT on ::1, or NIL.  USOCKET cannot connect there on
Windows."
  (let ((socket (make-instance 'sb-bsd-sockets:inet6-socket
                               :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-connect
            socket (usocket:ipv6-host-to-vector "::1") port)
           (let ((client (usocket::make-stream-socket
                          :socket socket
                          :stream (sb-bsd-sockets:socket-make-stream
                                   socket :input t :output t :buffering :full
                                          :element-type '(unsigned-byte 8)))))
             (%http-send client (%http-lines "GET / HTTP/1.0"))
             (%http-body (%http-until-closed client 10))))
      (sb-bsd-sockets:socket-close socket))))

#+sbcl
(defun %ipv6-p ()
  "True when this host has an address ::1."
  (handler-case
      (let ((socket (make-instance 'sb-bsd-sockets:inet6-socket
                                   :type :stream :protocol :tcp)))
        (unwind-protect
             (progn (sb-bsd-sockets:socket-bind
                     socket (usocket:ipv6-host-to-vector "::1") 0)
                    t)
          (sb-bsd-sockets:socket-close socket)))
    (error () nil)))

#+sbcl
(test a-server-on-an-ipv6-address
  "Listens there and nowhere else, and stops.  On Windows USOCKET does not
find ::1 and listens on every IPv4 address instead."
  (if (not (%ipv6-p))
      (skip "This host has no ::1.")
      (with-listener (first port '%http-hello :address "::1")
        (is (equal "hello" (%http-get-ipv6 port)))
        (is-false (%rest-port-accepts-p port))
        (signals usocket:address-in-use-error
          (graph-db::stop-http-listener
           (%http-serve '%http-count :address "::1" :port port)))
        (is (equal "hello" (%http-get-ipv6 port)))))
  (when (%ipv6-p)
    ;; Stopped at once after a request, and on every address.
    (loop repeat 10
          do (dolist (address '("::1" "::"))
               (with-listener (server port '%http-hello :address address)
                 (is (equal "hello" (%http-get-ipv6 port))))))))

#+win32
(test a-servers-port-is-not-shared
  "With a program that asks to share it: that one is refused, or gets none of
the connections."
  (flet ((program (address port)
           (usocket:socket-listen address port :reuse-address t)))
    (with-listener (server port '%http-hello)
      (signals error (usocket:socket-close (program "127.0.0.1" port)))
      ;; Windows lets this one listen beside a single address.
      (let ((other (ignore-errors (program "0.0.0.0" port))))
        (unwind-protect
             (loop repeat 5
                   do (is (equal "hello" (%http-get port))))
          (when other (usocket:socket-close other)))))
    (with-listener (server port '%http-hello :address "0.0.0.0")
      (dolist (address '("127.0.0.1" "0.0.0.0"))
        (signals error (usocket:socket-close (program address port))))
      (is (equal "hello" (%http-get port))))))

(test a-server-on-a-named-address
  "And with no address, on every one."
  (dolist (address '("localhost" nil #(127 0 0 1)))
    (with-listener (server port '%http-hello :address address)
      (is (equal "hello" (%http-get port "127.0.0.1"))))))

(test a-stopped-servers-port-is-free
  "At once, with a connection that said nothing and one between requests."
  (let* ((server (%http-serve '%http-hello))
         (port (hunchentoot:acceptor-port server)))
    (with-http-client (silent port)
      (with-http-client (kept port)
        (%http-send kept (%http-lines "GET / HTTP/1.1" "Host: x"))
        (is-true (graph-db::wait-for-socket kept 10))
        (let ((start (get-internal-real-time)))
          (graph-db::stop-http-listener server)
          (is (> (* 5 internal-time-units-per-second)
                 (- (get-internal-real-time) start))))
        (with-listener (next port '%http-hello :port port)
          (is (equal "hello" (%http-get port))))))))

(test an-idle-connection-is-ended
  "At the limit, and its thread with it."
  (with-listener (server port '%http-count :idle-limit 1)
    (flet ((ended-p (&rest parts)
             (with-http-client (client port)
               (apply #'%http-send client parts)
               (is-true (%rest-wait-until
                         (lambda () (%http-worker-p client))))
               (multiple-value-bind (text closed-p)
                   (%http-until-closed client 5)
                 (is-true closed-p "still open after ~S" parts)
                 (is-true (%rest-wait-until
                           (lambda () (not (%http-worker-p client)))))
                 (%http-status text)))))
      (is (null (ended-p)))
      (is (null (ended-p "GET / HT")))
      ;; An idle keep-alive, after its answer.
      (is (eql 200 (ended-p (%http-lines "GET / HTTP/1.1" "Host: x"))))
      ;; Half a body, and one in chunks, which Hunchentoot reads past.
      (is (eql 500 (ended-p (%http-lines "POST / HTTP/1.1" "Host: x"
                                         "Content-Length: 1000")
                            500)))
      (is (eql 500 (ended-p (%http-lines "POST / HTTP/1.1" "Host: x"
                                         "Transfer-Encoding: chunked")
                            "2"))))))

(test a-slow-request-is-answered
  "The limit is for each wait, not for a whole request, nor for its handler."
  ;; HTTP/1.0: an answer that is not in chunks, and the end of it closes.
  (let ((head (%http-lines "GET / HTTP/1.0" "Host: x")))
    (with-listener (server port '%http-count :idle-limit 1)
      (with-http-client (client port)
        (sleep 0.5)
        (%http-send client head)
        (is (equal "0" (%http-body (%http-until-closed client 5)))))
      (with-http-client (client port)
        (loop for (start end) in '((0 3) (3 20) (20 nil))
              do (%http-send client (subseq head start end))
                 (sleep 0.5))
        (is (equal "0" (%http-body (%http-until-closed client 5)))))
      (with-http-client (client port)
        (%http-send client (%http-lines "POST / HTTP/1.0"
                                        "Content-Length: 200000"))
        (loop repeat 10
              do (sleep 0.3)
                 (%http-send client 20000))
        (is (equal "200000" (%http-body (%http-until-closed client 5))))))
    (with-listener (server port (lambda (env) (sleep 2) (%http-hello env))
                           :idle-limit 1)
      (is (equal "hello" (%http-get port))))))

(defun %http-refuse (env)
  "An app that reads nothing of a body and answers 413."
  (declare (ignore env))
  '(413 (:content-type "text/plain") ("too large")))

(test a-refusal-arrives
  "At a client that sends its whole body before it reads.  Windows would
throw the answer away."
  #-win32 (skip "A reset while it sends is accepted here (#309, #446).")
  #+win32
  (with-listener (server port '%http-refuse)
    (dolist (size '(65537 200000 2000000))
      (loop repeat 10
            do (with-http-client (client port)
                 (%http-send client (%http-lines
                                     "POST / HTTP/1.0"
                                     (format nil "Content-Length: ~D" size))
                             size)
                 (is (eql 413 (%http-status (%http-until-closed client 5)))
                     "~D octets" size))))))

(test an-answer-ends-at-once
  "The server does not wait for a client that has nothing more to send."
  (with-listener (server port '%http-hello)
    (is (> internal-time-units-per-second
           (loop repeat 5
                 minimize (let ((start (get-internal-real-time)))
                            (%http-get port)
                            (- (get-internal-real-time) start)))))))

(test a-server-stops-at-once
  "After a request too.  Windows takes 2 s to say that a connection is
refused."
  (let ((start (get-internal-real-time)))
    (loop repeat 5
          do (with-listener (server port '%http-hello)
               (%http-get port)))
    (is (> (* 5 internal-time-units-per-second)
           (- (get-internal-real-time) start)))))

(test a-lost-connection-is-an-error
  "To an app that reads the body: not the end of it."
  #+ecl
  (skip "The read of the lost connection seldom returns here.")
  #-ecl
  (let ((seen nil))
    (flet ((app (env)
             (lambda (responder)
               (funcall (funcall responder '(200 (:content-type "text/plain")))
                        "first")
               (setf seen (handler-case
                              (loop with buffer
                                      = (make-array
                                         100 :element-type '(unsigned-byte 8))
                                    for n = (read-sequence
                                             buffer (getf env :raw-body))
                                    while (plusp n)
                                    sum n)
                            (error () :lost))))))
      (with-listener (server port #'app)
        (with-http-client (client port)
          (%http-send client (%http-lines "POST / HTTP/1.0"
                                          "Content-Length: 1000")
                      500)
          (is-true (graph-db::wait-for-socket client 10)))
        ;; Closed with an answer unread, that is a reset.
        (is-true (%rest-wait-until (lambda () seen)))
        (is (eq :lost seen))))))

#+win32
(test a-timed-streams-operations
  "Each, over a pair of sockets."
  (let* ((listener (graph-db::listen-on-port 0))
         (client (%http-connect (usocket:get-local-port listener)))
         (server (usocket:socket-accept listener
                                        :element-type '(unsigned-byte 8)))
         (stream (make-instance 'graph-db::%timed-stream
                                :socket-stream (usocket:socket-stream server)
                                :seconds 0.2))
         (octets (make-array 6 :initial-element 0))
         (many (make-array 40000 :element-type '(unsigned-byte 8))))
    (unwind-protect
         (progn
           (is-false (listen stream))
           (is-false (eql :late (handler-case (sb-ext:with-timeout 0.5
                                                (listen stream))
                                  (sb-ext:timeout () :late))))
           (signals sb-sys:io-timeout (read-byte stream))
           (%http-send client "abcdefg")
           (is-true (%rest-wait-until (lambda () (listen stream))))
           (is (eql 97 (read-byte stream)))
           (is-true (listen stream))
           (is (eql 5 (read-sequence octets stream :start 2 :end 5)))
           (is (equalp #(0 0 98 99 100 0) octets))
           (is (eql 3 (handler-case (read-sequence octets stream :end 3)
                        (sb-sys:io-timeout () :late))))
           (is (equalp #(101 102 103 99 100 0) octets))
           ;; More than it holds at a time.
           (%http-send client 40000)
           (is (eql 40000 (read-sequence many stream)))
           (write-byte 65 stream)
           (write-sequence #(1 66 67 1) stream :start 1 :end 3)
           (force-output stream)
           (write-byte 68 stream)
           (finish-output stream)
           (usocket:socket-shutdown client :output)
           (is (null (read-byte stream nil)))
           (is-false (listen stream))
           (close stream)
           (is-true (close stream))
           (is-false (open-stream-p (usocket:socket-stream server)))
           (is (equal "ABCD" (%http-until-closed client 5))))
      (dolist (socket (list client server listener))
        (usocket:socket-close socket)))))

#+win32
(test a-client-that-never-stops
  "Sending, though it was refused, is cut off, and its thread ends."
  (with-listener (server port '%http-refuse)
    (with-http-client (client port)
      (%http-send client (%http-lines "POST / HTTP/1.0"
                                      "Content-Length: 1000000000000"))
      (let ((start (get-internal-real-time)))
        (signals error
          (loop while (> (* 10 internal-time-units-per-second)
                         (- (get-internal-real-time) start))
                do (%http-send client 100000)))
        (is (> (* 5 internal-time-units-per-second)
               (- (get-internal-real-time) start))))
      (is-true (%rest-wait-until
                (lambda () (not (%http-worker-p client))))))))

(test a-full-server-says-so
  "One connection too many gets a 503.  Hunchentoot sends it before it reads
the request, or sets up anything else."
  (with-listener (server port '%http-hello)
    (let ((taskmaster (hunchentoot::acceptor-taskmaster server)))
      (setf (slot-value taskmaster 'hunchentoot::max-thread-count) 1
            (slot-value taskmaster 'hunchentoot::max-accept-count) 2)
      (with-http-client (first port)
        (is-true (%rest-wait-until (lambda () (%http-worker-p first))))
        (loop repeat 10
              do (with-http-client (second port)
                   ;; Closed unread, it takes the answer with it (#446).
                   #-darwin
                   (%http-send second (%http-lines "GET / HTTP/1.0"))
                   (sleep 0.05)
                   (is (eql 503 (%http-status
                                 (%http-until-closed second 5))))))))))

#+win32
(test a-full-server-waits-for-few-of-those-it-refuses
  "Each wait has a thread, for *LINGER-SECONDS*: silent clients could have
any number of them (GH #10089).  The others are closed at once."
  (let ((limit graph-db::*linger-limit*))
    (with-listener (server port '%http-hello)
      (let ((taskmaster (hunchentoot::acceptor-taskmaster server))
            (clients '()))
        (setf (slot-value taskmaster 'hunchentoot::max-thread-count) 1
              (slot-value taskmaster 'hunchentoot::max-accept-count) 2
              ;; Set, not bound: the server's threads see the global value.
              graph-db::*linger-limit* 2)
        (unwind-protect
             (flet ((waiting () (count-if #'%http-worker-p (butlast clients))))
               ;; The first, the last of the list, is served.
               (push (%http-connect port) clients)
               (is-true (%rest-wait-until
                         (lambda () (%http-worker-p (first clients)))))
               (loop repeat 8 do (push (%http-connect port) clients))
               (is-true (%rest-wait-until (lambda () (<= (waiting) 2)) 1))
               ;; Not none: those two are waited for.
               (is (= 2 (waiting)))
               (is-true (%rest-wait-until (lambda () (zerop (waiting))) 5))
               (is (zerop graph-db::*lingering*)))
          (setf graph-db::*linger-limit* limit)
          (dolist (client clients)
            (ignore-errors (usocket:socket-close client))))))))

(defun %call-with-server-output (function)
  "Call FUNCTION; return what any thread wrote to the error output, and what
it logged, by then."
  (let* ((text (make-string-output-stream))
         (errors *error-output*)
         (root log4cl:*root-logger*)
         (appender (make-instance 'log4cl:fixed-stream-appender
                                  :stream text
                                  :layout (make-instance
                                           'log4cl:simple-layout))))
    (log4cl:add-appender root appender)
    ;; Set, not bound: the server's threads see the global value.
    (setf *error-output* text)
    (unwind-protect (funcall function)
      (setf *error-output* errors)
      (log4cl:remove-appender root appender))
    (get-output-stream-string text)))

(test rest-login-that-cannot-be-checked
  "Answers 500: the server cannot tell, so it neither lets in nor refuses.
What it says of that has neither the password nor the hash."
  (let ((*http-test-port* (free-tcp-port))
        (openssl graph-db::*openssl-bin*)
        (file graph-db::*rest-passwd-file*))
    (with-temp-directory (dir)
      (with-open-file (s (merge-pathnames "rpasswd" dir) :direction :output)
        (write-line "alice:$apr1$saltsalt$64vPg1.FPS6FtcYJ7Ti1V." s))
      (setf graph-db::*rest-passwd-file* (merge-pathnames "rpasswd" dir))
      (unwind-protect
           (flet ((status (password)
                    (nth-value 1 (drakma:http-request
                                  (http-url "/graph/none")
                                  :parameters
                                  `(("username" . "alice")
                                    ("password" . ,password)))))
                  (says (text)
                    (dolist (secret '("s3cret" "64vPg1" "QUERY-STRING"))
                      (is-false (search secret text)))))
             (graph-db:start-rest *http-test-port*)
             (dolist (openssl '("no-such-program"
                                ("sh" "-c" "exec no-such-program")
                                ("sh" "-c" "echo no good >&2; exit 3")))
               (setf graph-db::*openssl-bin* openssl)
               (let ((text (%call-with-server-output
                            (lambda ()
                              (is (eql 500 (status "s3cret")))
                              (is (eql 500 (status "wrong")))))))
                 (says text)
                 (is-true (search "*OPENSSL-BIN*" text))))
             (setf graph-db::*openssl-bin* openssl)
             (is (eql 401 (status "wrong")))
             ;; Nor is a password file that is not there a wrong password.
             (setf graph-db::*rest-passwd-file* (merge-pathnames "none" dir))
             (says (%call-with-server-output
                    (lambda () (is (eql 500 (status "s3cret")))))))
        (graph-db:stop-rest)
        (setf graph-db::*openssl-bin* openssl
              graph-db::*rest-passwd-file* file)))))

;;; --- GH #10088: what is said of a failed request -------------------------

(defparameter *secret-password* "s3c\"r\\et %"
  "Printed otherwise by ~S, and sent otherwise in an address.")

(def-rest-procedure :fail-saying (password)
  (error "A procedure that says ~A and ~S" password password))

(defun %says-secret-p (text)
  "True when TEXT has *SECRET-PASSWORD* in any form: each begins alike."
  (search "s3c" text))

(test a-failed-request-is-reported-without-its-password
  "Neither the error output nor the log has it.  They do have what failed:
the method, the path, the error and the functions that ran."
  (with-test-graph (g)
    (declare (ignore g))
    (with-http-rest (:pass *secret-password*)
      (flet ((said (procedure)
               (%call-with-server-output
                (lambda ()
                  (is (eql 500 (nth-value
                                1 (http-json
                                   (graph-path procedure) :method :post
                                   :parameters
                                   `(("username" . "u")
                                     ("password" . ,*secret-password*)
                                     ("reason" . "why"))))))))))
        (let ((text (said "/procedure/failOnPurpose")))
          (is-false (%says-secret-p text) "~A" text)
          (is-true (search "failing on purpose for a test: why" text))
          (is-true (search "POST" text))
          (is-true (search (graph-path "/procedure/failOnPurpose") text))
          #+sbcl (is-true (search "CALL-REST-PROCEDURE" text)))
        ;; An error that quotes it.
        (let ((text (said "/procedure/failSaying")))
          (is-false (%says-secret-p text) "~A" text)
          (is-true (search "A procedure that says " text)))))))

(test a-password-that-is-no-text-hides-nothing-else
  "A request may lack one, or have a number there or an empty string."
  (let ((graph-db::*request-secrets* (list nil "" 7 "s3c")))
    (is (equal "7 of ***" (graph-db::%without-secrets "7 of s3c")))))

(test an-app-that-signals-is-reported-without-the-query
  "START-GUI's too, whose app has no login.  What a request's address
carries after its path is left out whole."
  (flet ((app (env)
           (error "GH #10088: failing on purpose for ~A"
                  (getf env :request-method))))
    (with-listener (server port #'app)
      (let ((text (%call-with-server-output
                   (lambda ()
                     (with-http-client (client port)
                       (%http-send client
                                   (%http-lines
                                    "GET /some/path?password=s3cret HTTP/1.0"))
                       (is (eql 500 (%http-status
                                     (%http-until-closed client 5)))))))))
        (is-false (%says-secret-p text) "~A" text)
        (is-true (search "/some/path" text))
        (is-true (search "failing on purpose for GET" text))))))

(define-condition %unprintable-error (error) ()
  (:report (lambda (condition stream)
             (declare (ignore condition stream))
             (error "This error cannot be printed."))))

(test an-error-that-cannot-be-printed-is-reported-by-its-type
  (let ((text (%call-with-server-output
               (lambda ()
                 (with-listener (server port (lambda (env)
                                               (declare (ignore env))
                                               (error '%unprintable-error)))
                   (is (equal "Internal Server Error" (%http-get port))))))))
    (is-true (search "%UNPRINTABLE-ERROR" text))))

(test a-failure-with-debug-goes-on-to-the-debugger
  "Which a developer asks for with DEBUG.  It is logged as well."
  (let ((app (graph-db::%reporting-failures
              (lambda (env) (declare (ignore env)) (error "for the debugger"))
              t))
        (text nil))
    (setf text (%call-with-server-output
                (lambda ()
                  (signals error (funcall app '(:path-info "/debugged"))))))
    (is-true (search "/debugged" text))
    (is-true (search "for the debugger" text))))

;;; --- GH #10106: a request that is no ERROR when it fails ------------------

(defun %endless (n)
  (1+ (%endless (1+ n))))

(test a-request-that-overflows-the-stack-answers-500
  "And is logged, and the server goes on.  The debugger ended the process,
or held the request for good."
  #+ecl (skip "ECL does not survive this (#495).")
  #-ecl
  (flet ((app (env)
           (if (equal "/" (getf env :path-info))
               (%http-hello env)
               (%endless 0))))
    (with-listener (server port #'app)
      (let ((text (%call-with-server-output
                   (lambda ()
                     (loop repeat 3
                           do (with-http-client (client port)
                                (%http-send client (%http-lines
                                                    "GET /deep HTTP/1.0"))
                                (is (eql 500 (%http-status
                                              (%http-until-closed
                                               client 20))))))))))
        (is-true (search "/deep" text))
        (is (equal "hello" (%http-get port)))))))

(test deeply-nested-json-is-no-end-of-a-server
  "Nobody has to log in to send it."
  #+ecl (skip "ECL does not survive this (#495).")
  #-ecl
  (with-http-rest ()
    (flet ((nested (n)
             (concatenate 'string
                          (make-string n :initial-element #\[)
                          (make-string n :initial-element #\]))))
      (let ((status nil))
        (%call-with-server-output
         (lambda ()
           (setf status (nth-value
                         1 (http-json "/graph/none/query" :method :post
                                      :content (nested 200000))))))
        (is (eql 500 status)))
      (is (eql 401 (nth-value 1 (http-json "/graph/none")))))))
