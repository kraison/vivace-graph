;;;; Serving a clack app over HTTP: the listener START-REST and
;;;; START-GUI share (GH #614).

(in-package :graph-db)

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
          (make-instance 'clack.handler.hunchentoot::clack-acceptor
                         :app (lack:builder :backtrace app)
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
