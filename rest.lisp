(in-package :graph-db)

(defvar *rest-port* 8080)
(defvar *rest-app* nil)
(defvar *clack-app* nil)
(defvar *rest-procedures*
  #+sbcl (make-hash-table :synchronized t :test 'equalp)
  #+lispworks (make-hash-table :single-thread nil :test 'equalp)
  #+ccl (make-hash-table :shared t :test 'equalp)
  #+ecl (make-hash-table :test 'equalp
                          #+graph-db-ecl-sync-hash :synchronized
                          #+graph-db-ecl-sync-hash t))
(defvar *rest-passwd-file* "rpasswd")
(defvar *htpasswd-bin* #-win32 "/usr/bin/htpasswd" #+win32 "htpasswd"
  "The program that writes *REST-PASSWD-FILE*: its name or path, or a list
of one and the first arguments it always gets.")
(defvar *openssl-bin* "openssl"
  "The program that checks a password, in the same form.")

;;; ---------------------------------------------------------------------------
;;; Named parameterized queries (#44).
;;;
;;; DEF-QUERY registers a server-authored, read-only graph query as a REST
;;; endpoint (POST /graph/:graph/query/<name>).  The server author owns the query
;;; shape and its safety bounds; the client supplies only typed, named
;;; parameters.  Each query runs through SELECT with safe defaults -- read-only
;;; (:effects nil), a single MVCC snapshot, a result limit, an inference budget,
;;; and a wall-clock timeout -- which the author may override per query.
;;; ---------------------------------------------------------------------------

(defvar *rest-queries*
  #+sbcl (make-hash-table :synchronized t :test 'equalp)
  #+lispworks (make-hash-table :single-thread nil :test 'equalp)
  #+ccl (make-hash-table :shared t :test 'equalp)
  #+ecl (make-hash-table :test 'equalp
                          #+graph-db-ecl-sync-hash :synchronized
                          #+graph-db-ecl-sync-hash t))

(defun coerce-query-param (raw type field)
  "Validate/convert request value RAW to TYPE (:string :integer :number :boolean
:keyword), signaling QUERY-PARAM-ERROR on a missing or malformed value.  FIELD is
the client-facing parameter name, used in error messages."
  (when (null raw)
    (error 'query-param-error
           :reason (format nil "missing required parameter '~A'" field)))
  (flet ((bad ()
           (error 'query-param-error
                  :reason (format nil "parameter '~A' is not a valid ~(~A~)"
                                  field type))))
    (ecase type
      (:string  (if (stringp raw) raw (princ-to-string raw)))
      (:integer (typecase raw
                  (integer raw)
                  (string (or (ignore-errors (parse-integer raw)) (bad)))
                  (t (bad))))
      (:number  (typecase raw
                  (number raw)
                  (string (let ((v (ignore-errors
                                     (let ((*read-eval* nil)) (read-from-string raw)))))
                            (if (numberp v) v (bad))))
                  (t (bad))))
      (:boolean (cond ((member raw '("true" "t" t) :test #'equalp) t)
                      ((member raw '("false" "f" "nil") :test #'equalp) nil)
                      ((null raw) nil)
                      (t (bad))))
      (:keyword (typecase raw
                  (string (intern (string-upcase raw) :keyword))
                  (symbol raw)
                  (t (bad)))))))

(defun coerce-query-params (specs req-params)
  "Build the *QUERY-PARAMS* alist for parameter SPECS ((?var type)...) from the
request alist REQ-PARAMS, coercing each value to its declared type."
  (mapcar (lambda (spec)
            (destructuring-bind (var type) spec
              (cons (%query-var-key var)
                    (coerce-query-param (get-param req-params (%query-var-field var))
                                        type (%query-var-field var)))))
          specs))

(defun query-format (params)
  "The requested response format: :NDJSON when the \"format\" parameter is
\"ndjson\" (newline-delimited JSON, one object per line), else :JSON (an array)."
  (if (string-equal "ndjson" (or (get-param params "format") ""))
      :ndjson
      :json))

(defun %set-ndjson-content-type ()
  "Mark NINGLE:*RESPONSE* as newline-delimited JSON (GH #322).  Both
/query and DEF-QUERY's route call this once their query has produced
its text, so an error body is never labelled ndjson."
  (setf (lack.response:response-headers ningle:*response*)
        (list* :content-type "application/x-ndjson"
               (lack.response:response-headers ningle:*response*))))

(defun register-query (name fn)
  "Register query handler FN under NAME (both its symbol name and camelCase)."
  (setf (gethash (string name) *rest-queries*) fn)
  (setf (gethash (json:lisp-to-camel-case (string name)) *rest-queries*) fn)
  name)

;;; ---------------------------------------------------------------------------
;;; REST users: an htpasswd file, written by htpasswd and checked with
;;; `openssl passwd`.  Both run from argument lists, with the password on
;;; stdin, never through /bin/sh (GH #461).
;;; ---------------------------------------------------------------------------

(defun %one-line-string-p (string)
  "True when STRING is a string that can travel as one line on a child's
stdin and sit in one line of an htpasswd file: no newline, carriage
return or NUL, each of which would split or cut it on the way."
  (and (stringp string)
       (notany (lambda (c)
                 (member c (list #\Newline #\Return (code-char 0))))
               string)))

(defun %call-with-command (function setting arguments)
  "Call FUNCTION with the command, a list of strings, of the program in
SETTING, *HTPASSWD-BIN* or *OPENSSL-BIN*, and ARGUMENTS.  An error that it
cannot be started names both."
  (let ((program (uiop:ensure-list (symbol-value setting))))
    (handler-bind
        ((error (lambda (e)
                  (unless (typep e 'uiop:subprocess-error)
                    (error "Cannot run ~A, the program in ~S: ~A"
                           (first program) setting e)))))
      (funcall function (append program arguments)))))

(defun %program-failed (setting reason said)
  "Signal that the program in SETTING did REASON, with what it SAID."
  (error "~A, the program in ~S, ~A: ~A"
         (first (uiop:ensure-list (symbol-value setting))) setting reason said))

(defun %run-with-secret (setting arguments secret)
  "Run the program in SETTING (%CALL-WITH-COMMAND) with ARGUMENTS, and
SECRET and a newline on its stdin; return (values STDOUT STDERR
EXIT-CODE).  No shell reads the command, so nothing in it is interpreted,
and SECRET goes by pipe: not on a command line, where ps shows it, nor
through the temporary file UIOP:RUN-PROGRAM spools a stream input to
on most Lisps.  The outputs are read once stdin is closed, which suits
the short replies of htpasswd and openssl, not a chatty program.  Signals
an error when the program is content with less than all of SECRET."
  (let ((process (%call-with-command
                  (lambda (command)
                    (uiop:launch-program command :input :stream
                                                 :output :stream
                                                 :error-output :stream))
                  setting arguments)))
    (unwind-protect
         (let ((in (uiop:process-info-input process))
               (unsent nil))
           ;; A program that ends before it has read SECRET says why by its
           ;; exit code and its output.
           (handler-case (progn (write-string secret in)
                                (terpri in)
                                (finish-output in))
             (stream-error (e) (setf unsent e)))
           ;; ECL hands back ONE two-way stream for both directions, and
           ;; CLOSE on a two-way stream closes neither component, so the
           ;; child never saw EOF and `openssl passwd -stdin` never
           ;; answered (GH #497).  Close the half that is its stdin.
           (close (if (typep in 'two-way-stream)
                      (two-way-stream-output-stream in)
                      in)
                  :abort (and unsent t))
           (multiple-value-prog1
               (values (uiop:slurp-stream-string
                        (uiop:process-info-output process))
                       ;; No separate stderr stream on ECL: NIL here.
                       (let ((err (uiop:process-info-error-output process)))
                         (if err (uiop:slurp-stream-string err) ""))
                       (uiop:wait-process process))
             (when (and unsent (eql 0 (uiop:wait-process process)))
               (%program-failed setting "did not read all of its input"
                                unsent))))
      (uiop:close-streams process))))

(defun %constant-time-string= (a b)
  "STRING= on A and B that reads every character of two equal-length
strings rather than stopping at the first difference, so the time a
refused login takes does not say how much of the stored hash the
attempt matched.  Unequal lengths return at once: a hash's length is
public."
  (and (= (length a) (length b))
       (let ((acc 0))
         (dotimes (i (length a) (zerop acc))
           (setf acc (logior acc (logxor (char-code (char a i))
                                         (char-code (char b i)))))))))

(defun %rest-passwd-path ()
  "*REST-PASSWD-FILE* as the native namestring htpasswd is handed,
merged with *DEFAULT-PATHNAME-DEFAULTS* as AUTH-REST-USER's OPEN
merges it, so the child writes the file this image reads."
  (uiop:native-namestring (merge-pathnames *rest-passwd-file*)))

(defun add-rest-user (username password)
  "Add USERNAME with PASSWORD to *REST-PASSWD-FILE*, creating the file if
it is absent, with `htpasswd -i` (Apache httpd 2.4), which reads the
password from stdin.  Signals an error, before running anything, for a
USERNAME that is empty or holds a colon or a line break, or a PASSWORD
with a line break (%ONE-LINE-STRING-P): either would corrupt the file
or be cut short.  Signals an error if htpasswd fails; otherwise returns
its (values STDOUT STDERR EXIT-CODE)."
  (unless (and (%one-line-string-p username)
               (plusp (length username))
               (not (find #\: username)))
    (error "ADD-REST-USER: ~S cannot be an htpasswd username." username))
  (unless (%one-line-string-p password)
    (error "ADD-REST-USER: the password must be a string with no newline, ~
carriage return or NUL."))
  (multiple-value-bind (out err exit-code)
      (%run-with-secret '*htpasswd-bin*
                        (append (list "-i")
                                (unless (probe-file *rest-passwd-file*)
                                  (list "-c"))
                                (list (%rest-passwd-path) username))
                        password)
    (unless (eql exit-code 0)
      (%program-failed '*htpasswd-bin* (format nil "exited ~A" exit-code)
                       err))
    (values out err exit-code)))

(defun delete-rest-user (username)
  "Remove USERNAME from *REST-PASSWD-FILE* with `htpasswd -D`.  Signals
UIOP:SUBPROCESS-ERROR if htpasswd fails; otherwise returns its
(values STDOUT STDERR EXIT-CODE)."
  (%call-with-command
   (lambda (command)
     (uiop:run-program command :output :string :error-output :string))
   '*htpasswd-bin* (list "-D" (%rest-passwd-path) username)))

(defun %password-matches-p (password stored)
  "True when PASSWORD hashes to STORED, an htpasswd entry of the form
$ALG$SALT$HASH whose ALG `openssl passwd` takes as a flag: apr1
(htpasswd's default), 1, 5 or 6.  Any other entry, a bcrypt $2y$ one
included, is a refusal.  The two hashes are compared exactly -- case
matters in them -- and in constant time.  Signals an error if openssl
fails, which it does for no password."
  (let ((fields (and (stringp stored) (cl-ppcre:split "\\$" stored))))
    (when (and (= 4 (length fields))
               (member (second fields) '("apr1" "1" "5" "6")
                       :test #'string=))
      (multiple-value-bind (out err exit-code)
          (%run-with-secret '*openssl-bin*
                            (list "passwd"
                                  (format nil "-~A" (second fields))
                                  "-salt" (third fields) "-stdin")
                            password)
        (unless (eql exit-code 0)
          (%program-failed '*openssl-bin* (format nil "exited ~A" exit-code)
                           err))
        (%constant-time-string=
         (string-right-trim '(#\Space #\Tab #\Newline #\Return) out)
         stored)))))

(defun auth-rest-user (username password)
  "True when PASSWORD is USERNAME's in *REST-PASSWD-FILE*; the first
entry whose name matches decides.  A non-string USERNAME, a PASSWORD
that is not a one-line string (a missing request parameter arrives as
NIL) or an entry %PASSWORD-MATCHES-P cannot read is a refusal.  The file's
lines may end as on Windows.
The password was once spliced into a shell command run before any
comparison, so anyone who knew a username could run commands as the
server with a ; in it (GH #461); now it reaches openssl on stdin."
  (when (and (stringp username) (%one-line-string-p password))
    (with-open-file (stream *rest-passwd-file*)
      (do ((line (read-line stream nil :eof)
                 (read-line stream nil :eof)))
          ((eql line :eof))
        (let ((pair (cl-ppcre:split
                     "\\:" (string-right-trim '(#\Return) line))))
          (when (equalp (first pair) username)
            (return-from auth-rest-user
              (%password-matches-p password (second pair)))))))))

#|
  ;; Alternative to %PASSWORD-MATCHES-P that also verifies bcrypt entries,
  ;; but needs htpasswd >= 2.4.5 for -v:
  (eql 0 (nth-value 2 (%run-with-secret
                       '*htpasswd-bin*
                       (list "-v" "-i" (%rest-passwd-path) username)
                       password)))
|#

(defun %check-rest-login (username password)
  "=> :RIGHT or :WRONG, or :UNKNOWN when it cannot be checked, which is
logged here and goes no further (GH #10012)."
  (handler-case (if (auth-rest-user username password) :right :wrong)
    (error (e)
      (log:error "REST: a login cannot be checked: ~A" e)
      :unknown)))

(defun %rest-error (status text)
  "Answer the current request with STATUS.  => the body, TEXT as JSON."
  (setf (lack.response:response-status ningle:*response*) status)
  (json:encode-json-to-string (list (cons :error text))))

(defmacro with-rest-auth ((username password) &body body)
  "BODY if PASSWORD is USERNAME's, and an answer that says no otherwise.
An error in BODY is reported without PASSWORD (GH #10088)."
  (with-gensyms (user secret)
    `(let* ((,user ,username)
            (,secret ,password)
            (*request-secrets* (list ,secret)))
       (ecase (%check-rest-login ,user ,secret)
         (:right ,@body)
         (:wrong (%rest-error 401 "Invalid credentials"))
         (:unknown (%rest-error 500 "The credentials cannot be checked"))))))

(defmacro with-rest-graph ((graph-name) &body body)
  `(let ((*graph* (lookup-graph (intern (json:camel-case-to-lisp ,graph-name) :keyword))))
     (if (graph-p *graph*)
         (progn
           ,@body)
         (progn
           (setf (lack.response:response-status ningle:*response*) 404)
           (json:encode-json-to-string
            (list
             (cons :error
                   (format nil "Unknown graph ~A" ,graph-name))))))))

(defmacro with-rest-vertex ((id) &body body)
  `(let ((vertex (lookup-vertex ,id)))
     (if vertex
         (progn
           ,@body)
         (progn
           (setf (lack.response:response-status ningle:*response*) 404)
           (json:encode-json-to-string
            (list
             (cons :error
                   (format nil "Unknown vertex ~A" ,id))))))))

(defmacro with-rest-edge ((id) &body body)
  `(let ((edge (lookup-edge ,id)))
     (if edge
         (progn
           ,@body)
         (progn
           (setf (lack.response:response-status ningle:*response*) 404)
           (json:encode-json-to-string
            (list
             (cons :error
                   (format nil "Unknown edge ~A" ,id))))))))

(defmethod json-encode ((edge edge))
  (let* ((class (class-of edge))
         (class-name (class-name class)))
    (json-rpc::encode-json-to-string
     (nconc
      (list (cons :id (string-id edge))
            (cons :type (json:lisp-to-camel-case
                         (symbol-name class-name)))
            (cons :from (string-id (from edge)))
            (cons :to (string-id (to edge))))
      (mapcar (lambda (slot-name)
                (cons slot-name (slot-value edge slot-name)))
              (data-slots (find-class class-name)))))))

(defmethod json-encode-edge-list (seq)
  (json-rpc::encode-json-to-string
   (map 'list
        (lambda (edge)
          (let* ((class (class-of edge))
                 (class-name (class-name class)))
            (nconc
             (list (cons :id (string-id edge))
                   (cons :type (json:lisp-to-camel-case
                                (symbol-name class-name)))
                   (cons :from (string-id (from edge)))
                   (cons :to (string-id (to edge))))
             (mapcar (lambda (slot-name)
                       (cons slot-name (slot-value edge slot-name)))
                     (data-slots (find-class class-name))))))
        seq)))

(defmethod json-encode ((vertex vertex))
  (let* ((class (class-of vertex))
         (class-name (class-name class)))
    (json-rpc::encode-json-to-string
     (nconc
      (list (cons :id (string-id vertex))
            (cons :type (json:lisp-to-camel-case
                         (symbol-name class-name))))
      (mapcar (lambda (slot-name)
                (cons slot-name (slot-value vertex slot-name)))
              (data-slots (find-class class-name)))))))

(defmethod json-encode ((graph graph))
  (json-rpc::encode-json-to-string
   (list
    (cons :name (graph-name graph))
    (cons :type :graph)
    (cons :mode (if (typep graph 'slave-graph)
                    :read-only
                    :read-write))
    (cons :vertex-types
          (loop
             for key being the hash-keys
             in (gethash :vertex (schema-type-table (schema graph)))
             using (hash-value type-definition)
             if (numberp key)
             collecting
               (list (cons :name (node-type-name type-definition))
                     (cons :slots
                           (mapcar
                            (lambda (slot-def)
                              (list (cons :name (first slot-def))
                                    (cons :type
                                          (let ((type-pos (position :type slot-def)))
                                            (if type-pos
                                                (nth (1+ type-pos) slot-def)
                                                :any)))))
                            (node-type-slots type-definition))))))
    (cons :edge-types
          (loop
             for key being the hash-keys
             in (gethash :edge (schema-type-table (schema graph)))
             using (hash-value type-definition)
             if (numberp key)
             collecting
               (list (cons :name (node-type-name type-definition))
                     (cons :slots
                           (mapcar
                            (lambda (slot-def)
                              (list (cons :name (first slot-def))
                                    (cons :type
                                          (let ((type-pos (position :type slot-def)))
                                            (if type-pos
                                                (nth (1+ type-pos) slot-def)
                                                :any)))))
                            (node-type-slots type-definition)))))))))

(defun get-param (params name)
  (cdr (assoc name params :test 'equalp)))

(defmacro def-rest-procedure (name lambda-list &body body)
  (with-gensyms (params)
    `(let ((fn (lambda (,params)
                 (let (,@(mapcar (lambda (var)
                                   (list var
                                         `(get-param ,params
                                                     ,(json:lisp-to-camel-case
                                                       (symbol-name var)))))
                                 lambda-list))
                   (progn
                     ,@body)))))
       (setf (gethash ,name *rest-procedures*) fn)
       (setf (gethash ,(json:lisp-to-camel-case (symbol-name name)) *rest-procedures*) fn))))

(defun call-rest-procedure (name params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (let ((fn (gethash name *rest-procedures*)))
      (if (functionp fn)
          (with-rest-graph ((get-param params :graph-name))
            (funcall fn params))
          (progn
            (setf (lack.response:response-status ningle:*response*) 404)
            (json:encode-json-to-string
             (list
              (cons :error
                    (format nil "Unknown procedure '~A'" name)))))))))

(defmacro def-query (name &key params return where
                              limit max-inferences timeout
                              (effects nil) (snapshot t))
  "Define and register a parameterized, read-only graph query NAME, exposed at
POST /graph/:graph/query/<name> (camelCase).

  :PARAMS  a list of (?var TYPE) declarations; TYPE is :string, :integer,
           :number, :boolean or :keyword.  The client supplies each by the
           camelCase of its name (?min-age -> \"minAge\"); the value is coerced
           and unified with ?var before the query runs.  A missing or malformed
           parameter yields a 400.
  :RETURN  the result variables; the response is a JSON array of objects keyed by
           their camelCase names (a node value is rendered as its id).
  :WHERE   the query goals (a list), which may reference the parameter vars.
  :LIMIT / :MAX-INFERENCES / :TIMEOUT  per-query safety bounds (default to
           *QUERY-DEFAULT-LIMIT* / *-MAX-INFERENCES* / *-TIMEOUT*); exceeding a
           bound yields a 400.
  :EFFECTS the side-effect policy (default NIL = read-only; a forbidden
           write/eval/io attempt yields a 403).  A read-only query runs under a
           lightweight MVCC read snapshot (:SNAPSHOT, default T -- consistent,
           lock-free reads).  A query whose :EFFECTS permit side effects instead
           runs inside a WITH-TRANSACTION: all its writes flatten into that one
           transaction, which provides the same read snapshot and is committed
           on success (or rolled back if a bound/permission error aborts it).
  :SNAPSHOT whether a read-only query uses the read snapshot (default T); ignored
           for an effecting query, which always runs in a transaction.

The server author owns the query shape and its bounds; the client supplies only
the declared parameters."
  (let* ((cb (gensym "CB"))
         (param-goals (mapcar (lambda (spec)
                                (list 'param (first spec) (%query-var-key (first spec))))
                              params))
         ;; A strictly read-only query gets the lightweight read snapshot; any
         ;; effecting query is wrapped in WITH-TRANSACTION instead (commits its
         ;; writes; the write ops flatten into it via ensure-transaction).
         (read-only-p (null effects))
         (opts (list :effects effects
                    :snapshot (and read-only-p snapshot)
                    :limit (or limit '*query-default-limit*)
                    :max-inferences (or max-inferences '*query-default-max-inferences*)
                    :timeout (or timeout '*query-default-timeout*)
                    :callback cb))
         (query-form `(select ,opts ,return ,@param-goals ,@where))
         (run-form (if read-only-p query-form `(with-transaction () ,query-form))))
    `(register-query ',name
       (lambda (req-params)
         (handler-case
             (let* ((*query-params* (coerce-query-params ',params req-params))
                    (fmt (query-format req-params))
                    ;; stream rows through the callback; :json buffers an
                    ;; array, :ndjson writes one JSON object per line
                    (result (emit-query-results ',return fmt
                                                (lambda (,cb) ,run-form))))
               ;; Set once the query has produced its text (GH #322), so
               ;; an error body is never labelled ndjson.
               (when (eq fmt :ndjson) (%set-ndjson-content-type))
               result)
           ;; QUERY-PARAM-ERROR is a subclass, so one clause covers the
           ;; DSL's own refusals and the engine's typed preconditions --
           ;; an unindexed slot, an unscoped spatial class (GH #286).
           (query-precondition-error (c)
             (setf (lack.response:response-status ningle:*response*) 400)
             (json:encode-json-to-string
              (list (cons :error (query-precondition-error-reason c)))))
           (prolog-resource-error (c)
             (declare (ignore c))
             (setf (lack.response:response-status ningle:*response*) 400)
             (json:encode-json-to-string
              (list (cons :error "query exceeded its resource limits"))))
           (prolog-permission-error (c)
             (declare (ignore c))
             (setf (lack.response:response-status ningle:*response*) 403)
             (json:encode-json-to-string
              (list (cons :error "query attempted a forbidden operation")))))))))

(defun call-rest-query (name params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (let ((fn (gethash name *rest-queries*)))
      (if (functionp fn)
          (with-rest-graph ((get-param params :graph-name))
            (funcall fn params))
          (progn
            (setf (lack.response:response-status ningle:*response*) 404)
            (json:encode-json-to-string
             (list
              (cons :error
                    (format nil "Unknown query '~A'" name)))))))))

(defun %rest-resolve-post-type (type-name parent)
  "TYPE-NAME (a client camelCase string) resolved to a node-type of PARENT
in *GRAPH*.  (values META ERROR-STRING), exactly one non-NIL: the POST
handlers turn ERROR-STRING into their :error JSON (GH #190)."
  (handler-case
      (let ((meta (lookup-node-type-by-name
                   (intern (json:camel-case-to-lisp type-name) :keyword)
                   parent :graph *graph*)))
        (if meta
            (values meta nil)
            (values nil (format nil "Unknown ~(~A~) type ~A"
                                parent type-name))))
    (ambiguous-node-type-name (c)
      (values nil
              (format nil "Ambiguous ~(~A~) type ~A: one of ~{~A~^, ~}"
                      parent type-name
                      (mapcar #'%qualified-type-name-string
                              (ambiguous-type-candidates c)))))))

;;; ---------------------------------------------------------------------------
;;; Ad-hoc JSON pattern queries (#44, tier 2): the HTTP wrappers only.  The DSL
;;; itself -- COMPILE-PATTERN-QUERY / RUN-PATTERN-QUERY / EMIT-QUERY-RESULTS and
;;; the shape it accepts -- moved to query/dsl.lisp, which the GUI workbench
;;; compiles through as well (GH #278).
;;; ---------------------------------------------------------------------------

(defun %request-query-dsl ()
  "Decode the JSON request body of an ad-hoc pattern query into a DSL alist.
The HTTP integration seam for the /query route.  DECODE-DSL-JSON interns
only the DSL's own keys, so a client cannot grow the KEYWORD package one
bogus field per request (GH #284)."
  (decode-dsl-json
   (flexi-streams:octets-to-string
    (lack/request:request-content ningle:*request*)
    :external-format :utf-8)))

(defun call-rest-pattern-query (dsl params)
  "Auth + graph-scope an ad-hoc pattern query (DSL = the decoded JSON body).
A malformed query or a resource-bound breach is a 400, a forbidden effect a 403."
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      ;; The DSL renders ndjson; the wire header is HTTP's (GH #322).
      ;; Set only once the query has produced its text, so a refused
      ;; or errored query never gets an ndjson-labelled error body.
      (handler-case
          (let ((result (run-pattern-query dsl *graph*)))
            (when (%dsl-ndjson-p dsl) (%set-ndjson-content-type))
            result)
        ;; Includes QUERY-PARAM-ERROR, its subclass (GH #286).
        (query-precondition-error (c)
          (setf (lack.response:response-status ningle:*response*) 400)
          (json:encode-json-to-string
           (list (cons :error (query-precondition-error-reason c)))))
        (prolog-resource-error (c)
          (declare (ignore c))
          (setf (lack.response:response-status ningle:*response*) 400)
          (json:encode-json-to-string
           (list (cons :error "query exceeded its resource limits"))))
        (prolog-permission-error (c)
          (declare (ignore c))
          (setf (lack.response:response-status ningle:*response*) 403)
          (json:encode-json-to-string
           (list (cons :error "query attempted a forbidden operation"))))))))

(defun rest-get-graph (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (json-encode *graph*))))

(defun rest-get-vertex (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (let* ((id (get-param params :node-id))
             (vertex (lookup-vertex id))
             ;; RESOLVE-MOVED-NODE takes the 16-byte id (#636 spec 9).
             (moved (and (or (null vertex) (deleted-p vertex))
                         (resolve-moved-node
                          *graph*
                          (if vertex
                              (id vertex)
                              (ignore-errors
                               (read-id-array-from-string id)))))))
        (cond
          (moved
           (setf (lack.response:response-status ningle:*response*) 301
                 (getf (lack.response:response-headers ningle:*response*)
                       :location)
                 ;; The name as the request spelled it: the route maps
                 ;; it back (camel case), GRAPH-NAME would not.
                 (format nil "/graph/~A/~A/~A" (get-param params :graph-name)
                         (if (typep moved 'edge) "edge" "vertex")
                         (string-id moved)))
           "")
          ;; A deleted vertex that was not moved answers as it always has.
          (vertex (json-encode vertex))
          (t
           (setf (lack.response:response-status ningle:*response*) 404)
           (json:encode-json-to-string
            (list (cons :error (format nil "Unknown vertex ~A" id))))))))))

(defun rest-post-vertex (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (let ((type-name (get-param params :type)))
        (multiple-value-bind (type error-string)
            (%rest-resolve-post-type type-name :vertex)
          (if type
              (let* ((class (find-class (node-type-name type)))
                     (slots (mapcar (lambda (slot)
                                      (intern (symbol-name slot) :keyword))
                                    (data-slots class)))
                     (constructor (node-type-constructor type))
                     ;; MAPCAN (not FLATTEN): FLATTEN drops nil slot values,
                     ;; leaving an odd plist -> "odd number of &KEY args".
                     (slot-args
                       (mapcan (lambda (slot)
                                 (list slot
                                       (cdr (assoc (json:lisp-to-camel-case
                                                    (symbol-name slot))
                                                   params
                                                   :test 'string-equal))))
                               slots))
                     ;; The URL's graph IS the explicit :graph -- without
                     ;; it the node lands in the class's declared store,
                     ;; not the store the request named (GH #167).
                     (node (apply constructor :graph *graph* slot-args)))
                (json-encode node))
              (json:encode-json-to-string
               (list (cons :error error-string)))))))))

(defun rest-put-vertex (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (with-rest-vertex ((get-param params :node-id))
        (with-transaction ()
          (let ((slots (data-slots (class-of vertex)))
                (new-vertex (copy vertex)))
            (dolist (slot slots)
              (let ((kv (assoc (json:lisp-to-camel-case
                                (symbol-name slot))
                               params
                               :test 'string-equal)))
                (when kv
                  (setf (slot-value new-vertex slot)
                        (cdr kv)))))
            (json-encode (save new-vertex))))))))

(defun rest-delete-vertex (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (with-rest-vertex ((get-param params :node-id))
        (mark-deleted vertex)))))

(defun rest-get-edge (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (with-rest-edge ((get-param params :node-id))
        (json-encode edge)))))

(defun rest-post-edge (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (let ((type-name (get-param params :type)))
        (multiple-value-bind (type error-string)
            (%rest-resolve-post-type type-name :edge)
          (if type
              (let* ((class (find-class (node-type-name type)))
                     (slots (mapcar (lambda (slot)
                                      (intern (symbol-name slot) :keyword))
                                    (data-slots class)))
                     (constructor (node-type-constructor type))
                     (from (lookup-vertex
                            (cdr (assoc "from" params :test 'string-equal))))
                     (to (lookup-vertex
                          (cdr (assoc "to" params :test 'string-equal))))
                     ;; MAPCAN (not FLATTEN): FLATTEN drops nil slot values,
                     ;; leaving an odd plist -> "odd number of &KEY args".
                     (slot-args
                       (mapcan (lambda (slot)
                                 (list slot
                                       (cdr (assoc (json:lisp-to-camel-case
                                                    (symbol-name slot))
                                                   params
                                                   :test 'string-equal))))
                               slots)))
                (if (and from to)
                    ;; :graph *graph* -- see rest-post-vertex (GH #167).
                    (let ((node (apply constructor :graph *graph*
                                       :from from :to to
                                       slot-args)))
                      (json-encode node))
                    (json:encode-json-to-string
                     (list
                      (cons :error
                            "You must provide both FROM and TO vertices")))))
              (json:encode-json-to-string
               (list (cons :error error-string)))))))))

(defun rest-put-edge (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (with-rest-edge ((get-param params :node-id))
        (with-transaction ()
          (let ((slots (data-slots (class-of edge)))
                (new-edge (copy edge)))
            (dolist (slot slots)
              (let ((kv (assoc (json:lisp-to-camel-case
                                (symbol-name slot))
                               params
                               :test 'string-equal)))
                (when kv
                  (setf (slot-value new-edge slot)
                        (cdr kv)))))
            (json-encode (save new-edge))))))))

(defun rest-delete-edge (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (with-rest-edge ((get-param params :node-id))
        (mark-deleted edge)))))

(defun rest-list-edges (params)
  (with-rest-auth ((get-param params "username") (get-param params "password"))
    (with-rest-graph ((get-param params :graph-name))
      (with-rest-vertex ((get-param params :node-id))
        (json-encode-edge-list
         (nconc (map-edges 'identity *graph*
                           :direction :out
                           :collect-p t
                           :vertex vertex)
                (map-edges 'identity *graph*
                           :direction :in
                           :collect-p t
                           :vertex vertex)))))))

(defun start-rest (&optional (port *rest-port*))
  (prog1
      (setq *rest-app* (make-instance 'ningle:<app>))
    (setf (ningle:route *rest-app* "/graph/:graph-name" :method :get)
          'rest-get-graph

          (ningle:route *rest-app* "/graph/:graph-name/vertex/:node-id" :method :get)
          'rest-get-vertex

          (ningle:route *rest-app* "/graph/:graph-name/vertex/:node-id/edges" :method :get)
          'rest-list-edges

          (ningle:route *rest-app* "/graph/:graph-name/vertex/:node-id" :method :delete)
          'rest-delete-vertex

          (ningle:route *rest-app* "/graph/:graph-name/vertex/:type" :method :post)
          'rest-post-vertex

          (ningle:route *rest-app* "/graph/:graph-name/vertex/:node-id" :method :put)
          'rest-put-vertex

          (ningle:route *rest-app* "/graph/:graph-name/edge/:node-id" :method :get)
          'rest-get-edge

          (ningle:route *rest-app* "/graph/:graph-name/edge/:node-id" :method :delete)
          'rest-delete-edge

          (ningle:route *rest-app* "/graph/:graph-name/edge/:type" :method :post)
          'rest-post-edge

          (ningle:route *rest-app* "/graph/:graph-name/edge/:node-id" :method :put)
          'rest-put-edge

          ;; NB: ningle route handlers must be FUNCTIONS (or symbols naming one);
          ;; a quoted (lambda ...) is a list, not a function -- ningle returns it
          ;; verbatim and the response breaks.  Route captures (:procedure-name,
          ;; :query-name) arrive in PARAMS as keyword keys, like :node-id above.
          (ningle:route *rest-app* "/graph/:graph-name/procedure/:procedure-name" :method :post)
          (lambda (params)
            (call-rest-procedure (get-param params :procedure-name) params))

          (ningle:route *rest-app* "/graph/:graph-name/query/:query-name" :method :post)
          (lambda (params)
            (call-rest-query (get-param params :query-name) params))

          (ningle:route *rest-app* "/graph/:graph-name/query" :method :post)
          (lambda (params)
            (let ((dsl (handler-case (%request-query-dsl) (error () :%malformed))))
              (if (eq dsl :%malformed)
                  (progn
                    (setf (lack.response:response-status ningle:*response*) 400)
                    (json:encode-json-to-string
                     (list (cons :error "malformed JSON request body"))))
                  (call-rest-pattern-query dsl params)))))

    (setq *clack-app* (start-http-listener *rest-app* :port port))))

(defun stop-rest (&optional (app *clack-app*))
  (stop-http-listener app)
  (setq *rest-app* nil))
