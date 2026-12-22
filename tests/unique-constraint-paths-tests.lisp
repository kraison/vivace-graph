;;;; The paths of unique-constraint.lisp no suite took (GH #604): each
;;;; form of a :UNIQUE spec, a memory graph's releases, the builds and
;;;; rebuilds around what they cannot take, and an open's edges.

(in-package #:graph-db/test)

(def-suite unique-constraint-paths-suite
  :description "The paths of unique-constraint.lisp no other suite takes."
  :in graph-db-suite)

(in-suite unique-constraint-paths-suite)

;; Its own graph name, cleared first so a reload registers the types
;; once (type-id-width-tests).
(eval-when (:load-toplevel :execute)
  (setf (gethash :ucp-graph *schema-node-metadata*) nil))

(def-vertex ucp-end () () :ucp-graph)

(defun %ucp-make-graph (memory path)
  (if memory
      (graph-db::make-memory-graph :ucp-graph path)
      (make-graph :ucp-graph path :buffer-pool-size 1000)))

(defun %ucp-open-graph (memory path)
  (if memory
      (graph-db::open-memory-graph :ucp-graph path)
      (open-graph :ucp-graph path :buffer-pool-size 1000)))

(defun %ucp-close (g memory)
  (close-graph g :snapshot-p memory))

(defmacro with-ucp-graph ((g memory) &body body)
  "A fresh graph bound to G and *GRAPH*, in memory when MEMORY is true."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (%ucp-make-graph ,memory (namestring ,dir))))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (%ucp-close ,g nil))
           (collect-garbage))))))

(defmacro on-each-ucp-backend ((g memory) &body body)
  "Run BODY on a fresh on-disk graph, then on a fresh memory graph."
  `(dolist (,memory '(nil t))
     (with-ucp-graph (,g ,memory) ,@body)))

(defun %ucp-define (name &optional unique (kind :vertex))
  "Define NAME with the slots K, :UNIQUE as UNIQUE when that is not NIL,
and O."
  (eval `(,(if (eq kind :edge) 'def-edge 'def-vertex) ,name ()
           ((k :initarg :k ,@(when unique `(:unique ,unique)))
            (o :initarg :o))
           :ucp-graph)))

(defun %ucp-type (prefix &optional unique (kind :vertex))
  "The name of a fresh type, defined as %UCP-DEFINE does."
  (let ((name (uq-fresh-class-name prefix)))
    (%ucp-define name unique kind)
    name))

(defun %ucp-make (name &rest args)
  (apply (intern (format nil "MAKE-~A" (symbol-name name)) :graph-db/test)
         args))

(defun %ucp-add (name &rest args)
  "Commit one new NAME; its id, or :REFUSED for a unique violation."
  (handler-case (id (with-transaction () (apply #'%ucp-make name args)))
    (unique-constraint-violation () :refused)))

(defun %ucp-refused-p (name &rest args)
  (eq :refused (apply #'%ucp-add name args)))

(defun %ucp-holder (g name slot value)
  "The id UNIQUE-LOOKUP answers, or NIL."
  (let ((n (unique-lookup g name slot value))) (and n (id n))))

(defun %ucp-index (g owner slot)
  (let ((reg (graph-db::unique-indexes g)))
    (and reg (gethash (cons owner slot) reg))))

(defun %ucp-logged (thunk)
  "What the engine logs at WARN while THUNK runs.  The suites run at
ERROR, where a LOG:WARN's arguments are not evaluated."
  (let* ((out (make-string-output-stream))
         (root log4cl:*root-logger*)
         (appender (make-instance 'log4cl:fixed-stream-appender
                                  :stream out)))
    (log4cl:add-appender root appender)
    (log4cl:set-log-level root log4cl:+log-level-warn+)
    (unwind-protect (funcall thunk)
      (log4cl:set-log-level root log4cl:+log-level-error+)
      (log4cl:remove-appender root appender))
    (get-output-stream-string out)))

;;; --- The spec and the report ---------------------------------------------

(test a-unique-violation-names-the-holder
  "The report names the constraint, the value and the holding node.  The
suites catch the condition by type, so nothing printed it."
  (with-ucp-graph (g nil)
    (let* ((name (%ucp-type "UCP-REPORT-" t))
           (holder (%ucp-add name :k "a"))
           (text (handler-case
                     (progn (with-transaction () (%ucp-make name :k "a")) "")
                   (unique-constraint-violation (c) (princ-to-string c)))))
      (dolist (part (list (symbol-name name) ".K" "\"a\""
                          (graph-db::string-id holder)))
        (is (search part text) "~S lacks ~S" text part)))))

(defun %ucp-trim (s) (string-trim " " s))

(test each-form-of-a-unique-canonicalizer-is-applied
  "A symbol, a #'FN form, a function object and a LAMBDA form each map a
value before it is compared; T and EQUAL compare it as it is."
  (on-each-ucp-backend (g memory)
    (dolist (spec (list '%ucp-trim '#'%ucp-trim (fdefinition '%ucp-trim)
                        '(lambda (s) (string-trim " " s))))
      (let ((name (%ucp-type "UCP-SPEC-" spec)))
        (%ucp-add name :k "a")
        (is-true (%ucp-refused-p name :k " a ") "~S, memory ~S" spec memory)
        (is-false (%ucp-refused-p name :k "A"))))
    (dolist (spec '(t equal))
      (let ((name (%ucp-type "UCP-SPEC-" spec)))
        (%ucp-add name :k "a")
        (is-false (%ucp-refused-p name :k " a "))
        (is-true (%ucp-refused-p name :k "a"))))))

(test a-unique-spec-that-is-no-designator-signals
  "On the resolver itself: a type with such a spec would fail every later
MAKE-GRAPH of its graph name in this image."
  (dolist (spec '(42 "string-downcase" (string-downcase)))
    (signals error (graph-db::%resolve-unique-canonicalizer spec))))

;;; --- Releases and replacements -------------------------------------------

(test an-update-and-a-delete-release-a-unique-value
  "Both forms, on both backends.  No suite released a value on a memory
graph, whose index removes an entry in its own way."
  (on-each-ucp-backend (g memory)
    (let ((slot (%ucp-type "UCP-REL-" t)) (tuple (%ucp-type "UCP-RELT-")))
      (eval `(def-unique ,tuple (k o) :ucp-graph))
      (dolist (name (list slot tuple))
        (let ((id (%ucp-add name :k "a" :o "x")))
          (with-transaction ()
            (let ((c (copy (lookup-vertex id))))
              (setf (slot-value c 'k) "b")
              (save c)))
          (is-false (%ucp-refused-p name :k "a" :o "x")
                    "the old value is free, memory ~S" memory)
          (is-true (%ucp-refused-p name :k "b" :o "x")
                   "the new one is held, memory ~S" memory)
          (with-transaction () (mark-deleted (lookup-vertex id)))
          (is-false (%ucp-refused-p name :k "b" :o "x")
                    "a deleted holder frees it, memory ~S" memory))))))

(defun %ucp-replace (name id &key (mark (list id)) (change #'mark-deleted))
  "In one transaction, mark the nodes of the ids MARK, CHANGE the node of
ID, and create a NAME of K \"a\"; the new id, or :REFUSED."
  (handler-case
      (id (with-transaction ()
            (dolist (m mark)
              (graph-db::allow-same-key-replacement (lookup-vertex m)))
            (funcall change (lookup-vertex id))
            (%ucp-make name :k "a")))
    (unique-constraint-violation () :refused)))

(test a-key-is-replaced-in-one-transaction-only-when-allowed
  "ALLOW-SAME-KEY-REPLACEMENT frees the keys of a node this transaction
deletes, and of no other (GH #636).  Only the rules and spacetime suites
ran it."
  (on-each-ucp-backend (g memory)
    (let* ((name (%ucp-type "UCP-REPL-" t))
           (old (%ucp-add name :k "a")) (other (%ucp-add name :k "b")))
      (is (eq :refused (%ucp-replace name old :mark nil))
          "a delete and a create of one key collide (GH #131)")
      (is (eq :refused (%ucp-replace name old :change #'identity))
          "marked, but untouched")
      (is (eq :refused (%ucp-replace name old
                                     :change (lambda (n)
                                               (let ((c (copy n)))
                                                 (setf (slot-value c 'k) "c")
                                                 (save c)))))
          "marked, but given another key and not deleted")
      (is (eq :refused (%ucp-replace name old
                                     :mark (list other)
                                     :change (lambda (n)
                                               (mark-deleted n)
                                               (mark-deleted
                                                (lookup-vertex other)))))
          "a mark is for its own node alone")
      (let ((new (%ucp-replace name old)))
        (is (not (eq :refused new)))
        (is (equalp new (%ucp-holder g name 'k "a"))
            "the delete released only its own claim, memory ~S" memory)
        (is-true (%ucp-refused-p name :k "a")))
      (is (null (graph-db::allow-same-key-replacement (lookup-vertex old)))
          "outside a transaction there is nothing to mark"))))

(test two-names-for-one-tuple-are-one-constraint
  "Two DEF-UNIQUEs of different :NAME on one slot list share an index: a
node checked under both is no duplicate of itself."
  (on-each-ucp-backend (g memory)
    (let ((name (%ucp-type "UCP-TWICE-")))
      (eval `(def-unique ,name (k o) :ucp-graph :name one))
      (eval `(def-unique ,name (k o) :ucp-graph :name two))
      (is-false (%ucp-refused-p name :k "a" :o "x"))
      (is-true (%ucp-refused-p name :k "a" :o "x")))))

;;; --- Reads ---------------------------------------------------------------

(test a-tuple-probe-is-checked-and-canonicalized
  "A probe of the wrong arity signals; each component passes through its
own canonicalizer."
  (on-each-ucp-backend (g memory)
    (let ((name (%ucp-type "UCP-PROBE-")))
      (eval `(def-unique ,name (k o) :ucp-graph
               :canonicalize (string-downcase nil)))
      (let ((id (%ucp-add name :k "Foo" :o "X")))
        (is (equalp id (%ucp-holder g name '(k o) '("FOO" "X"))))
        (is (null (%ucp-holder g name '(k o) '("FOO" "x")))))
      (dolist (probe '(("foo") ("foo" "X" "y") "foo"))
        (signals query-precondition-error
          (unique-lookup g name '(k o) probe))))
    (let ((name (%ucp-type "UCP-PROBE1-")))
      (eval `(def-unique ,name (k) :ucp-graph))
      (let ((id (%ucp-add name :k "foo")))
        (dolist (probe '("foo" ("foo")))
          (is (equalp id (%ucp-holder g name 'k probe))
              "one slot takes its value bare or in a list"))))))

(test a-lookup-passes-over-other-types-and-stale-claims
  "Inside a transaction the search of its own nodes reads the slot of
the owner's nodes only.  A claim whose node is deleted, as a reader
beside a commit can see one, answers nothing."
  (on-each-ucp-backend (g memory)
    (let ((name (%ucp-type "UCP-READ-" t)))
      (with-transaction ()
        (make-ucp-end)
        (let ((own (%ucp-make name :k "a")))
          (is (equalp (id own) (%ucp-holder g name 'k "a")))
          (is (null (%ucp-holder g name 'k "b")))))
      (let ((id (%ucp-add name :k "gone")))
        (with-transaction () (mark-deleted (lookup-vertex id)))
        (graph-db::uix-put (%ucp-index g name 'k) "gone" id)
        (is (null (%ucp-holder g name 'k "gone")))))))

;;; --- What is declared ----------------------------------------------------

(test a-sidecar-record-of-an-unknown-class-is-kept
  "An open keeps the index of a class it cannot see whole: dropping one
that is declared would be the worse mistake."
  (with-ucp-graph (g nil)
    (let ((unfinalized (uq-fresh-class-name "UCP-OPENCLASS-")))
      (eval `(defclass ,unfinalized () ((k :initarg :k))
               (:metaclass graph-db::node-class)))
      (is-false (graph-db::class-finalized-p (find-class unfinalized)))
      (is-true (graph-db::%unique-spec-declared-p unfinalized '(k) g))
      (is-true (graph-db::%unique-spec-declared-p 'ucp-no-such-class '(k) g))
      (is-false (graph-db::%unique-spec-declared-p 'ucp-end '(k) g)))))

(test the-newest-of-two-registered-specs-of-one-identity-wins
  "A registry filled by an older build may hold an identity twice."
  (with-ucp-graph (g nil)
    (flet ((spec (canonicalize)
             (graph-db::make-unique-tuple-spec
              :owner-name 'ucp-end :slot-names '(k) :graph-name :ucp-graph
              :canonicalize canonicalize)))
      (let ((new (spec '(string-downcase))) (old (spec nil))
            (saved (gethash :ucp-graph
                            graph-db::*schema-unique-metadata*)))
        (unwind-protect
             (progn
               (setf (gethash :ucp-graph graph-db::*schema-unique-metadata*)
                     (list* new old saved))
               (is (equal (list new)
                          (remove 'ucp-end
                                  (graph-db::%registered-unique-tuple-specs
                                   g)
                                  :key #'graph-db::unique-tuple-spec-owner-name
                                  :test-not #'eq))))
          (setf (gethash :ucp-graph graph-db::*schema-unique-metadata*)
                saved))))))

;;; --- Builds --------------------------------------------------------------

(defvar *ucp-on-canon* nil
  "A function %UCP-HOOKED-CANON calls, once, before it answers.")

(defun %ucp-hooked-canon (v)
  (let ((hook *ucp-on-canon*))
    (setf *ucp-on-canon* nil)
    (when hook (funcall hook)))
  v)

(test a-commit-during-a-def-unique-build-is-not-its-own-duplicate
  "The scan holds no lock, so a commit may claim a node the scan has yet
to reach.  Reaching it is no duplicate, and the strict build does not
signal."
  (on-each-ucp-backend (g memory)
    (let ((name (%ucp-type "UCP-MIDSCAN-")) (added nil))
      (%ucp-add name :k "a" :o "x")
      (%ucp-add name :k "b" :o "x")
      (let ((ids (map-vertices #'id g :collect-p t :vertex-type name)))
        (setf *ucp-on-canon*
              (lambda ()
                ;; As the commit's apply does, for the node scanned last.
                (graph-db::%uix-claim
                 (lookup-vertex (car (last ids))) g)
                (setf added t))))
      (finishes (eval `(def-unique ,name (k o) :ucp-graph
                         :canonicalize (%ucp-hooked-canon nil))))
      (is-true added "control: the claim ran inside the scan")
      (is (= 2 (graph-db::uix-count (%ucp-index g name '(k o)))))
      (is-true (%ucp-refused-p name :k "a" :o "x"))
      (is-true (%ucp-refused-p name :k "b" :o "x")))))

(defun %ucp-with-scan-cut-short (name thunk)
  "Run THUNK with a scan of NAME's nodes failing at its second node."
  (let ((original (fdefinition 'graph-db:map-vertices)))
    (setf (fdefinition 'graph-db:map-vertices)
          (lambda (fn graph &rest args &key vertex-type &allow-other-keys)
            (let ((n 0))
              (apply original
                     (if (eq vertex-type name)
                         (lambda (node)
                           (when (= 2 (incf n))
                             (error "injected: the scan is cut short"))
                           (funcall fn node))
                         fn)
                     graph args))))
    (unwind-protect (funcall thunk)
      (setf (fdefinition 'graph-db:map-vertices) original))))

(test a-def-unique-build-cut-short-leaves-no-index
  "A scan that fails part way leaves no half-built constraint, and the
declaration builds it whole when it is evaluated again.  The :UNIQUE
slot's twin is A-LATE-UNIQUE-SLOT-BUILD-CUT-SHORT-LEAVES-NO-INDEX."
  (on-each-ucp-backend (g memory)
    (let ((name (%ucp-type "UCP-CUT-")))
      (%ucp-add name :k "a" :o "x")
      (%ucp-add name :k "b" :o "x")
      (flet ((declare-it () (eval `(def-unique ,name (k o) :ucp-graph))))
        (%ucp-with-scan-cut-short
         name (lambda () (signals error (declare-it))))
        (is (null (%ucp-index g name '(k o))) "memory ~S" memory)
        (declare-it)
        (is (= 2 (graph-db::uix-count (%ucp-index g name '(k o)))))
        (is-true (%ucp-refused-p name :k "a" :o "x"))))))

(test a-build-logs-what-it-leaves-out
  "A duplicate and a value whose key cannot be built are logged by node,
for a :UNIQUE slot built at an open and for a DEF-UNIQUE."
  (dolist (tuple '(nil t))
    (with-temp-directory (dir)
      (let* ((path (namestring dir)) (name (%ucp-type "UCP-LOG-"))
             (ids '()))
        (let ((g (%ucp-make-graph nil path)))
          (let ((*graph* g))
            (dolist (k '("a" "a" "boom"))
              (push (%ucp-add name :k k :o "x") ids)))
          (%ucp-close g nil))
        (if tuple
            (eval `(def-unique ,name (k o) :ucp-graph
                     :canonicalize (uq-boom-canon nil)))
            (%ucp-define name 'uq-boom-canon))
        (let* ((g nil)
               (text (%ucp-logged
                      (lambda () (setf g (%ucp-open-graph nil path))))))
          (unwind-protect
               (progn
                 (is (= 1 (graph-db::uix-count
                           (%ucp-index g name (if tuple '(k o) 'k)))))
                 (is (search "pre-existing duplicate key" text))
                 (is (search "keeping first" text))
                 (is (search "key build failed: canonicalizer refuses" text))
                 (dolist (id ids)
                   (is (search (graph-db::string-id id) text)
                       "~A not named, tuple ~S" (graph-db::string-id id)
                       tuple)))
            (%ucp-close g nil)
            (collect-garbage)))))))

(test a-commit-against-an-unbuilt-def-unique-is-logged
  "A declared constraint that is not enforcing says so."
  (with-ucp-graph (g nil)
    (let ((name (%ucp-type "UCP-UNBUILT-")))
      (eval `(def-unique ,name (k o) :ucp-graph))
      (graph-db::%unregister-unique-tuple-index g name '(k o))
      (let ((text (%ucp-logged (lambda () (%ucp-add name :k "a" :o "x")))))
        (is (search (format nil "~A.(K O) is not built" name) text)
            "~S" text)))))

;;; --- Rebuilds ------------------------------------------------------------

(defun %ucp-reopen-without-sidecar (path)
  "Open the closed store at PATH after removing its unique sidecar, so the
open rebuilds every unique index from the nodes."
  (delete-file (graph-db::unique-index-root-file path))
  (%ucp-open-graph nil path))

(test an-open-without-a-sidecar-rebuilds-around-duplicates
  "The first of two stored duplicates keeps the value, and the other is
logged; a deleted node holds nothing.  Each in both forms."
  (dolist (tuple '(nil t))
    (with-temp-directory (dir)
      (let* ((path (namestring dir)) (slot (if tuple '(k o) 'k))
             (probe (lambda (k) (if tuple (list k "x") k)))
             (name (%ucp-type "UCP-REBUILD-" nil :edge)))
        (let ((g (%ucp-make-graph nil path)))
          (let ((*graph* g))
            (flet ((add (k)
                     (with-transaction ()
                       (id (%ucp-make name :k k :o "x"
                                           :from (make-ucp-end)
                                           :to (make-ucp-end))))))
              (add "a") (add "a") (add "b")
              (let ((gone (add "c")))
                (with-transaction () (mark-deleted (lookup-edge gone))))))
          (%ucp-close g nil))
        (if tuple
            (eval `(def-unique ,name (k o) :ucp-graph))
            (%ucp-define name t :edge))
        (let* ((g nil)
               (text (%ucp-logged
                      (lambda ()
                        (setf g (%ucp-reopen-without-sidecar path))))))
          (unwind-protect
               (progn
                 (is (search "pre-existing duplicate key" text))
                 (is (= 2 (graph-db::uix-count (%ucp-index g name slot)))
                     "a once, b once and not c, tuple ~S" tuple)
                 (is-true (%ucp-holder g name slot (funcall probe "a")))
                 (is (null (%ucp-holder g name slot (funcall probe "c")))))
            (%ucp-close g nil)
            (collect-garbage)))))))

;;; --- A sidecar readable in part ------------------------------------------

(test an-open-on-a-partly-readable-sidecar-claims-nothing-twice
  "The indexes read before a record of an unknown shape stay, and the
rebuild runs over them: a value is held once, by its own node, and is
free once that node is deleted.  Each form, on each on-disk backend."
  (dolist (*index-backend* '(:skip-list :bplus-tree))
    (dolist (tuple '(nil t))
      (with-temp-directory (dir)
        (let* ((path (namestring dir)) (g nil) (id nil) (warned 0)
               (slot (if tuple '(k o) 'k))
               (value (if tuple '("a" "x") "a"))
               (name (%ucp-type "UCP-PARTLY-" (not tuple)))
               (file (graph-db::unique-index-root-file path)))
          (when tuple (eval `(def-unique ,name (k o) :ucp-graph)))
          (setf g (%ucp-make-graph nil path))
          (let ((*graph* g)) (setf id (%ucp-add name :k "a" :o "x")))
          (%ucp-close g nil)
          (let* ((records (cl-store:restore file))
                 (address (fifth (find name records :key #'first)))
                 (text nil))
            (cl-store:store (append records '((:from-the-future))) file)
            (setf text
                  (%ucp-logged
                   (lambda ()
                     (handler-bind
                         ((warning (lambda (w)
                                     (when (search "is unreadable"
                                                   (princ-to-string w))
                                       (incf warned))
                                     (muffle-warning w))))
                       (setf g (%ucp-open-graph nil path))))))
            (unwind-protect
                 (let* ((*graph* g) (uix (%ucp-index g name slot)))
                   (is (= 1 warned) "control: the rebuild ran")
                   (is (eql address
                            (graph-db::view-index-address
                             (graph-db::unique-index-skip-list uix)))
                       "control: over the index the sidecar named")
                   (is-false (search "duplicate key" text)
                             "~A, tuple ~S: ~A" *index-backend* tuple text)
                   (is (= 1 (graph-db::uix-count uix)))
                   (is (equalp id (%ucp-holder g name slot value)))
                   (is-true (%ucp-refused-p name :k "a" :o "x"))
                   (with-transaction () (mark-deleted (lookup-vertex id)))
                   (is (= 0 (graph-db::uix-count uix)))
                   (is-false (%ucp-refused-p name :k "a" :o "x")))
              (%ucp-close g nil)
              (collect-garbage))))))))

;; Graph names of their own: one with a DEF-UNIQUE and no :UNIQUE slot,
;; one with neither.
(eval-when (:load-toplevel :execute)
  (setf (gethash :ucp-tuple-graph *schema-node-metadata*) nil
        (gethash :ucp-plain-graph *schema-node-metadata*) nil))

(def-vertex ucp-tuple-only () ((k :initarg :k)) :ucp-tuple-graph)
(def-unique ucp-tuple-only (k) :ucp-tuple-graph)
(def-vertex ucp-plain () ((k :initarg :k)) :ucp-plain-graph)

(test an-open-without-a-sidecar-rebuilds-a-def-unique-alone
  "A DEF-UNIQUE with no :UNIQUE slot beside it is reason enough to
rebuild; a graph that declares no constraint gets no index."
  (flet ((built (graph-name type)
           ;; The indexes REBUILD-UNIQUE-INDEXES makes for one stored TYPE.
           (with-temp-directory (dir)
             (let ((g (make-graph graph-name (namestring dir)
                                  :buffer-pool-size 1000)))
               (unwind-protect
                    (let ((*graph* g))
                      (with-transaction () (%ucp-make type :k "a"))
                      (graph-db::drop-unique-indexes g)
                      (graph-db:rebuild-unique-indexes g)
                      (let ((reg (graph-db::unique-indexes g)))
                        (if reg (hash-table-count reg) 0)))
                 (close-graph g :snapshot-p nil)
                 (collect-garbage))))))
    (is (= 1 (built :ucp-tuple-graph 'ucp-tuple-only)))
    (is (= 0 (built :ucp-plain-graph 'ucp-plain)))))

(test regenerate-rebuilds-a-memory-graphs-indexes
  "REGENERATE-UNIQUE-INDEXES drops and rebuilds on both backends; a memory
index has no pages to free."
  (on-each-ucp-backend (g memory)
    (let ((slot (%ucp-type "UCP-REGEN-" t)) (tuple (%ucp-type "UCP-REGENT-")))
      (eval `(def-unique ,tuple (k o) :ucp-graph))
      (dolist (name (list slot tuple)) (%ucp-add name :k "a" :o "x"))
      (graph-db:regenerate-unique-indexes g)
      (dolist (name (list slot tuple))
        (is-true (%ucp-refused-p name :k "a" :o "x")
                 "~A, memory ~S" name memory)))))

;;; --- The image and the sidecar -------------------------------------------

(test an-image-record-without-its-slot-is-rebuilt
  "A memory image from before GH #107 names no slot for a DEF-UNIQUE: the
load warns and skips it, and the open's install builds it."
  (with-ucp-graph (g t)
    (let ((name (%ucp-type "UCP-NOSLOT-")))
      (eval `(def-unique ,name (k o) :ucp-graph))
      (let ((id (%ucp-add name :k "a" :o "x"))
            (graph-db::*memory-image-unique-loaded* nil))
        (graph-db::%unregister-unique-tuple-index g name '(k o))
        (signals warning
          (graph-db::%load-unique-indexes
           g `((,name nil nil :local ((("a" "x") ,id))))))
        (handler-bind ((warning #'muffle-warning))
          (graph-db::%load-unique-indexes
           g `((,name nil nil :local ((("a" "x") ,id))))))
        (is-true graph-db::*memory-image-unique-loaded*)
        (is (null (%ucp-index g name '(k o))))
        (graph-db::install-unique-tuple-constraints g)
        (is-true (%ucp-refused-p name :k "a" :o "x"))))))

(test an-index-that-cannot-be-reclaimed-does-not-stop-the-open
  "A withdrawn constraint whose pages cannot be freed is warned of; the
open goes on and its record is gone."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (file (graph-db::unique-index-root-file path))
           (name (%ucp-type "UCP-RECLAIM-" t)) (kept (%ucp-type "UCP-KEPT-" t)))
      (let ((g (%ucp-make-graph nil path)))
        (let ((*graph* g))
          (%ucp-add name :k "a")
          (%ucp-add kept :k "a"))
        (%ucp-close g nil))
      ;; Withdrawn, and its record names no index backend there is.
      (%ucp-define name nil)
      (cl-store:store
       (mapcar (lambda (r)
                 (if (eq name (first r))
                     (append (butlast r) '(:no-such-backend))
                     r))
               (cl-store:restore file))
       file)
      (let* ((warned nil)
             (g (handler-bind
                    ((warning (lambda (w)
                                (when (search "could not reclaim retired"
                                              (princ-to-string w))
                                  (push (princ-to-string w) warned))
                                (muffle-warning w))))
                  (%ucp-open-graph nil path))))
        (unwind-protect
             (let ((*graph* g))
               (is (= 1 (length warned)))
               (is (search (format nil "~A.K" name) (or (first warned) "")))
               (is-false (find name (cl-store:restore file) :key #'first))
               (is-true (%ucp-refused-p kept :k "a")
                        "the record after it was still restored"))
          (%ucp-close g nil)
          (collect-garbage))))))

;;; --- Defects the triage found --------------------------------------------

(defun %ucp-uncommitted (name &rest args)
  "A NAME made in a transaction that was rolled back."
  (let ((node nil))
    (handler-case (with-transaction ()
                    (setf node (apply #'%ucp-make name args))
                    (error "undo"))
      (simple-error () node))))

(test a-read-or-a-check-creates-no-index
  "UNIQUE-LOOKUP and VALIDATE-WRITES hold no lock, so an index either made
could be published over the one a first commit had just claimed in.
Neither makes one; both still answer for what is not committed (GH #650)."
  (on-each-ucp-backend (g memory)
    (let* ((name (%ucp-type "UCP-NOCREATE-" t))
           (nodes (list (%ucp-uncommitted name :k "a")
                        (%ucp-uncommitted name :k "a"))))
      (flet ((unique-violations (nodes)
               (count :unique
                      (validation-report-violations
                       (validate-writes
                        g (mapcar (lambda (n) (list :create n)) nodes)))
                      :key #'first)))
        (is (null (%ucp-holder g name 'k "a")))
        (is (= 0 (unique-violations (last nodes))))
        (is (= 1 (unique-violations nodes)) "two of one value, no index")
        (with-transaction ()
          (let ((own (%ucp-make name :k "b")))
            (is (equalp (id own) (%ucp-holder g name 'k "b"))))
          (is (null (%ucp-index g name 'k)))
          (rollback))
        (is (null (%ucp-index g name 'k)) "memory ~S" memory)
        (let ((id (%ucp-add name :k "a")))
          (is (equalp id (%ucp-holder g name 'k "a")))
          (is (= 1 (unique-violations (last nodes))))
          (is-true (%ucp-refused-p name :k "a")))
        (unless memory
          (is-true (find name (cl-store:restore
                               (graph-db::unique-index-root-file
                                (graph-db::location g)))
                         :key #'first)
                   "the first commit saved the root (GH #520)"))))))

(test a-first-commit-resolves-a-spec-once
  "A constraint with no index yet is resolved once for the whole check,
not once a node: a LAMBDA spec is compiled each time (GH #650)."
  (on-each-ucp-backend (g memory)
    (let* ((name (%ucp-type "UCP-ONCE-" '%ucp-trim)) (calls 0)
           (original (fdefinition
                      'graph-db::%resolve-unique-canonicalizer)))
      (setf (fdefinition 'graph-db::%resolve-unique-canonicalizer)
            (lambda (spec) (incf calls) (funcall original spec)))
      (unwind-protect
           (with-transaction ()
             (dotimes (i 5) (%ucp-make name :k (format nil "~D" i))))
        (setf (fdefinition 'graph-db::%resolve-unique-canonicalizer)
              original))
      (is (= 2 calls) "once to check, once to build: ~D, memory ~S"
          calls memory)
      (is-true (%ucp-refused-p name :k " 4 ")))))

(test regenerate-keeps-a-constraint-whose-type-is-empty
  "A DEF-UNIQUE with no node of its type is built again, empty, and goes
on enforcing (GH #651)."
  (on-each-ucp-backend (g memory)
    (let ((tuple (%ucp-type "UCP-EMPTYT-")) (slot (%ucp-type "UCP-EMPTY-" t)))
      (eval `(def-unique ,tuple (k o) :ucp-graph))
      (graph-db:regenerate-unique-indexes g)
      (dolist (name (list tuple slot))
        (is-true (%ucp-index g name (if (eq name tuple) '(k o) 'k)))
        (is-false (%ucp-refused-p name :k "a" :o "x"))
        (is-true (%ucp-refused-p name :k "a" :o "x")
                 "~A, memory ~S" name memory)))))

(defun %ucp-mixin-alone (slot-options)
  "The name of a fresh mix-in with a slot M, not finalized."
  (let ((mixin (uq-fresh-class-name "UCP-MIXIN-")))
    (eval `(defclass ,mixin () ((m :initarg :m ,@slot-options))
             (:metaclass graph-db::node-class)))
    mixin))

(defun %ucp-mixin (slot-options)
  "The names of a fresh mix-in with a slot M, and a type inheriting it."
  (let ((mixin (%ucp-mixin-alone slot-options))
        (name (uq-fresh-class-name "UCP-MIXED-")))
    (eval `(def-vertex ,name (,mixin) () :ucp-graph))
    (values mixin name)))

(test a-class-nothing-has-finalized-describes-no-constraint
  "Its slots cannot be read yet: both descriptor lists are empty, not an
error, until it is finalized."
  (with-ucp-graph (g nil)
    (dolist (tuple '(nil t))
      (let* ((mixin (%ucp-mixin-alone (unless tuple '(:unique t))))
             (class (find-class mixin)))
        (when tuple (eval `(def-unique ,mixin (m) :ucp-graph)))
        (flet ((described ()
                 (if tuple
                     (graph-db::class-unique-tuple-specs class g)
                     (graph-db::class-unique-slots class))))
          (is (null (described)) "tuple ~S" tuple)
          (is-false (graph-db::class-finalized-p class))
          (graph-db::%finalized-precedence-list class)
          (is (= 1 (length (described))) "tuple ~S" tuple))))))

(test a-lookup-through-a-mixin-nothing-has-finalized
  "A constraint declared on a mix-in is read through it, in both forms,
though no one has finalized it; a class that cannot be finalized has no
constraint to read (GH #654)."
  (on-each-ucp-backend (g memory)
    (dolist (tuple '(nil t))
      (multiple-value-bind (mixin name)
          (%ucp-mixin (unless tuple '(:unique t)))
        (when tuple (eval `(def-unique ,mixin (m) :ucp-graph)))
        (let ((id (%ucp-add name :m "a")))
          (is-false (graph-db::class-finalized-p (find-class mixin))
                    "control, tuple ~S" tuple)
          (is (equalp id (%ucp-holder g mixin 'm "a")) "tuple ~S" tuple)
          (is (null (%ucp-holder g mixin 'm "b"))))))
    (let ((name (uq-fresh-class-name "UCP-FORWARD-")))
      (eval `(defclass ,name (,(uq-fresh-class-name "UCP-MISSING-"))
               ((m :initarg :m :unique t))
               (:metaclass graph-db::node-class)))
      (signals query-precondition-error (unique-lookup g name 'm "a")))))

(defparameter *ucp-equal-by-value*
  (list (list (lambda () (local-time:unix-to-timestamp 1000))
              (lambda () (local-time:unix-to-timestamp 1000))
              (lambda () (local-time:unix-to-timestamp 1001)))
        (list (lambda () (uuid:make-uuid-from-string
                          "6ba7b810-9dad-11d1-80b4-00c04fd430c8"))
              (lambda () (uuid:make-uuid-from-string
                          "6ba7b810-9dad-11d1-80b4-00c04fd430c8"))
              (lambda () (uuid:make-uuid-from-string
                          "6ba7b811-9dad-11d1-80b4-00c04fd430c8")))
        (list (constantly 5) (constantly 5.0d0) (constantly 5.5d0))
        (list (lambda () (list "a" (local-time:unix-to-timestamp 1000)))
              (lambda () (list "a" (local-time:unix-to-timestamp 1000)))
              (lambda () (list "b" (local-time:unix-to-timestamp 1000)))))
  "Makers of a value, one equal to it that is not EQUAL, and another.")

(test a-lookup-finds-a-value-a-commit-would-refuse
  "UNIQUE-LOOKUP compares by value, as the commit does: timestamps, uuids
and numbers of two types, in a slot or a tuple, committed or the open
transaction's own (GH #652)."
  (on-each-ucp-backend (g memory)
    (let ((graph-db::*cache-enabled* nil))
      (loop
        for (stored same other) in *ucp-equal-by-value*
        do (dolist (tuple '(nil t))
             (let* ((name (%ucp-type "UCP-VALUE-" (not tuple)))
                    (slot (if tuple '(k o) 'k))
                    (note (format nil "~S, tuple ~S, memory ~S"
                                  (funcall stored) tuple memory)))
               (when tuple (eval `(def-unique ,name (k o) :ucp-graph)))
               (flet ((holder (maker)
                        (%ucp-holder g name slot
                                     (if tuple
                                         (list (funcall maker) "x")
                                         (funcall maker)))))
                 (with-transaction ()
                   (let ((own (%ucp-make name :k (funcall stored) :o "x")))
                     (is (equalp (id own) (holder same)) "own ~A" note)
                     (is (null (holder other)) "own ~A" note)))
                 (is-true (%ucp-refused-p name :k (funcall same) :o "x")
                          "control: a commit refuses it, ~A" note)
                 (is-true (holder same) "~A" note)
                 (is (null (holder other)) "~A" note))))))
    (let* ((name (%ucp-type "UCP-VALUEP-" t))
           (at (local-time:unix-to-timestamp 1000)))
      (%ucp-add name :k (local-time:unix-to-timestamp 1000))
      (is (= 1 (length (eval `(select-flat (?n)
                                (find-by-unique ?n ,name k ,at)))))))))

(defparameter *ucp-equalp-values*
  '(("Foo" "fOO" "Fo")
    (#\a #\A #\b)
    (("Foo" 1) ("foo" 1.0d0) ("foo" 2))
    (#("Foo" #\a) #("foo" #\A) #("foo" #\b))
    (5 5.0d0 6))
  "A value, one EQUALP to it, and one that is not.")

(test unique-equalp-compares-as-equalp-does
  "On disk as in memory, across transactions and within one, and in a
lookup (GH #653)."
  (on-each-ucp-backend (g memory)
    (loop
      for (a same other) in *ucp-equalp-values*
      for note = (format nil "~S ~S, memory ~S" a same memory)
      do (let* ((name (%ucp-type "UCP-EQUALP-" 'equalp))
                (id (%ucp-add name :k a)))
           (is-true (%ucp-refused-p name :k same) "~A" note)
           (is (equalp id (%ucp-holder g name 'k same)) "~A" note)
           (is (null (%ucp-holder g name 'k other)) "~A" note)
           (is-false (%ucp-refused-p name :k other) "~A" note)
           (is (equalp a (slot-value (lookup-vertex id) 'k))
               "the stored value is left as it was, ~A" note))
         (let ((name (%ucp-type "UCP-EQUALP1-" 'equalp)))
           (signals unique-constraint-violation
             (with-transaction ()
               (%ucp-make name :k a)
               (%ucp-make name :k same)))))))

(defun %ucp-sidecar-at-each-free (file thunk)
  "Call THUNK; the owners the unique sidecar FILE named each time an
index's pages were freed, as a list of lists."
  (let ((original (fdefinition 'graph-db::delete-view-index)) (seen '()))
    (setf (fdefinition 'graph-db::delete-view-index)
          (lambda (&rest args)
            (push (mapcar #'first (cl-store:restore file)) seen)
            (apply original args)))
    (unwind-protect (progn (funcall thunk) seen)
      (setf (fdefinition 'graph-db::delete-view-index) original))))

(test an-equalp-index-from-before-the-fix-is-rebuilt-once
  "The sidecar of an older store says EQUALP over keys that are not
folded.  The open builds that index again, keeping the first of two
values that now collide, and the next open restores it (GH #653).  The
record goes before its pages do (GH #520)."
  (with-temp-directory (dir)
    (let* ((path (namestring dir)) (g nil)
           (file (graph-db::unique-index-root-file path))
           (name (%ucp-type "UCP-OLDEQUALP-" t)))
      (let ((g (%ucp-make-graph nil path)))
        (let ((*graph* g))
          (dolist (k '("Foo" "Bar" "bar")) (%ucp-add name :k k)))
        (%ucp-close g nil))
      (cl-store:store (mapcar (lambda (r)
                                (if (eq name (first r))
                                    (substitute 'equalp t r :count 1)
                                    r))
                              (cl-store:restore file))
                      file)
      (%ucp-define name 'equalp)
      (%uq-recording-slot-builds (built)
        (dolist (first-open '(t nil))
          (setf (built) nil)
          (let ((freed (%ucp-sidecar-at-each-free
                        file
                        (lambda () (setf g (%ucp-open-graph nil path))))))
            (unwind-protect
                 (let ((*graph* g))
                   (is (= (if first-open 1 0) (length freed)))
                   (is-false (member name (first freed)))
                   (is (eq first-open (and (member name (built)) t)))
                   (is (= 2 (graph-db::uix-count (%ucp-index g name 'k))))
                   (is-true (%ucp-holder g name 'k "foo"))
                   (is-true (%ucp-refused-p name :k "FOO"))
                   (is-true (%ucp-refused-p name :k "BAR")))
              (%ucp-close g nil)
              (collect-garbage))))))))

(test an-equalp-index-in-an-older-image-is-rebuilt
  "The memory image's twin (GH #653)."
  (with-ucp-graph (g t)
    (let* ((name (%ucp-type "UCP-OLDIMAGE-" 'equalp))
           (id (%ucp-add name :k "Foo"))
           (graph-db::*memory-image-unique-loaded* nil))
      (graph-db::%unregister-unique-tuple-index g name 'k)
      (graph-db::%load-unique-indexes
       g `((,name k equalp :local (("Foo" ,id)))))
      (is (null (%ucp-index g name 'k)))
      (graph-db::install-unique-slot-constraints g)
      (is (equalp id (%ucp-holder g name 'k "foo")))
      (is-true (%ucp-refused-p name :k "FOO")))))
