(in-package :graph-db)

;; Defined in later-loaded files (unique-constraint / index / value-constraint);
;; declared here so the %COMMIT / APPLY-TRANSACTION hooks below compile
;; without a forward-reference warning.
(declaim (ftype (function (t t) t)
                validate-unique-constraints apply-tx-writes-to-unique-indexes
                apply-tx-writes-to-secondary-indexes
                apply-tx-writes-to-count-indexes
                validate-value-constraints validate-cardinality-constraints
                validate-domain-range-constraints))
;; write-plan.lisp (GH #10043).
(declaim (ftype (function (t t t) t) plan-writes)
         (ftype (function (t) t) withdraw-plan write-plan-writes
                write-plan-views write-plan-spatial write-plan-unique
                write-plan-secondary write-plan-counts))
;; view-plan.lisp (GH #10043).
(declaim (ftype (function (t t &key (:check-p t)) t) plan-view-writes)
         (ftype (function (t t) t) store-view-plans))
;; count-journal.lisp (GH #521).
(declaim (ftype (function (t t t) t)
                prepare-count-pass finish-count-pass count-replay-mode))

;; *TRANSACTION* is defvar'd in globals.lisp: vertex.lisp, edge.lisp and
;; primitive-node.lisp read it and compile before this file (GH #439).

(defvar *commit-validators* '()
  "Functions of (TX GRAPH), run in %COMMIT's manager-locked pre-durability
region after the built-in validators.  The seam an OPTIONAL subsystem's
constraint family plugs into -- the spacetime substrate's membership
disjointness registers here (GH #157 4b) -- mirroring
*NODE-TYPE-DEFINITION-HOOKS* (schema.lisp).  A validator that signals
aborts the commit before anything is journaled; it MUST be pure reads
plus signalling, and should read tx state through MAKE-COMMIT-VIEW.")
(defvar *after-commit-hooks* '()
  "Functions of one argument, the committed TX, called by
CALL-WITH-TRANSACTION once its retry loop has returned a committed
transaction: after %COMMIT and CLEANUP-TRANSACTION, outside the
*TRANSACTION* binding and outside every lock, on the committing thread.
Not called when the body unwound or the commit was refused.  A hook may
open a transaction of its own.  The seam forward rule evaluation plugs
into (graph-db/rules, forward-rules design §6).  A signal from a hook
propagates to WITH-TRANSACTION's caller after the commit is durable.")
(defvar *quiesced-store-closing-p* nil
  "Bound T only in the detaching thread's dynamic extent, while
DETACH-STORE's own CLOSE-GRAPH runs its post-quiesce snapshot scan.  Lets
that one internal PIN-READ-EPOCH through despite ACCEPTING-P being
non-T, without opening the door to any other caller -- the binding is
thread-local, so a concurrent thread still sees the refusal.  Checked
only by PIN-READ-EPOCH: CLOSE-GRAPH's snapshot path (BACKUP via
MAP-VERTICES/MAP-EDGES) takes read pins, never a transaction, so
CREATE-TRANSACTION has no matching bypass (GH #170).")
(defvar *end-of-transaction-action* '%commit)
(defparameter *maximum-transaction-attempts* 8
  "The number of times a transaction is retried after failing
  validation before it is forced to run within an exclusive lock.")
(defparameter *add-to-indexes-unless-present-p* nil
  "When true, add nodes to the type indexes with a check for
  unqiueness in the index. Needed when potentially recovering from a
  transaction multiple times, e.g. if the recovery crashes and has to
  be restarted.")
(defvar *count-replay* nil
  "How the apply of one logged transaction settles the count indexes:
:SKIP, :SET-AGAIN, :PLAN or :STALE, bound by RECOVER-TRANSACTIONS from
COUNT-REPLAY-MODE; NIL outside a replay and where the count journal is
not trusted (GH #521, count-journal.lisp).")
(defvar *count-pass-hook* nil
  "When non-NIL, a function of one argument called at each point of an
apply's count work: :BEFORE-JOURNAL, :JOURNAL-CLEARED,
:JOURNAL-HALF-WRITTEN, :JOURNAL-WRITTEN, the index of each key set,
:AFTER-SETS.  For tests that stop an apply there (GH #521).")

;;; Psyching-out set-byte

(defmethod set-byte ((array array) offset byte)
  (setf (aref array offset) byte))

(defmethod get-byte ((array array) offset)
  (aref array offset))

;; Batched counterparts so the head codecs' single SET-BYTES/GET-BYTES also work
;; when the "file" is a plain byte array (the .txn transaction buffer and the
;; codec round-trip tests), not just an mmap'd file.
(defmethod set-bytes ((array array) vec offset length)
  (replace array vec :start1 offset :end1 (+ offset length) :start2 0 :end2 length)
  vec)

(defmethod get-bytes ((array array) offset length)
  (let ((vec (make-byte-vector length)))
    (replace vec array :start2 offset :end2 (+ offset length))
    vec))

(defmethod serialize-uint64 ((array array) int offset)
  (setf (aref array (+ offset 0)) (ldb (byte 8  0) int))
  (setf (aref array (+ offset 1)) (ldb (byte 8  8) int))
  (setf (aref array (+ offset 2)) (ldb (byte 8 16) int))
  (setf (aref array (+ offset 3)) (ldb (byte 8 24) int))
  (setf (aref array (+ offset 4)) (ldb (byte 8 32) int))
  (setf (aref array (+ offset 5)) (ldb (byte 8 40) int))
  (setf (aref array (+ offset 6)) (ldb (byte 8 48) int))
  (setf (aref array (+ offset 7)) (ldb (byte 8 56) int)))

;;; Object sets keep track of transaction read sets and write sets to
;;; aid in validating transactions.
;;;
;;; Initial implementation as a hash table is for simplicity. Many
;;; other data structures can be used for performance if needed.
(defgeneric make-object-set (initial-contents))
(defgeneric object-set-count (set))
(defgeneric object-set-list (set))

(defgeneric add-to-object-set (object set))
(defgeneric object-set-member-p (object set))
(defgeneric call-for-object-set-objects (fun set))

(defmacro do-object-set ((object set) &body body)
  `(block nil
     (call-for-object-set-objects (lambda (,object) ,@body)
                                  ,set)))

(defgeneric object-sets-intersect-p (set1 set2)
  (:method (set1 set2)
    (do-object-set (object set1)
      (when (object-set-member-p object set2)
        (return t)))))

(defclass object-set ()
  ((table
    ;; Validation reads object-sets from other threads; CCL requires :shared t,
    ;; and ECL needs the same guard where it supports it (GH #101).
    :initform (make-id-table #+ccl :synchronized #+ccl t
                              #+ecl :synchronized #+ecl t)
    :reader table)))

(defmethod object-set-list ((set object-set))
  (alexandria:hash-table-values (table set)))

(defmethod object-set-count ((set object-set))
  (hash-table-count (table set)))

(defmethod print-object ((set object-set) stream)
  (print-unreadable-object (set stream :type t)
    (cond ((plusp (object-set-count set))
           (format stream "[~{~A~^ ~}]" (object-set-list set)))
          (t
           (format stream "empty")))))

(defmethod make-object-set (initial-contents)
  (let ((set (make-instance 'object-set)))
    (dolist (object initial-contents set)
      (add-to-object-set object set))))

(defmethod add-to-object-set (object (set object-set))
  (setf (gethash (id object) (table set)) object))

(defmethod object-set-member-p (object (set object-set))
  (nth-value 1 (gethash (id object) (table set))))

(defmethod call-for-object-set-objects (fun (set object-set))
  (maphash (lambda (key object)
             (declare (ignore key))
             (funcall fun object))
           (table set)))


;;; Transaction conditions
(define-condition validation-conflict (error)
  ((transaction
    :initarg :transaction
    :reader validation-conflict-transaction)))

(define-condition no-transaction-in-progress (error) ())

(define-condition attach-with-active-transactions (error)
  ;; Attaching mid-transaction poisons the overlap window (GH #168 review):
  ;; a transaction already holding a low START-TX-ID would get a raised
  ;; FINISH-TX-ID, so OVERLAPPING-TRANSACTIONS spuriously returns every
  ;; committed transaction and VALIDATE conflicts on all of them.
  ((graph :initarg :graph :reader attach-with-active-transactions-graph))
  (:report (lambda (condition stream)
             (format stream "Cannot attach ~A to a system clock: it has ~
in-flight transactions. Attach only a quiescent store."
                     (graph-name (attach-with-active-transactions-graph
                                  condition))))))

(define-condition store-not-accepting-error (error)
  ;; ACCEPTING-P states: T (all), :READ-ONLY (pins/reads yes, txns no),
  ;; :OPENING (same admit-pins/refuse-txns shape, for OPEN-GRAPH's own
  ;; mid-open window -- GH #170 review round 3), :DETACHING/:SWAPPING
  ;; (nothing new).  REASON mirrors the flag, except :READ-ONLY reports
  ;; as :SHADOW-LOAD -- the human-facing name for the state Task 2's
  ;; shadow window puts the store in (GH #170).
  ((name :initarg :name :reader store-not-accepting-name)
   (reason :initarg :reason :reader store-not-accepting-reason))
  (:report (lambda (condition stream)
             (format stream "Store ~S is not accepting new work (~S)."
                     (store-not-accepting-name condition)
                     (store-not-accepting-reason condition)))))

(define-condition detach-drain-timeout (error)
  ;; ACCEPTING-P is restored to whatever it was BEFORE this quiesce call,
  ;; not hardcoded T -- a timeout during an already-non-accepting window
  ;; (e.g. SHADOW-STORE's :READ-ONLY) must not silently lift it (GH #170,
  ;; review finding C1).
  ((name :initarg :name :reader detach-timeout-name)
   (seconds :initarg :seconds :reader detach-timeout-seconds))
  (:report (lambda (condition stream)
             (format stream "Store ~S did not drain within ~D second~:P; ~
detach aborted and the store resumes its prior accepting state."
                     (detach-timeout-name condition)
                     (detach-timeout-seconds condition)))))

(define-condition epoch-lease-exhausted (error)
  ;; A shadow store's leased range is [START, END) -- see EPOCH-LEASE in
  ;; graph-class.lisp.  Signalled instead of silently falling through to
  ;; the clock/counter, which would collide with the live store's ids
  ;; (GH #170).
  ((name :initarg :name :reader epoch-lease-exhausted-name)
   (end :initarg :end :reader epoch-lease-exhausted-end))
  (:report (lambda (condition stream)
             (format stream "Store ~S exhausted its leased epoch range ~
(end ~D)." (epoch-lease-exhausted-name condition)
                     (epoch-lease-exhausted-end condition)))))

(define-condition no-transaction-in-progress-warning (warning) ()
  (:report
   (lambda (condition stream)
     (declare (ignore condition))
     (format stream "No transaction in progress; copy cannot be saved"))))

(define-condition modifying-non-copy (error)
  ((node
    :initarg :node
    :reader modifying-non-copy-node))
  (:report (lambda (condition stream)
             (format stream "Modifying ~A without copying first"
                     (modifying-non-copy-node condition)))))

(define-condition mutating-unregistered-node (error)
  ((node
    :initarg :node
    :reader mutating-unregistered-node-node)
   (slot
    :initarg :slot
    :reader mutating-unregistered-node-slot))
  (:report
   (lambda (condition stream)
     (format stream
             "Cannot write persistent slot ~A of ~A: this transaction may ~
              write only a node it created, or a COPY it registered.  A node ~
              from LOOKUP-* is the shared cached instance -- COPY it inside ~
              the transaction, SETF the copy, then SAVE it."
             (mutating-unregistered-node-slot condition)
             (mutating-unregistered-node-node condition)))))

(define-condition copying-uncommitted-node (error)
  ((node
    :initarg :node
    :reader copying-uncommitted-node-node))
  (:report
   (lambda (condition stream)
     (format stream
             "Cannot COPY ~A: it was created in this transaction, so it has no ~
              committed version to update against.  SETF its slots directly -- ~
              a node you created is writable without a copy."
             (copying-uncommitted-node-node condition)))))

(define-condition as-of-refused (error)
  ((graph :initarg :graph :reader as-of-refused-graph)
   (epoch :initarg :epoch :reader as-of-refused-epoch)
   (reason :initarg :reason :reader as-of-refused-reason))
  (:documentation "An as-of read the store cannot answer (GH #115, spec
§2.2).  REASON: :FUTURE-EPOCH, :READ-WRITE-TRANSACTION, :SNAPSHOT-ACTIVE,
:UNTYPED-SCAN or :NO-VERSION-HISTORY.")
  ;; :NO-VERSION-HISTORY can fire with no graph at all, or with a bare
  ;; graph whose GRAPH-NAME is still unbound, so name it only when it is
  ;; safe to read -- printing the condition must never signal (GH #115).
  ;; TYPE-OF, not the object: PRINT-OBJECT on a graph reads GRAPH-NAME
  ;; too (graph-class.lisp), so printing it would signal in that case.
  (:report (lambda (c s)
             (let ((g (as-of-refused-graph c)))
               (format s "as-of ~A refused on ~A: ~A"
                       (as-of-refused-epoch c)
                       (cond ((null g) g)
                             ((slot-boundp g 'graph-name) (graph-name g))
                             (t (type-of g)))
                       (as-of-refused-reason c))))))

;;; Transaction manager
(defgeneric create-transaction (transaction-manager
                                &key allow-read-only start-epoch class
                                initargs))
(defgeneric cleanup-transaction (transaction))

(defgeneric graph (object)
  (:documentation
   "Return the associated graph of OBJECT."))

(defgeneric overlapping-transactions (transaction transaction-manager)
  (:documentation
   "Return a list of committed transactions that may affect
   TRANSACTION."))

(defgeneric transaction-lock (transaction))

(defgeneric call-with-transaction-lock (transaction fun)
  (:method (transaction fun)
    ;; TODO: This can have a coarse lock during recovery and fine
    ;; locks during normal use
    (with-write-lock ((transaction-lock transaction))
      (funcall fun))))

(defmacro with-transaction-lock ((transaction) &body body)
  `(call-with-transaction-lock ,transaction
                               (lambda ()
                                 ,@body)))

;;; Transactions
(defgeneric transaction-manager (object)
  (:documentation
   "Return the transaction manager of OBJECT."))

(defgeneric state (transaction))
(defgeneric (setf state) (transaction new-value))

(defgeneric sequence-number (transaction))
(defgeneric (setf sequence-number) (transaction new-value))

(defgeneric read-set (transaction))
(defgeneric create-set (transaction))
(defgeneric write-set (transaction))

(defgeneric local-cache (transaction))
(defgeneric graph-cache (transaction))

(defgeneric lookup-object (id table transaction graph)
  (:method (id table (transaction null) graph)
    ;; No read-write transaction: a read-only snapshot of GRAPH, if one is
    ;; active, resolves the read (GH #53).
    (let ((snapshot (and *read-snapshots* (gethash graph *read-snapshots*))))
      (when snapshot
        (return-from lookup-object (lookup-object id table snapshot graph))))
    ;; Non-transactional read: pin the read epoch so the reaper retains whatever
    ;; version we observe.  If this is a STANDALONE lookup (no enclosing pin), the
    ;; node escapes our pin, so materialize its bytes now (the lhash value-
    ;; finalizer used to do this under the bucket lock).  If we are nested in a
    ;; pinned scan, that scan already protects the node and handles escape, so we
    ;; leave the data lazy.  Transactional reads -- the other method -- are
    ;; covered by the transaction's own start-tx-id.
    (let ((standalone (not *read-pinned-p*)))
      (with-read-pin (graph)
        ;; Bind *GRAPH* to GRAPH so the vertex/edge value-deserializer
        ;; (DESERIALIZE-VERTEX-HEAD / -EDGE-HEAD) resolves the stored type-id ->
        ;; CLASS against THIS graph's schema, and the escape-materialization below
        ;; reads THIS graph's heap -- even when LOOKUP-VERTEX is called with an
        ;; explicit :GRAPH while ambient *GRAPH* is a different graph.  type-ids
        ;; are per-graph, so without this a cross-graph read materializes the wrong
        ;; class.  MAP-VERTICES / MAP-EDGES already bind *GRAPH* around their scans
        ;; for exactly this reason; LOOKUP-OBJECT was the gap (issue #53, reachable).
        (let ((*graph* graph))
          (let ((node (lookup-node table id graph)))
            (when (and standalone (node-p node))
              (ensure-node-bytes node graph))
            node)))))
  (:method (id table transaction (graph t))
    ;; A read-write transaction is single-graph (GH #53).
    (let ((txn-graph (graph transaction)))
      (unless (eq graph txn-graph)
        (error 'cross-graph-transaction-error
               :node id :transaction-graph txn-graph :node-graph graph)))
    (let* ((local-cache (local-cache transaction))
           (graph-cache (graph-cache transaction))
           ;; GH #408 layer 1: the transaction's own write of ID sits in
           ;; LOCAL-CACHE and answers first; with *READ-OWN-WRITES* NIL
           ;; (underneath a commit view, spec §4.6) it is passed over
           ;; and left in place.
           (own (and (not *read-own-writes*)
                     (%own-write-id-p transaction id))))
      (let ((local (and (not own) (gethash id local-cache))))
        (if local
            local
            (let ((value (or (gethash id graph-cache)
                             ;; Same per-graph type-id resolution as the null-txn
                             ;; method: bind *GRAPH* to the graph LOOKUP-NODE reads
                             ;; so the value-deserializer picks the right schema.
                             (let ((*graph* (graph transaction)))
                               (lookup-node table id (graph transaction))))))
              (when value
                ;; P4: resolve the version visible at this transaction's snapshot
                ;; (commit-epoch < start-tx-id).  The resolved (possibly archived)
                ;; version is cached only in the txn-private local-cache, so reads
                ;; are repeatable within the transaction.  Validation keys the
                ;; read-set by id, so OCC is unaffected.
                (when *snapshot-reads-p*
                  (multiple-value-bind (v oldest)
                      (resolve-version-at-epoch value (graph transaction)
                                                (start-tx-id transaction))
                    (setq value (or v (%as-of-unresolved transaction
                                                         oldest)))))
                (when value
                  ;; GH #92: a scan opting out of serializability against
                  ;; what it visits (MAP-VERTICES/MAP-EDGES :RECORD-READS
                  ;; NIL) skips the read-set -- validation never sees the
                  ;; visit, so a concurrent write to a scanned node no
                  ;; longer forces the retry->global-lock cliff.  The
                  ;; local-cache entry is unconditional: repeatable reads
                  ;; within the transaction are consistency, not
                  ;; validation.  Snapshot reads stay MVCC-consistent
                  ;; either way.
                  (when *record-reads*
                    (add-to-object-set value (read-set transaction)))
                  (unless own
                    (setf (gethash id local-cache) value))
                  value))))))))

(defun %own-write-id-p (tx id)
  "True when TX's create-set or write-set holds ID (GH #408)."
  (or (nth-value 1 (gethash id (table (create-set tx))))
      (nth-value 1 (gethash id (table (write-set tx))))))

(declaim (ftype function %own-writes-add)) ; tx-overlay.lisp

(defun %note-own-write (write tx)
  "Make WRITE's node -- which TX just created, saved or deleted -- what
TX's own reads of its id return (GH #408 layer 1), and add WRITE to the
overlay when one is in use (GH #658)."
  (let ((own (%overlay-slot tx)))
    (setf (gethash (id write) (local-cache tx)) (node write))
    (when own (%own-writes-add own write))))

(defgeneric write-object (object transaction))

(defgeneric writes (transaction)
  (:method (transaction)
    (append (object-set-list (create-set transaction))
            (object-set-list (write-set transaction)))))

(defgeneric write-count (transaction)
  (:method (transaction)
    (+ (object-set-count (create-set transaction))
       (object-set-count (write-set transaction)))))

(defgeneric (setf writes) (new-value transaction))

(defgeneric validate (transaction)
  (:method (transaction)
    (let ((write-set (write-set transaction))
          (read-set (read-set transaction)))
      (or (zerop (object-set-count write-set))
          (loop for other-transaction in (overlapping-transactions
                                          transaction
                                          (transaction-manager transaction))
             ;; BACKWARD validation, against transactions that COMMITTED during
             ;; this one's lifetime -- the only population OVERLAPPING-TRANSACTIONS
             ;; returns.  Two conflicts matter:
             ;;   write/write -- a lost update;
             ;;   read/write  -- this transaction read a value the other has since
             ;;                  overwritten, so its reads are stale (#73).
             never (object-sets-intersect-p write-set
                                            (write-set other-transaction))
             never (object-sets-intersect-p read-set
                                            (write-set other-transaction)))))))

;;; NOTE on a clause that used to live in VALIDATE and was removed (GH #92):
;;;
;;;   never (object-sets-intersect-p write-set (read-set other-transaction))
;;;
;;; That is FORWARD validation -- "am I about to invalidate someone?" -- and
;;; forward validation is only meaningful against transactions that are still
;;; ACTIVE and can therefore still be invalidated.  OVERLAPPING-TRANSACTIONS
;;; returns COMMITTED transactions only, and a committed transaction is finished
;;; and immutable: nothing written now can invalidate it, and its own reads were
;;; validated at its commit.  Since it committed first the serial order is
;;; other < this, so `other read the old value, this writes the new one' is an
;;; ordinary read-then-write dependency and is serializable.
;;;
;;; So it never prevented an anomaly; it only caused retries.  Demonstrated: T2
;;; reads X and writes Y and commits; T1, started earlier, then writes X -- a
;;; node T2 only READ.  T1 needed 2 attempts with the clause and 1 without.
;;; Retries are not free here -- *MAXIMUM-TRANSACTION-ATTEMPTS* is 8 and the
;;; fallback is a GLOBAL transaction-manager lock -- so the spurious aborts push
;;; contended workloads toward full serialization.


(defgeneric %commit (transaction))
(defgeneric %rollback (transaction))

(defgeneric call-with-transaction (fun transaction-manager)
  (:documentation "Call FUN with *TRANSACTION* bound to a new
  transaction created from TRANSACTION-MANAGER."))

(defmacro with-transaction ((&rest spec) &body body)
  "Run BODY as a single ACID transaction and return BODY's value.  Three
forms of SPEC:

  (with-transaction () ...)              the current *GRAPH*'s manager
  (with-transaction (TM) ...)            an explicit transaction manager
  (with-transaction (:graph G) ...)      G's manager, with *GRAPH* bound
                                         to G for BODY (GH #175)
  (with-transaction (:durability L) ...) this transaction's level, with
                                         :GRAPH or without: :STRICT,
                                         :FLUSHED or :RELAXED in place of
                                         its store's (GH #10077);
                                         NIL: its store's

The :GRAPH form is the multi-store idiom: it selects the store's manager
AND binds *GRAPH*, because a body committing to one store while its
reads default to another is the node-escape class (GH #53).  The TM form
binds nothing -- it is unchanged.  Dispatched on the literal keyword at
macroexpansion, so no existing caller changes meaning.

All mutations -- MAKE-<type> constructors, SAVE, DELETE-NODE/MARK-DELETED --
must run inside a transaction.  On normal exit the transaction is validated
against its read/write sets and committed; if validation finds a conflict it
is retried (up to *MAXIMUM-TRANSACTION-ATTEMPTS*, then under an exclusive
lock).  A non-local exit rolls it back.  To modify an existing node, COPY it
inside the transaction, mutate the copy, then SAVE it."
  (cond ((null spec)
         `(call-with-transaction (lambda () ,@body)
                                 (transaction-manager *graph*)))
        ((keywordp (first spec))
         (unless (and (evenp (length spec))
                      (loop for (key form) on spec by #'cddr
                            always (and form
                                        (member key '(:graph :durability))))
                      (= (length spec)
                         (* 2 (length (remove-duplicates
                                       (loop for key in spec by #'cddr
                                             collect key))))))
           (error "WITH-TRANSACTION: (:GRAPH G) takes exactly one graph ~
                   form, and (:DURABILITY LEVEL) one level, got ~S." spec))
         (let ((g (gensym "GRAPH"))
               (level (gensym "LEVEL"))
               (graph-p (member :graph spec)))
           `(let* (,@(when graph-p
                       `((,g ,(getf spec :graph))
                         (*graph* ,g)))
                   ,@(when (member :durability spec)
                       `((*durability*
                          (let ((,level ,(getf spec :durability)))
                            (and ,level (check-durability ,level)))))))
              (call-with-transaction
               (lambda () ,@body)
               (transaction-manager ,(if graph-p g '*graph*))))))
        ((= (length spec) 1)
         `(call-with-transaction (lambda () ,@body) ,(first spec)))
        (t (error "WITH-TRANSACTION: SPEC is (), (TM), or :GRAPH G and ~
                   :DURABILITY LEVEL, got ~S." spec))))

(defclass tx ()
  ((read-set
    :initarg :read-set
    :reader read-set)
   (create-set
    :initarg :create-set
    :reader create-set)
   (write-set
    :initarg :write-set
    :reader write-set)
   (transaction-lock
    :initarg :transaction-lock
    :reader transaction-lock)
   (local-cache
    :initarg :local-cache
    :reader local-cache)
   (replaced-ids
    :initform nil
    :accessor replaced-ids
    :documentation "Ids of nodes this transaction deletes to write their
    replacement under the same unique key (ALLOW-SAME-KEY-REPLACEMENT,
    GH #636).")
   (overlay
    :initform nil
    :accessor %overlay-slot
    :documentation "The OWN-WRITES (tx-overlay.lisp, GH #408); NIL
    until a read asks for it, kept by every write from then on.")
   (copies
    :initarg :copies
    :reader copies
    :documentation "A node to be modified must first be copied via
    COPY, which places it in this EQ hash table. UPDATE-NODE will
    refer to this copy when persisting the transaction.")
   (graph-cache
    :initarg :graph-cache
    :reader graph-cache)
   (graph
    :initarg :graph
    :reader graph)
   (transaction-manager
    :initarg :transaction-manager
    :reader transaction-manager)
   (state
    :initarg :state
    :accessor state)
   (sequence-number
    :initarg :sequence-number
    :accessor sequence-number)
   (start-tx-id
    :initarg :start-tx-id
    :reader start-tx-id
    :documentation "The value of the tx-id-counter when this
    transaction was created.")
   (finish-tx-id
    :initarg :finish-tx-id
    :accessor finish-tx-id
    :documentation "The value of the tx-id-counter when this
    transaction is ended.")
   (transaction-id
    :initarg :tx-id
    :accessor transaction-id
    :documentation "A transaction-id is assigned from the transaction
    manager tx-id-counter only after a transaction has been
    validated.")
   (tx-conflicts
    :initform '()
    :accessor tx-conflicts
    :documentation "The PEER-CONFLICTs a hub's merge surfaced in this
    transaction, recorded just before it is committed (GH #558).")
   (tx-stamps
    :initform '()
    :accessor tx-stamps
    :documentation "The field stamps of a hub's merge in this transaction,
    each (NODE-ID SLOT LAMPORT ORIGIN), or (NODE-ID) to drop a deleted
    node's.  Set as it is committed: after that a newer commit may have
    stamped the field (GH #562).")
   (write-plan
    :initform nil
    :accessor write-plan
    :documentation "What the commit is to store, a WRITE-PLAN, from
    PLAN-WRITES until it is stored or withdrawn (GH #10043).")
   (kept-warnings
    :initform '()
    :accessor kept-warnings
    :documentation "The warnings that this transaction's commit signalled
    under the manager lock, oldest first.  CALL-WITH-TRANSACTION issues them
    after the hooks, when it is committed (GH #10029).")
   (bytes-components
    :initarg :bytes-components
    :initform '()
    :accessor bytes-components
    :documentation "A list of vectors that will be concatenated to
    form BYTES during persisting.")
   (bytes
    :initarg :bytes
    :accessor bytes
    :documentation "BYTES has a serialization of the transaction after
    it has been committed.")
   (durability
    :initarg :durability
    :initform nil
    :reader tx-durability
    :documentation "The level WITH-TRANSACTION asked for, or NIL: its
    store's (GH #10077).")
   (log-position
    :initform nil
    :accessor log-position
    :documentation "Where this transaction's record ends in its store's
    commit log, once it is appended; NIL when it has none (GH #10077)."))
  (:default-initargs
   :read-set (make-object-set nil)
    :create-set (make-object-set nil)
    :write-set (make-object-set nil)
    :transaction-lock (make-rw-lock)
    :local-cache (make-id-table)
    :copies (make-hash-table)
    :state :init))

(defclass as-of-tx (tx)
  ((as-of-epoch :initarg :as-of-epoch :reader as-of-epoch)
   (if-reaped :initarg :if-reaped :reader as-of-if-reaped)
   (skipped :initform 0 :accessor as-of-skipped))
  (:documentation "A read-only snapshot at a named epoch: START-TX-ID is
AS-OF-EPOCH + 1 (GH #115, spec §2).  IF-REAPED is :ERROR or :SKIP."))

(defmethod print-object ((transaction tx) stream)
  (print-unreadable-object (transaction stream :type t :identity t)
    (format stream "~D: ~D read~:P, ~D create~:P, ~D write~:P, ~S"
            (sequence-number transaction)
            (object-set-count (read-set transaction))
            (object-set-count (create-set transaction))
            (object-set-count (write-set transaction))
            (state transaction))))

(defun node-created-in-transaction-p (node transaction)
  "True iff NODE -- by EQ, not merely by shared id -- is the exact node
CREATE-NODE registered in TRANSACTION's create-set.  OBJECT-SET-MEMBER-P
keys by (ID OBJECT) alone, so any instance carrying a re-created id (the
generated constructor accepts :ID) would otherwise pass -- letting the
create-set branch of the slot-mutation guard, and COPY's create-set check,
through for a node this transaction never created (GH #135)."
  (let ((entry (gethash (id node) (table (create-set transaction)))))
    (and entry (eq (node entry) node))))


;;; Applying transaction writes to the graph

(defun maybe-initialize-bytes (node)
  "Initialize the BYTES slot of NODE, if necessary."
  (let ((data (data node))
        (bytes (bytes node)))
    (when (and data
               (or (eql bytes :init)
                   (null bytes)))
      (setf (bytes node) (serialize data)))))

(defun maybe-allocate-for-node (node graph)
  "Allocate heap storage and initialize the data pointer for NODE, if
needed."
  (maybe-initialize-bytes node)
  (setf (data-pointer node)
        (if (data node)
            (allocate (heap graph) (length (bytes node)))
            0)))

;;; FIXME: Find a better home for this method
(defmethod set-bytes ((memory memory) vec offset length)
  (declare (type word offset length))
  (dotimes (i length)
    (set-byte memory (+ i offset) (aref vec i)))
  vec)

(defun maybe-write-to-heap (node graph)
  "Write the heap data for NODE to the heap, if necesssary. Nodes with
no data are not written."
  (let ((data-pointer (maybe-allocate-for-node node graph)))
    (unless (zerop data-pointer)
      (let ((bytes (bytes node)))
        (set-bytes (heap graph) bytes data-pointer (length bytes))))))

;;; ---------------------------------------------------------------------------
;;; MVCC versioned write path + lazy, epoch-gated reaper
;;;
;;; On update/delete the prior version's head is archived into its own heap block
;;; (its data-pointer still references the -- now retained -- old data block) and
;;; the new live head's PREV-POINTER chains to it.  COMMIT-EPOCH stamps every
;;; write with the committing transaction-id.  Old versions are reclaimed lazily
;;; by REAP-OLD-VERSIONS once no active reader/transaction can still observe them.
;;; ---------------------------------------------------------------------------

;; The committing transaction-id, bound by APPLY-TRANSACTION (the shared apply
;; path, so masters, slaves, restore and recovery all stamp consistently).  Never
;; travels on the replication wire -- the slave re-derives it from the tx header.
(defvar *commit-epoch* 0)

(defun archive-node-version (old-node graph)
  "Copy OLD-NODE's current head into a freshly allocated heap block and return
its address (for the new live head's PREV-POINTER).  The archived head keeps
OLD-NODE's data-pointer/commit-epoch/prev-pointer, so the retained old data block
and the rest of the version chain remain reachable."
  (let* ((size (etypecase old-node
                 (edge   +edge-header-size+)
                 (vertex +node-header-size+)))
         (addr (allocate (heap graph) size)))
    (etypecase old-node
      (edge   (serialize-edge-head   (heap graph) old-node addr))
      (vertex (serialize-vertex-head (heap graph) old-node addr)))
    addr))

(defun read-archived-head (graph addr)
  "Return (values data-pointer commit-epoch prev-pointer) of the archived head
at heap ADDR.  Only the node-head prefix is read (an edge's from/to/weight are
irrelevant to reaping)."
  (multiple-value-bind (d w hw tiw vw vew vvw type-id rev data-ptr epoch prev off)
      (deserialize-node-head (heap graph) addr)
    (declare (ignore d w hw tiw vw vew vvw type-id rev off))
    (values data-ptr epoch prev)))

;;; --- P4 (PROTOTYPE): snapshot-isolation reads -------------------------------
;;; A transaction observes the newest version with commit-epoch < its
;;; start-tx-id.  When the live head is too new (committed after the reader
;;; started), walk the prev-pointer chain and materialize the archived version
;;; that was live as of the reader's snapshot.  The reaper's floor retains every
;;; version an active transaction could need, so the chain is guaranteed present.

;; *SNAPSHOT-READS-P* is defvar'd in globals.lisp: LOOKUP-OBJECT above reads
;; it before this point in the file (GH #439).

(define-condition version-reaped-error (error)
  ((id :initarg :id :reader version-reaped-id)
   (epoch :initarg :epoch :reader version-reaped-epoch)
   (oldest-epoch :initarg :oldest-epoch :reader version-reaped-oldest-epoch)
   (oldest-revision :initarg :oldest-revision
                    :reader version-reaped-oldest-revision))
  (:documentation "The version of node ID live at EPOCH existed but is
reaped past :KEEP-REVISIONS; the oldest the store still holds committed at
OLDEST-EPOCH with revision OLDEST-REVISION (GH #115, spec §3.2).")
  (:report (lambda (c s)
             (format s "version of ~A at epoch ~A is reaped; oldest ~
retained is epoch ~A (revision ~A)"
                     (string-id (version-reaped-id c))
                     (version-reaped-epoch c)
                     (version-reaped-oldest-epoch c)
                     (version-reaped-oldest-revision c)))))

(defun resolve-version-at-epoch (live-node graph epoch)
  "The version of LIVE-NODE visible to a reader whose snapshot is EPOCH
(the newest with commit-epoch < EPOCH), or NIL.  Second value, when the
first is NIL: the oldest retained version head (the live head itself when
it has no chain) -- its REVISION tells absent (0) from reaped (GH #115).
That head is BARE: read only its ID, REVISION and COMMIT-EPOCH from it,
never a slot (GH #356)."
  (if (< (commit-epoch live-node) epoch)
      live-node
      (let ((id (id live-node))
            (edge-p (typep live-node 'edge))
            (oldest live-node)
            (p (prev-pointer live-node)))
        (loop
          (when (zerop p) (return (values nil oldest)))
          (let ((ver (if edge-p
                         (deserialize-edge-head (heap graph) p)
                         (deserialize-vertex-head (heap graph) p))))
            (setf (id ver) id)
            (if (< (commit-epoch ver) epoch)
                (progn (ensure-node-bytes ver graph) (return ver))
                (setf oldest ver
                      p (prev-pointer ver))))))))

(defun %as-of-unresolved (transaction oldest)
  "NIL for a node absent at TRANSACTION's epoch; for one whose version
then is reaped (OLDEST's revision above 0) apply the as-of policy: signal
VERSION-REAPED-ERROR, or count and skip (GH #115, spec §3.2)."
  (when (and (typep transaction 'as-of-tx)
             oldest
             (plusp (revision oldest)))
    (ecase (as-of-if-reaped transaction)
      (:skip (incf (as-of-skipped transaction)) nil)
      (:error (error 'version-reaped-error
                     :id (id oldest)
                     :epoch (as-of-epoch transaction)
                     :oldest-epoch (commit-epoch oldest)
                     :oldest-revision (revision oldest))))))

;;; --- Public read path over the retained version chain -----------------------
;;; The walk above exists for snapshot isolation: it stops at the first version
;;; old enough for the reader.  VERTEX-HISTORY is the same walk run to the end
;;; (or to :LIMIT) and handed to a caller -- the supported way to read what
;;; KEEP-REVISIONS retains.

(defun %node-history (graph id table deserializer &key limit)
  "VERTEX-HISTORY / EDGE-HISTORY: the retained versions of ID in TABLE,
newest first, archived heads read with DESERIALIZER (GH #115 spec §4)."
  (when (and limit (<= limit 0))
    (return-from %node-history nil))
  (let ((*graph* graph)   ; DESERIALIZE-VERTEX-HEAD/-EDGE-HEAD resolve the
                          ; node type through *GRAPH*, not through an argument.
        (key (if (stringp id) (read-id-array-from-string id) id)))
    (with-read-pin (graph)
      (let ((live (lookup-node table key graph)))
        (when (node-p live)
          (ensure-node-bytes live graph)
          (maybe-init-node-data live :graph graph)
          (let ((history (list (cons live (commit-epoch live))))
                (count 1)
                (p (prev-pointer live)))
            (loop
              (when (or (zerop p) (and limit (>= count limit)))
                (return))
              (let ((version (funcall deserializer (heap graph) p)))
                (setf (id version) key)
                (ensure-node-bytes version graph)
                (maybe-init-node-data version :graph graph)
                (push (cons version (commit-epoch version)) history)
                (incf count)
                (setf p (prev-pointer version))))
            (nreverse history)))))))

(defun vertex-history (graph id &key limit)
  "Return the retained versions of the vertex ID in GRAPH as a list of
\(VERSION . COMMIT-EPOCH) conses, NEWEST FIRST.  The live version is included
and is always the first entry.  ID is a 16-byte id array or its string form.
Returns NIL if GRAPH holds no vertex with that id.  LIMIT, when given, caps the
result at the LIMIT newest versions.

Each VERSION is a fully materialized VERTEX (bytes and data read while this
call held its read pin), so it stays valid after the call and outside any
*GRAPH* binding.  Treat them as READ-ONLY: only the first entry is the node the
graph will hand out again, and archived versions are not saveable.  To modify a
vertex, COPY the live one inside a transaction as usual.

The chain starts from the committed LIVE head, deliberately independent of any
enclosing transaction's snapshot: an audit read wants everything committed, not
the subset visible at some reader's start epoch.  Uncommitted writes in the
calling transaction are therefore not shown, and a soft-deleted vertex still
reports its history (the deletion is itself a version, with DELETED-P set on
the live head).

⚠ THE DEPTH AVAILABLE IS BOUNDED BY KEEP-REVISIONS -- the node type's if it
sets one, otherwise the graph's (default 0, i.e. NO history beyond the live
version).  REAP-OLD-VERSIONS discards versions past that window as soon as no
active reader could still observe them.  So a SHORT HISTORY DOES NOT MEAN THE
VERTEX WAS EDITED FEW TIMES: it may equally mean the reaper did its job and the
older versions are gone for good.  Anyone reading this as an audit trail must
not read absence of history as absence of change; if the full trail matters,
the graph must be created with a KEEP-REVISIONS window wide enough to hold it,
and a vertex reaching that window is a signal to surface, not a case to absorb.

Concurrency: the walk holds a read pin, which bounds the reaper's floor and so
protects every version an active reader could observe.  Versions already older
than that floor remain reclaimable, so a history walk that races a concurrent
UPDATE of the SAME vertex may see its deep tail cut short -- the same
truncation KEEP-REVISIONS can cause, and indistinguishable from it.  Quiescent
vertices (the normal case for ingested source records) are unaffected."
  (%node-history graph id (vertex-table graph) #'deserialize-vertex-head
                 :limit limit))

(defun edge-history (graph id &key limit)
  "VERTEX-HISTORY for an edge: the retained versions of edge ID in GRAPH,
\(VERSION . COMMIT-EPOCH) newest first, live first; NIL if none.  Same
bounds and traps as VERTEX-HISTORY -- depth is :KEEP-REVISIONS, and a
short history does not mean few edits (GH #115)."
  (%node-history graph id (edge-table graph) #'deserialize-edge-head
                 :limit limit))

(defgeneric node-history (node &key limit)
  (:documentation "VERTEX-HISTORY or EDGE-HISTORY of NODE in its home
graph (or *GRAPH* when unstamped), by NODE's class (GH #115).")
  (:method ((node vertex) &key limit)
    (vertex-history (or (node-graph node) *graph*) (id node) :limit limit))
  (:method ((node edge) &key limit)
    (edge-history (or (node-graph node) *graph*) (id node) :limit limit)))

;;; Read-epoch pins (non-transactional reads).  A reader records the current
;;; epoch BEFORE it reads a node head and holds the pin until it has finished
;;; dereferencing that node's data.  While pinned, the reaper's floor is bounded
;;; by the pin, so any version that was live at pin time (stop-epoch >= pin)
;;; cannot be reclaimed out from under the reader.

;; NOTINLINE so PIN-READ-EPOCH-SIGNAL-DOES-NOT-LEAK-THE-TX-ENTRY can
;; intercept this with an FDEFINITION swap: ECL compiles the same-file
;; call in the snapshot path into a direct C call, bypassing the symbol.
;; Same reason as %MUNMAP-OR-WARN (mmap.lisp); GH #313.
(declaim (notinline pin-read-epoch))
(defun pin-read-epoch (transaction-manager)
  "Register a read pin at the current epoch; return its token (for UNPIN).
Refused -- STORE-NOT-ACCEPTING-ERROR -- only under FULL quiescence
(:DETACHING / :SWAPPING); :READ-ONLY and :OPENING (OPEN-GRAPH's own
mid-open window, GH #170 review round 3) both admit new pins -- OPEN-
GRAPH's own rebuild/recovery scans run under WITH-READ-PIN and must not
be refused by the very state that protects them from a concurrent
writer.

The accepting-p CHECK and the pin REGISTRATION run as one critical
section under READ-PINS-LOCK -- the same lock
%QUIESCE-TRANSACTION-MANAGER's flip takes (after TM-LOCK; see its
docstring for the lock-ordering argument).  Without this, the check
here and the HASH-TABLE write below ran under two different locks, so a
racing caller could observe ACCEPTING-P as T, then have the flip and
the full drain both complete, and only THEN land its pin -- a straggler
admitted after DETACH-STORE had already reported success and begun
tearing down mmaps (GH #170, fix round 1)."
  (with-recursive-lock-held ((read-pins-lock transaction-manager))
    (let ((state (accepting-p transaction-manager)))
      (unless (or (eq state t) (eq state :read-only) (eq state :opening)
                  *quiesced-store-closing-p*)
        (error 'store-not-accepting-error
               :name (graph-name (graph transaction-manager))
               :reason state)))
    ;; Racy read of the epoch is fine: it is monotonic, and a slightly
    ;; stale (smaller) value only makes the reaper MORE conservative,
    ;; never less.  Reading it inside the lock now (rather than before
    ;; it) costs nothing -- TM-PEEK-EPOCH is itself lock-free.
    (let* ((epoch (tm-peek-epoch transaction-manager))
           (stored (storing-epoch transaction-manager))
           (token (incf (read-pin-counter transaction-manager))))
      ;; What that commit is yet to replace, this reader still sees.
      (setf (gethash token (read-pins transaction-manager))
            (if stored (min stored epoch) epoch))
      token)))

(defmacro with-storing-epoch ((transaction-manager) &body body)
  "BODY, which draws the id of a commit and stores it whole.  A read pin
taken meanwhile is no later than that id: it was, and the next commit freed
what the reader read (GH #10059)."
  (let ((tm (gensym "TM")))
    `(let ((,tm ,transaction-manager))
       (flet ((note (epoch)
                (with-recursive-lock-held ((read-pins-lock ,tm))
                  (setf (storing-epoch ,tm) epoch))))
         (note (tm-current-epoch ,tm))
         (unwind-protect (progn ,@body)
           (note nil))))))

(defun unpin-read-epoch (transaction-manager token)
  (with-recursive-lock-held ((read-pins-lock transaction-manager))
    (remhash token (read-pins transaction-manager))))

(defun minimum-read-pin (transaction-manager)
  (with-recursive-lock-held ((read-pins-lock transaction-manager))
    (let (min)
      (maphash (lambda (token epoch)
                 (declare (ignore token))
                 (setf min (if min (min min epoch) epoch)))
               (read-pins transaction-manager))
      min)))

;; WITH-READ-PIN (the macro) lives in graph-class.lisp -- it is used by
;; MAP-VERTICES / MAP-EDGES, which are compiled before this file.

(defun reap-safe-floor (transaction-manager)
  "The oldest epoch any still-active transaction OR pinned non-transactional
reader could observe.  NIL => nothing active => every archived version is
reclaimable."
  (let ((s (minimum-start-transaction-id transaction-manager))
        (p (minimum-read-pin transaction-manager)))
    (cond ((and s p) (min s p))
          (s s)
          (p p)
          (t nil))))

(defun %sever-prev-pointer (owner table live-node graph)
  "Set OWNER's prev-pointer field to 0.  OWNER is :LIVE (LIVE-NODE's lhash head)
or the heap address of an archived head."
  (if (eq owner :live)
      (progn
        (lhash-custom-update
         table
         (lambda (mf off)
           (dotimes (i 8) (set-byte mf (+ off +node-prev-pointer-offset+ i) 0)))
         (id live-node))
        (setf (prev-pointer live-node) 0))
      (dotimes (i 8)
        (set-byte (heap graph) (+ owner +node-prev-pointer-offset+ i) 0))))

(defun %free-version-chain (addr graph)
  "Free the archived-version head blocks from ADDR down its prev-pointer chain,
plus each version's retained data block."
  (let ((heap (heap graph))
        (p addr))
    (loop
      (when (zerop p) (return))
      (multiple-value-bind (data-ptr epoch prev) (read-archived-head graph p)
        (declare (ignore epoch))
        (let ((next prev))
          (when (> data-ptr 0)
            (handler-case (free heap data-ptr)
              (error (c) (log:error "reaper: free data ~A failed: ~A" data-ptr c))))
          (handler-case (free heap p)
            (error (c)
              (log:error "reaper: free head ~A failed: ~A" p c)
              ;; A head that cannot be freed is not this chain's, and
              ;; what it holds is no predecessor (GH #524).
              (return)))
          (setq p next))))))

(defun reap-node-chain (live-node graph floor keep)
  "Walk LIVE-NODE's prev-pointer chain and free the contiguous oldest suffix
whose stop-epoch (the commit-epoch of the next-newer version) is < FLOOR,
retaining at least KEEP archived versions.  Repairs exactly one prev-pointer."
  (let ((table (tx-write-table live-node graph))
        (above-epoch (commit-epoch live-node))  ; stop-epoch of the first archived ver
        (owner :live)                           ; :live or a heap address
        (p (prev-pointer live-node))
        (kept 0))
    (loop
      (when (zerop p) (return))
      (multiple-value-bind (data-ptr epoch prev) (read-archived-head graph p)
        (declare (ignore data-ptr))
        (cond
          ;; A reader with start-tx-id S observes versions with commit-epoch < S.
          ;; The version at P stopped being live at ABOVE-EPOCH (its successor's
          ;; commit-epoch), so a reader needs it iff S <= ABOVE-EPOCH.  Hence it
          ;; is reclaimable iff every active start is strictly past ABOVE-EPOCH,
          ;; i.e. ABOVE-EPOCH < FLOOR (strict).  NIL floor => nothing active.
          ((and (>= kept keep)
                (or (null floor) (< above-epoch floor)))
           ;; This version (and all older) can no longer be observed: cut here.
           (%sever-prev-pointer owner table live-node graph)
           (%free-version-chain p graph)
           (return))
          (t
           ;; Retain this version; descend one link.
           (incf kept)
           (setf above-epoch epoch
                 owner p
                 p prev)))))))

(defun node-keep-revisions (node graph default)
  "How many archived versions of NODE the reaper retains regardless of epoch
safety: NODE's node-type :keep-revisions if set, else the graph DEFAULT."
  (let ((type-id (type-id node)))
    (or (and (integerp type-id) (> type-id 0)
             (let ((meta (lookup-node-type-by-id
                          type-id (if (typep node 'edge) :edge :vertex)
                          :graph graph)))
               (and meta (node-type-keep-revisions meta))))
        default)))

(defun reap-old-versions (writes graph)
  "Post-commit: reclaim archived versions of every updated/deleted node that no
active reader/transaction can still observe, keeping each node's configured
:KEEP-REVISIONS window.  Runs inside the transaction-manager lock (via
APPLY-TRANSACTION), after the id of the transaction is written: a failure
is logged there, and the transaction stands."
  ;; During crash recovery OPEN-GRAPH replays transactions BEFORE it installs the
  ;; transaction-manager, so the slot may be unbound here.  No readers can be
  ;; active during recovery, so a NIL floor (reap-everything-safe) is correct.
  (let ((floor (let ((tm (and (slot-boundp graph 'transaction-manager)
                              (transaction-manager graph))))
                 (and tm (reap-safe-floor tm))))
        (default-keep (if (slot-boundp graph 'schema)
                          (schema-keep-revisions (schema graph))
                          0)))
    (dolist (write writes)
      (when (typep write 'tx-update)        ; tx-update and its subclass tx-delete
        (let ((node (node write)))
          (reap-node-chain node graph floor
                           (node-keep-revisions node graph default-keep)))))))

(defgeneric add-node-to-indexes (node graph &key unless-present)
  (:method ((node node) graph &key unless-present)
    (add-to-type-index node graph :unless-present unless-present)
    (setf (type-idx-written-p node) t))
  (:method ((node edge) graph &key unless-present)
    (call-next-method)
    (add-to-vev-index node graph :unless-present unless-present)
    (setf (vev-written-p node) t)
    (add-to-ve-index node graph :unless-present unless-present)
    (setf (ve-written-p node) t)))

;;; tx-writes have enough information to update the graph database and
;;; its views.

(defclass tx-write ()
  ((node
    :initarg :node
    :reader node)))

(defmethod id ((write tx-write))
  (id (node write)))

(defmethod print-object ((write tx-write) stream)
  (print-unreadable-object (write stream :type t)
    (format stream "for ~A ~A"
            (class-name (class-of (node write)))
            (string-id (id write)))))

(defclass tx-create (tx-write) ())

(defclass tx-update (tx-write)
  ((old-node
    :initarg :old-node
    :reader old-node)))

(defclass tx-delete (tx-update) ())

(defgeneric tx-write-table (object graph)
  (:method ((edge edge) graph)
    (edge-table graph))
  (:method ((vertex vertex) graph)
    (vertex-table graph))
  (:method ((write tx-write) graph)
    (tx-write-table (node write) graph)))

(defgeneric apply-tx-write (tx-write graph))

(defmethod apply-tx-write :after ((write tx-write) graph)
  (let ((node (node write)))
    (setf (gethash (id node) (cache graph)) node)))

(defmethod apply-tx-write ((write tx-create) graph)
  (let ((table (tx-write-table write graph))
        (node (node write)))
    (setf (revision node) 0)
    ;; BYTES re-derives itself from a mutated DATA on read (GH #136), so the
    ;; durable record written in PREPARE-TX-PERSISTENCE already carried the
    ;; post-construction mutations (GH #135); nothing to refresh here.
    (maybe-write-to-heap node graph)
    (add-node-to-indexes node graph
                         :unless-present *add-to-indexes-unless-present-p*)
    ;; Mark written-p BEFORE the node becomes visible in the lhash.  written-p is
    ;; a persisted node-head flag; if it is set only afterward (in finalize-node)
    ;; the node is briefly in the table with written-p=0 on disk, and a
    ;; concurrent reader can deserialize and cache that stale copy, overwriting
    ;; the committed one — so map-vertices later skips it (its written-p guard
    ;; fails) and the insert is lost from type-indexed scans.  Setting it here
    ;; means the lhash entry carries written-p=1 from its first appearance.
    (setf (written-p node) t)
    ;; MVCC: stamp the committing epoch; a fresh node has no prior version.
    (setf (commit-epoch node) *commit-epoch*
          (prev-pointer node) 0)
    (handler-case
        (lhash-insert table (id node) node)
      (duplicate-key-error (condition)
        (declare (ignore condition))
        (lhash-update table (id node) node)))
    (finalize-node node table graph))
  write)

(defmethod apply-tx-write ((write tx-update) graph)
  (let ((new-node (node write))
        (old-node (old-node write))
        (table (tx-write-table write graph)))
    (setf (revision new-node)
          (ldb (byte 32 0) (1+ (revision old-node))))
    ;; BYTES re-derives itself from a mutated DATA on read (GH #136); the
    ;; hand re-serialize that used to sit here is gone.
    ;; Stamp home graph, symmetric with the create path's FINALIZE-NODE (GH #53).
    (setf (node-graph new-node) graph
          (node-graph old-node) graph)
    (maybe-write-to-heap new-node graph)
    ;; MVCC: archive the prior version's head (it still points at the retained
    ;; old data block) and chain the new live head to it.  The old data block is
    ;; NO LONGER freed here -- REAP-OLD-VERSIONS reclaims it when epoch-safe.
    (setf (prev-pointer new-node) (archive-node-version old-node graph)
          (commit-epoch new-node) *commit-epoch*)
    (lhash-update table (id new-node) new-node))
  write)


;;; Applying the transaction

;; The former process-global *HIGHEST-TRANSACTION-ID-LOCK* is gone:
;; each graph has its own transaction-id.dat, so the watermark now
;; locks per graph -- (WATERMARK-LOCK graph) -- and nothing cross-graph
;; was ever protected (GH #237).

(defgeneric highest-transaction-id-file (graph)
  (:method (graph)
    (make-pathname :name "transaction-id"
                   :type "dat"
                   :defaults (location graph))))

(defvar *id-file* nil
  "(GRAPH . DESCRIPTOR) while WITH-ID-FILE has GRAPH's id file open.")

(defgeneric %write-highest-transaction-id (transaction-id graph)
  (:documentation "Unconditional raw overwrite of transaction-id.dat --
no max, no lock.  For crash-fabricating tests; production writers go
through PERSIST-HIGHEST-TRANSACTION-ID (GH #177).  Sets GRAPH's
watermark cache to the written value -- a deliberate rewind must not
leave a stale higher cache behind (GH #237).  Not concurrency-safe;
never call it on a graph with live committers.")
  (:method (transaction-id graph)
    (let ((serialized (make-byte-vector 8)))
      (serialize-uint64 serialized transaction-id 0)
      (if (eq graph (car *id-file*))
          (%posix-pwrite-octets (cdr *id-file*) serialized 0)
          (with-open-file (stream (highest-transaction-id-file graph)
                                  :direction :output
                                  :element-type '(unsigned-byte 8)
                                  :if-does-not-exist :create
                                  :if-exists :overwrite)
            (write-sequence serialized stream)))
      (setf (watermark-cache graph) transaction-id)
      transaction-id)))

(defgeneric persist-highest-transaction-id (transaction-id graph)
  (:documentation "Persist TRANSACTION-ID as GRAPH's durable watermark
unless a higher one is already recorded -- the file only ever moves
forward.  Returns the watermark standing after the call (GH #177).
Steady state is one lock-free cache compare, or compare + write under
GRAPH's own lock; the disk re-read happens once per graph object, to
seed the cache (GH #237).")
  (:method (transaction-id graph)
    ;; Fast path, no lock, no I/O: the cache only ever holds a value a
    ;; writer put on disk, so cache >= id proves the file already holds
    ;; >= id and the pre-#237 code would have skipped the write too.
    ;; The slot is NIL or an integer -- a plain CLOS slot read cannot
    ;; tear -- and a stale-low read just falls into the locked path.
    (let ((cached (watermark-cache graph)))
      (if (and cached (<= transaction-id cached))
          cached
          ;; Lock spans compare-write: two racing writers must not let
          ;; the lower id land last (GH #177).
          (with-recursive-lock-held ((watermark-lock graph))
            (let ((current (or (watermark-cache graph)
                               (load-highest-transaction-id graph))))
              (setf (watermark-cache graph)
                    (if (> transaction-id current)
                        (%write-highest-transaction-id transaction-id
                                                       graph)
                        current))))))))

(defgeneric load-highest-transaction-id (graph)
  (:method (graph)
    (let ((persist-file (highest-transaction-id-file graph))
          (serialized (make-byte-vector 8)))
      (with-recursive-lock-held ((watermark-lock graph))
        (if (probe-file persist-file)
            (with-open-file (stream persist-file
                                    :direction :input
                                    :element-type '(unsigned-byte 8))
              (let ((offset (read-sequence serialized stream)))
                (unless (= offset (length serialized))
                  (error "Bad read-sequence from transaction id file"))
                (deserialize-uint64 serialized 0)))
            0)))))

(defun call-with-id-file (graph function)
  "WITH-ID-FILE's work.  The first call for GRAPH reads the id too, or the
writing of the next one would.  A missing file is made with the id in it: an
empty one, which a kill would leave, no open can read."
  (with-recursive-lock-held ((watermark-lock graph))
    (unless (watermark-cache graph)
      (setf (watermark-cache graph) (load-highest-transaction-id graph))))
  (let* ((file (highest-transaction-id-file graph))
         (fd (handler-case (%posix-reopen file +o-wronly+)
               (error (c)
                 (when (probe-file file)
                   (error c))
                 (%write-highest-transaction-id (watermark-cache graph)
                                                graph)
                 (%posix-reopen file +o-wronly+)))))
    (unwind-protect (let ((*id-file* (cons graph fd)))
                      (funcall function))
      (%posix-close fd))))

(defmacro with-id-file ((graph) &body body)
  "BODY with GRAPH's transaction-id.dat open for the id it writes, so that
no commit takes effect whose id cannot be written (GH #10029)."
  `(call-with-id-file ,graph (lambda () ,@body)))

(defgeneric apply-tx-writes (writes graph)
  (:documentation "Apply WRITES to GRAPH's tables: a commit's, or a
device's pull.  Each counts toward GRAPH-STATS's write rate (GH #641).")
  (:method (writes graph)
    (dolist (write writes)
      (apply-tx-write write graph)
      (record-graph-write graph))))

(defgeneric apply-tx-writes-to-views (writes graph)
  (:method (writes graph)
    (store-view-plans (plan-view-writes writes graph) graph)))

;;; Applying transaction spatial-index updates (public spatial extension).
;;;
;;; Mirrors the view-maintenance pass above: a node's geometry -- obtained via
;;; the NODE-GEOMETRY protocol, which an application specializes for its
;;; geometry-bearing node types -- is (re)indexed on create/update and removed
;;; on delete.  The spatial index keys on node id, so it is independent of the
;;; MVCC version chains and the reaper (reaping an old version of a node never
;;; changes its index entry).

(defvar *node-geometry-slot-cache*
  #+sbcl (make-hash-table :test 'eq :synchronized t)
  #+ccl (make-hash-table :test 'eq :shared t)
  #+lispworks (make-hash-table :test 'eq :single-thread nil)
  #+ecl (make-hash-table :test 'eq #+graph-db-ecl-sync-hash :synchronized #+graph-db-ecl-sync-hash t)
  "Cache CLASS -> list of its :INDEX-marked slot names (candidate geometry slots).")

(defun %type-admits-geometry-p (type)
  "True when the declared slot TYPE admits GEOMETRY: a symbol spelled GEOMETRY
in any package (an application rarely imports ours, so the symbol is seldom
EQ), an (OR ...) with such a member, or anything SUBTYPEP accepts."
  (and (not (eq type t))
       (or (and (symbolp type) (string= (symbol-name type) "GEOMETRY"))
           (and (consp type) (eq (first type) 'or)
                (some #'%type-admits-geometry-p (rest type)))
           (ignore-errors (subtypep 'geometry type)))))

(defun %geometry-slot-p (slot)
  "True when SLOT is a geometry slot: :INDEX-marked, with a declared type that
admits GEOMETRY (%TYPE-ADMITS-GEOMETRY-P) (#60, spec §5.0)."
  (and (indexed-p slot)
       (%type-admits-geometry-p (slot-definition-type slot))))

(defun node-geometry-index-slots (class)
  "Names of CLASS's geometry slots (%GEOMETRY-SLOT-P), in effective-slot order:
  (def-vertex observation () ((location :type geometry :index t)) :app)
An :INDEX slot with no geometry type is an ordinary secondary index, never
spatial (#60, spec §5.0).

Cached per class, and INVALIDATED on class redefinition via
*NODE-CLASS-CACHE-INVALIDATORS* -- VG supports runtime schema mutation, and a
subclass must be dropped too when a SUPERCLASS gains or loses a geometry slot."
  (multiple-value-bind (val present) (gethash class *node-geometry-slot-cache*)
    (if present
        val
        ;; Do NOT cache before finalization.  CLASS-SLOTS is unavailable then, and
        ;; storing the resulting NIL would make that negative answer PERMANENT --
        ;; the class could never be spatially indexed again for the life of the
        ;; image, even after it finalized.
        (when (class-finalized-p class)
          (setf (gethash class *node-geometry-slot-cache*)
                (loop for slot in (class-slots class)
                      when (%geometry-slot-p slot)
                        collect (slot-definition-name slot)))))))

(defvar *node-vector-index-slot-cache*
  #+sbcl (make-hash-table :test 'eq :synchronized t)
  #+ccl (make-hash-table :test 'eq :shared t)
  #+lispworks (make-hash-table :test 'eq :single-thread nil)
  #+ecl (make-hash-table :test 'eq #+graph-db-ecl-sync-hash :synchronized #+graph-db-ecl-sync-hash t))

(defun node-vector-index-slots (class)
  "Names of CLASS's :VECTOR-INDEX slots -- the slots that get a vector segment.
Cached per class, and INVALIDATED on class redefinition via
*NODE-CLASS-CACHE-INVALIDATORS*.  Value gating is done at maintenance time, not
here: only a conforming (simple-array single-float (*)) value is actually
indexed."
  (multiple-value-bind (val present) (gethash class *node-vector-index-slot-cache*)
    (if present
        val
        ;; Not cached before finalization -- see NODE-GEOMETRY-INDEX-SLOTS for why
        ;; caching that NIL would be permanent.
        (when (class-finalized-p class)
          (setf (gethash class *node-vector-index-slot-cache*)
                (loop for slot in (class-slots class)
                      when (vector-index-p slot)
                        collect (slot-definition-name slot)))))))

(defvar *spatial-first-declared-warned*
  #+sbcl (make-hash-table :test 'eq :synchronized t)
  #+ccl (make-hash-table :test 'eq :shared t)
  #+lispworks (make-hash-table :test 'eq :single-thread nil)
  #+ecl (make-hash-table :test 'eq
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t)
  "CLASS -> T once the :FIRST-DECLARED warning fired for it in this image.")

(defvar *node-geometry-method-owner-cache*
  #+sbcl (make-hash-table :test 'eq :synchronized t)
  #+ccl (make-hash-table :test 'eq :shared t)
  #+lispworks (make-hash-table :test 'eq :single-thread nil)
  #+ecl (make-hash-table :test 'eq
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t)
  "CLASS -> its %NODE-GEOMETRY-METHOD-OWNER-NAME (NIL included).  Invalidated
with the other slot caches; a NODE-GEOMETRY method defined after a class's
nodes were written has the same exposure the CAVEAT below describes.")

(defun %invalidate-node-class-slot-caches (class)
  "Drop CLASS's memoized CLASS-SLOTS-derived answers.  Registered on
*NODE-CLASS-CACHE-INVALIDATORS*, which handles the subclass walk."
  (remhash class *node-geometry-slot-cache*)
  (remhash class *node-vector-index-slot-cache*)
  (remhash class *node-geometry-method-owner-cache*)
  ;; A redefined class gets its :FIRST-DECLARED warning again (#60).
  (remhash class *spatial-first-declared-warned*))

(pushnew '%invalidate-node-class-slot-caches *node-class-cache-invalidators*)

(defun %forget-node-geometry-method-owners ()
  "Drop the NODE-GEOMETRY method-owner memo for every class; the rebuilds call
it through %FORGET-SPATIAL-CLASS-MEMOS (#60)."
  (clrhash *node-geometry-method-owner-cache*))

(defun %vector-index-slot-owner-name (class slot-name)
  "The most-general node-class in CLASS's precedence list that declares SLOT-NAME
as a :VECTOR-INDEX direct slot -- the cross-subtype segment owner (so a
:VECTOR-INDEX slot on a parent is maintained across its subclasses through one
shared segment, spanning subclasses -- one segment per DECLARING class).  Direct
mirror of %UNIQUE-SLOT-OWNER-NAME (unique-constraint.lisp:61)."
  (let ((owner (loop for c in (reverse (class-precedence-list class))
                     when (and (typep c 'node-class)
                               (find-if (lambda (ds)
                                          (and (eq (slot-definition-name ds) slot-name)
                                               (vector-index-p ds)))
                                        (class-direct-slots c)))
                     return c)))
    (class-name (or owner class))))

(defun %segment-key (node slot-name)
  "The (OWNER-NAME . SLOT-NAME) key identifying NODE's vector segment for
SLOT-NAME.  This is the ONE place the owner key is computed; every maintenance
path (create/update/delete/validate) and rebuild goes through this so a
subclass instance's vector always lands in the declaring ancestor's segment,
never a per-subclass one -- mirroring :UNIQUE / :INDEX exactly."
  (cons (%vector-index-slot-owner-name (class-of node) slot-name) slot-name))

(defgeneric node-geometry (node)
  (:documentation
   "ONE geometry of NODE and the slot it came from, as (values geometry
slot-name), or (values nil nil).  The single-geometry convenience and the
extension point: an application method (e.g. a computed geometry) is the
authority for its class, and NODE-GEOMETRIES yields its one geometry per node.
A one-value method reports no slot and keys the node (METHOD-OWNER . NIL); a
two-value method naming a declared geometry slot keys it (CLASS . SLOT).

By default the geometry is the class's UNNAMED resolution
 (%UNNAMED-SPATIAL-SLOT): its one declared geometry slot, or, with several,
what *SPATIAL-UNNAMED-SLOT-POLICY* says -- so this signals on a multi-slot
class under :ERROR exactly as an unnamed query does.  The default reads the
slot itself (%DECLARED-SLOT-GEOMETRY), never through NODE-GEOMETRIES, so an
application method may CALL-NEXT-METHOD.  Engine maintenance reads
NODE-GEOMETRIES, never this (#60, spec §5.1).")
  (:method (node) (declare (ignore node)) nil)
  (:method ((node node))
    (let ((class (class-of node)))
      (if (node-geometry-index-slots class)
          (let ((slot (%unnamed-spatial-slot class)))
            (values (%declared-slot-geometry node slot) slot))
          (values nil nil)))))

(defun %declared-slot-geometry (node slot)
  "The geometry NODE's declared SLOT holds, or NIL.  A direct slot read: the
default NODE-GEOMETRY must not go through NODE-GEOMETRIES, which defers to an
application NODE-GEOMETRY method that may CALL-NEXT-METHOD (#60)."
  ;; NB: no SLOT-BOUNDP -- persistent slots read through
  ;; SLOT-VALUE-USING-CLASS; the backing CLOS slot is always unbound.
  (let ((v (ignore-errors (slot-value node slot))))
    (and (geometryp v) v)))

(defgeneric node-geometries (node)
  (:documentation
   "Every geometry NODE occupies, as a list of (SLOT-NAME . GEOMETRY) in
effective-slot order -- what the write path, the rebuilds and the query refine
read (#60, spec §5.1).  By default one entry per declared geometry slot
 (NODE-GEOMETRY-INDEX-SLOTS) that holds a geometry.  A class with an
application-supplied NODE-GEOMETRY method yields that method's single geometry
instead, under the slot it named or NIL: the method is the authority for its
class.  Specialize this directly for a computed plural geometry.")
  (:method (node) (declare (ignore node)) nil)
  (:method ((node node))
    (let ((class (class-of node)))
      (if (%node-geometry-method-owner-name class)
          (multiple-value-bind (geom slot) (node-geometry node)
            (when geom (list (cons slot geom))))
          (loop for slot in (node-geometry-index-slots class)
                for v = (%declared-slot-geometry node slot)
                when v collect (cons slot v))))))

(defun node-slot-geometry (node slot-name)
  "The geometry NODE holds under SLOT-NAME per NODE-GEOMETRIES, or NIL.  A NIL
SLOT-NAME is the geometry of an application NODE-GEOMETRY method that names no
slot."
  (cdr (assoc slot-name (node-geometries node))))

(defun %warn-first-declared-once (class slot)
  (unless (gethash class *spatial-first-declared-warned*)
    (setf (gethash class *spatial-first-declared-warned*) t)
    (warn "~S has several geometry slots; an unnamed spatial query resolved ~
to ~S under the FIRST-DECLARED policy.  Name the slot with :SLOT (#60)."
          (class-name class) slot)))

(defun %unnamed-spatial-slot (class)
  "The geometry slot an unnamed spatial query tests on CLASS (which has no
application NODE-GEOMETRY method): its one declared geometry slot, or, with
several, what *SPATIAL-UNNAMED-SLOT-POLICY* says -- :ERROR signals
QUERY-PRECONDITION-ERROR, :FIRST-DECLARED warns once per class and picks the
first (#60, spec §4.4, §5.3)."
  (let ((slots (node-geometry-index-slots class)))
    (cond ((null slots)
           (error "~S declares no geometry slot." (class-name class)))
          ((null (rest slots)) (first slots))
          ((eq *spatial-unnamed-slot-policy* :first-declared)
           (%warn-first-declared-once class (first slots))
           (first slots))
          (t (error 'query-precondition-error
                    :reason (format nil "~S has ~D geometry slots ~S: name ~
the one to test with :SLOT, or bind *SPATIAL-UNNAMED-SLOT-POLICY* to ~
:FIRST-DECLARED." (class-name class) (length slots) slots))))))

(defun %node-geometry-method-owner-name (class)
  "The most general class carrying an applicable application-supplied
NODE-GEOMETRY method, or NIL when CLASS relies on the engine's default method.

Overriding NODE-GEOMETRY is a documented extension point (see example.lisp): the
method returns a computed geometry and NO slot name, so such a node is indexed
under the key (OWNER . NIL).  This resolves OWNER the same way
%INDEXED-SLOT-OWNER-NAME resolves a slot's -- most general first -- so a method
defined on a parent gives its subclasses ONE shared index, exactly as an :INDEX
slot on a parent does.  Keying on each node's own class instead would scatter a
hierarchy across per-subclass indexes and make a scope on the parent miss them.

The MOP idiom -- GENERIC-FUNCTION-METHODS / METHOD-SPECIALIZERS -- comes from the
MOP package this package USEs per implementation (sb-mop, closer-mop, clos).  The
two built-in methods specialize on T and on NODE; only something more specific
counts as custom.  The TYPEP guard keeps an EQL specializer -- which is not a type
specifier -- away from SUBTYPEP.

Memoised per class, keyed by the number of NODE-GEOMETRY methods, so a method
added or removed later takes effect on the next read.  A swap that keeps the
count is re-derived by a class redefinition or by REBUILD-SPATIAL-INDEXES
(%FORGET-SPATIAL-CLASS-MEMOS).  Defining a method on a MORE GENERAL class after
a subclass's nodes are indexed relocates their owner key: run
REBUILD-SPATIAL-INDEXES after it, as after an :INDEX slot's redefinition."
  (let* ((methods (generic-function-methods #'node-geometry))
         (n (length methods)))
    (multiple-value-bind (val present)
        (gethash class *node-geometry-method-owner-cache*)
      (when (and present (= (car val) n))
        (return-from %node-geometry-method-owner-name (cdr val))))
    (let ((owner nil))
      (dolist (m methods)
        (let ((spec (first (method-specializers m))))
          (when (and (typep spec 'class)
                     (not (member (class-name spec) '(t node)))
                     (subtypep (class-name class) (class-name spec))
                     (or (null owner)
                         (subtypep owner (class-name spec))))
            (setf owner (class-name spec)))))
      (setf (gethash class *node-geometry-method-owner-cache*)
            (cons n owner))
      owner)))

(defun %node-spatial-owner-name (class slot-name)
  "The owner half of the (OWNER . SLOT) key CLASS's geometry is indexed under.

This is the ONE place the spatial owner is computed.  Every path that touches a
spatial index -- insert, remove, whole-graph rebuild, per-index regenerate, the
memory-graph rebuilds, and the scope resolver -- goes through it, because an
insert and its matching remove that disagreed about the owner would orphan the
index entry permanently.

A declared :INDEX slot resolves to the most general class DECLARING that slot; a
geometry from an application's own NODE-GEOMETRY method has no slot and resolves
to the most general class carrying that method.  The CLASS-NAME fallback covers
the pathological case of a slotless geometry with no class-specialized method
 (e.g. an EQL-specialized one): still indexed, still symmetrically removable."
  (if slot-name
      (%indexed-slot-owner-name class slot-name)
      (or (%node-geometry-method-owner-name class) (class-name class))))

;; Forward reference: %SPATIAL-INDEX-FOR / SPATIAL-INDEX-FOR live in
;; spatial-registry.lisp, which loads after this file (it needs the graph, the
;; MOP helpers and the memory-graph backend).  Same idiom as graph.lisp's
;; declaim for the unique/secondary index functions.
(declaim (ftype (function (t t t) t) %spatial-index-for spatial-index-for))
;; SAVE-SPATIAL-INDEX-ROOTS is in graph.lisp; declared for the same reason.
(declaim (ftype (function (t) t) save-spatial-index-roots))

(defun %node-spatial-type-tag (node)
  "NODE's spatial index-entry tag (GH #104).  Lives here, not in
spatial-index.lisp, which loads before VERTEX and EDGE."
  (%spatial-type-tag (type-id node) (typep node 'edge)))

(defun %node-spatial-keys (node)
  "NODE's spatial index memberships: a list of ((OWNER . SLOT) . GEOMETRY), one
per NODE-GEOMETRIES pair, the owner from %NODE-SPATIAL-OWNER-NAME.  Every
maintenance path -- insert, remove, rebuild, regenerate, the memory-graph
rebuilds, the overlay -- iterates this (#60, spec §5.2)."
  (let ((class (class-of node)))
    (loop for (slot . geom) in (node-geometries node)
          collect (cons (cons (%node-spatial-owner-name class slot) slot)
                        geom))))

;; Tests swap these.
(declaim (notinline %store-spatial-entry %drop-spatial-entry))
(defun %store-spatial-entry (idx place id geom cells tag)
  "Insert the node ID, at GEOM, into IDX under CELLS.  PLACE is IDX's
(OWNER SLOT), for the warning that it now covers more coarsely."
  (let ((before (spatial-index-coarsest-precision idx)))
    (%insert-spatial-cells idx id cells tag)
    ;; §7.4: an insert whose cover was capped can LOWER the index's coarsest
    ;; occupied precision, which widens every subsequent query's covering
    ;; clamp.  Only this layer can name the node responsible -- the index
    ;; itself sees a bare node-id -- so the warning is emitted here.
    (let ((after (spatial-index-coarsest-precision idx)))
      (when (< after before)
        ;; NO sidecar save here.  The histogram lives in RAM between closes and
        ;; is persisted at CLOSE-GRAPH; a crash (which loses the RAM copy)
        ;; forces recovery, and OPEN-GRAPH re-derives every spatial index from
        ;; the recovered node geometries after replaying the WAL (see the
        ;; crash-recovery rebuild there), so a lost decrease is reconstructed
        ;; from authoritative data rather than from a file written on the hot
        ;; commit path under the transaction-manager lock.  §7.2's silent-miss
        ;; concern is met by that rebuild, not by an incremental write.
        (multiple-value-bind (mnl mnt mxl mxt) (geometry-bbox geom)
          ;; Report REQUESTED vs GRANTED (§7.4): naming only the previous
          ;; coarsest would tell an operator "coarsened to 4 (was 5)" on a
          ;; second coarsening and never reveal that the index was CONFIGURED
          ;; at 7 -- the number they need to judge how far selectivity has
          ;; fallen and what a regenerate would restore.
          (destructuring-bind (owner slot) place
            (warn "Spatial index ~S.~S coarsened to precision ~D ~
                   (configured ~D; previously ~D) for node ~S, bbox (~,4F ~
                   ~,4F ~,4F ~,4F).  Queries on this index now cover at ~
                   precision ~D.  Removing every node stored at that ~
                   precision restores it automatically (the clamp is ~
                   self-healing), or call ~
                   (REGENERATE-SPATIAL-INDEX graph '~S '~S)."
                  owner slot after (spatial-index-precision idx) before
                  id mnl mnt mxl mxt after owner slot)))))))

(defun %drop-spatial-entry (idx place id cells)
  "Remove the node ID from under CELLS of IDX, whose (OWNER SLOT) is PLACE."
  (let ((before (spatial-index-coarsest-precision idx)))
    (%remove-spatial-cells idx id cells)
    ;; Symmetric to the warning above: the clamp is self-healing, so note
    ;; when removing this node gave the index its selectivity back.
    (let ((after (spatial-index-coarsest-precision idx)))
      (when (> after before)
        (log:info "Spatial index ~S.~S recovered to precision ~D (was ~D) ~
after removing node ~S." (first place) (second place) after before id)))))

(defun %spatial-index-node (graph node)
  "Insert NODE into the index of each of its geometries (NODE-GEOMETRIES,
#60), or plan that.

A node whose geometry came from a declared :INDEX slot is keyed by (OWNER . SLOT);
one reported by an application's own NODE-GEOMETRY method has no slot and is keyed
by (METHOD-OWNER . NIL).  Both go through %NODE-SPATIAL-OWNER-NAME, which is also
what %SPATIAL-UNINDEX-NODE uses -- the two must agree exactly or a remove would
miss the entry the insert wrote."
  (unless (deleted-p node)
    (loop for (slot . geom) in (node-geometries node) do
      (let* ((owner (%node-spatial-owner-name (class-of node) slot))
             (idx (%spatial-index-for graph owner slot)))
        (plan-or-do '%store-spatial-entry idx (list owner slot) (id node) geom
                    (%spatial-entry-cells idx geom)
                    (%node-spatial-type-tag node))))))

(defun %spatial-unindex-node (graph node)
  "Remove NODE from the index of each of its geometries (NODE-GEOMETRIES,
#60), or plan that; no-op for an index that does not exist (nothing was ever
written).  Resolves the owner through %NODE-SPATIAL-OWNER-NAME, exactly as
%SPATIAL-INDEX-NODE does."
  (loop for (slot . geom) in (node-geometries node) do
    (let* ((owner (%node-spatial-owner-name (class-of node) slot))
           (idx (spatial-index-for graph owner slot)))
      (when idx
        (plan-or-do '%drop-spatial-entry idx (list owner slot) (id node)
                    (%spatial-entry-cells idx geom))))))

(defgeneric apply-tx-write-to-spatial-index (write graph)
  (:method (write graph) (declare (ignore write graph)) nil))

(defmethod apply-tx-write-to-spatial-index ((write tx-create) graph)
  (%spatial-index-node graph (node write)))

(defmethod apply-tx-write-to-spatial-index ((write tx-update) graph)
  (%spatial-unindex-node graph (old-node write))
  (%spatial-index-node graph (node write)))

;; Where it was stored: it may have been moved, and deleted at once
;; (GH #10060).
(defmethod apply-tx-write-to-spatial-index ((write tx-delete) graph)
  (%spatial-unindex-node graph (old-node write)))

(defgeneric apply-tx-writes-to-spatial-index (writes graph)
  (:method (writes graph)
    (dolist (write writes)
      (apply-tx-write-to-spatial-index write graph))))

;;; Applying transaction vector-segment updates (Phase 2 step 3).
;;;
;;; Mirrors the spatial-index-maintenance pass immediately above: a node's
;;; :vector-index slots (NODE-VECTOR-INDEX-SLOTS) are (re)stored into their
;;; per-(class,slot) VECTOR-SEGMENT on create/update and removed on delete.
;;; The segment keys on node id, so -- like the spatial index -- it is
;;; independent of the MVCC version chains and the reaper.  A segment is
;;; created lazily, on first conforming insert, sized to that first vector's
;;; length.

(defun %conforming-vector-p (v)
  "True when V is a value a vector segment can store."
  (typep v '(simple-array single-float (*))))

(defun %node-segment-value (node slot-name)
  "The conforming vector in NODE's SLOT-NAME, or NIL.  Reads via SLOT-VALUE
directly (NOT slot-boundp) -- persistent slots read as unbound on the backing
CLOS slot, exactly as node-geometry does."
  (let ((v (ignore-errors (slot-value node slot-name))))
    (when (%conforming-vector-p v) v)))

(defun %segment-file (graph owner-name slot-name)
  "OWNER-NAME is the segment's OWNING class (see %VECTOR-INDEX-SLOT-OWNER-NAME /
%SEGMENT-KEY) -- NOT necessarily a node's exact runtime class.  One file per
owner, spanning subclasses."
  (format nil "~A/vseg-~A-~A.dat"
          (location graph)
          (%file-name-part (string-downcase owner-name))
          (%file-name-part (string-downcase slot-name))))

(defun %ensure-segment (graph owner-name slot-name dimension)
  "The segment for (OWNER-NAME, SLOT-NAME), created lazily if absent with
DIMENSION (the length of the first conforming vector).  Registered in the graph's
VECTOR-SEGMENTS table.  OWNER-NAME must be the segment OWNER (from
%SEGMENT-KEY), not a node's exact class -- callers pass the owner name so a
subclass instance is created into, and thereafter maintained in, the ancestor's
segment."
  (let* ((key (cons owner-name slot-name))
         (table (vector-segments graph)))
    (or (gethash key table)
        (let ((path (%segment-file graph owner-name slot-name)))
          (setf (gethash key table)
                ;; Keyed on the FILE, not only on table registration (GH #55).
                ;; CREATE-VECTOR-SEGMENT rewrites the header and free-marks the
                ;; capacity, so creating over an existing file destroys it
                ;; silently -- and an unregistered file is reachable: whenever
                ;; RESTORE-VECTOR-SEGMENTS could not register it at open (owner
                ;; class not yet finalized, a re-added :VECTOR-INDEX leaving a
                ;; stale file, a lazily generated node type), or on a memory
                ;; graph before GH #58 made it restore segments at all.
                (if (probe-file path)
                    (progn
                      (warn "Vector segment ~A exists on disk but was not ~
                             registered at open; adopting it rather than ~
                             overwriting.  Expect this only if its owner class ~
                             was undefined or unfinalized when the graph was ~
                             opened (GH #55)."
                            path)
                      (open-vector-segment path))
                    (create-vector-segment path dimension)))))))

;;; ---------------------------------------------------------------------------
;;; Enforcement (VALIDATE, pre-durability)
;;; ---------------------------------------------------------------------------
;;;
;;; Mirrors VALIDATE-UNIQUE-CONSTRAINTS: a dimension mismatch must abort the
;;; transaction BEFORE FINALIZE-TX-PERSISTENCE / APPLY-TRANSACTION, not during
;;; the apply path.  SEGMENT-PUT's own dimension check (inside
;;; APPLY-TX-WRITE-TO-VECTOR-SEGMENTS) fires too late to prevent drift: by the
;;; time apply-transaction runs, the node write has already been journaled and
;;; applied to the heap, so a SEGMENT-PUT error there leaves a persisted node
;;; with no corresponding segment entry.  Checking here, under the same
;;; manager lock as VALIDATE-UNIQUE-CONSTRAINTS and before anything is
;;; journaled, makes the whole transaction -- node write included -- roll
;;; back cleanly on a mismatch.

(defun validate-vector-segment-dimensions (tx graph)
  "Signal an error if any write in TX would store a :vector-index value whose
length disagrees with the established dimension for that (class, slot) --
established either by an already-committed segment, or by an earlier write
of the SAME (class, slot) within this same transaction (an INTRA hash,
mirroring VALIDATE-UNIQUE-CONSTRAINTS's intra-transaction check).  A
(class, slot) with no established segment and no prior write in this
transaction cannot mismatch -- the first conforming vector seen (from
either source) establishes the dimension."
  (let ((intra (make-hash-table :test 'equal)))
    (dolist (write (writes tx))
      (let ((node (node write)))
        (unless (deleted-p node)
          (dolist (slot (node-vector-index-slots (class-of node)))
            (let ((v (%node-segment-value node slot)))
              (when v
                (let* ((key (%segment-key node slot))
                       (seg (gethash key (vector-segments graph)))
                       (expected (if seg
                                     (segment-dimension seg)
                                     (gethash key intra))))
                  (cond
                    ((null expected)
                     ;; first conforming write of this (owner, slot) in this
                     ;; transaction, and no committed segment yet -- this
                     ;; write establishes the dimension for the rest of TX
                     (setf (gethash key intra) (length v)))
                    ((/= (length v) expected)
                     (error 'vector-dimension-violation
                            :slot slot :owner (car key)
                            :actual (length v) :expected expected))))))))))))

(defun ensure-vector-segment-capacity (tx graph)
  "Grow every vector segment TX writes to until it can hold what TX will put in
it, so APPLY-TRANSACTION provably never has to grow.  Runs in the same
manager-locked, pre-FINALIZE-TX-PERSISTENCE region as
VALIDATE-VECTOR-SEGMENT-DIMENSIONS and for the same reason: %SEG-GROW can signal
 (if it cannot relocate to a larger reservation), and from inside
APPLY-TRANSACTION that signal lands after the node write is journaled, leaving a
persisted node with no segment entry -- invisible to VECTOR-SEARCH, with no error
and no self-correction.

WHY IT GROWS RATHER THAN MERELY VALIDATING.  It used to only validate: it
computed the capacity TX needed and signalled if the segment could not reach it
within its mmap reservation.  Once %SEG-GROW could recover from exhaustion by
re-reserving and relocating (%SEG-ENSURE-RESERVATION), a pure check became
over-eager -- it would abort transactions that would now succeed -- and merely
raising its bound would have replaced a guarantee with a guess about what
relocation might achieve.  Performing the grow HERE keeps the guarantee.

EXACTLY WHAT IS GUARANTEED -- stated carefully, because the obvious phrasing
 (\"validation and apply are serialised under the manager lock, so nothing can
consume the capacity in between\") IS NOT TRUE, and contradicts the paragraph
below about REBUILD-VECTOR-SEGMENT-BATCHED in this very docstring.  The manager
lock serialises COMMITS against each other, and nothing else.  So:

  APPLY-TRANSACTION cannot need to grow ABSENT A CONCURRENT LOCK-FREE MUTATOR.
  After this returns, capacity >= live-count + the distinct new ids TX writes,
  and %SEG-CLAIM-SLOT therefore takes either a free-list slot or the LIVE index
  with live < capacity -- it cannot reach its %SEG-GROW branch.  No other
  COMMIT can invalidate that, because commits are serialised here.

  REBUILD-VECTOR-SEGMENT-BATCHED can.  It deliberately runs WITHOUT the manager
  lock (see below) and raises LIVE-COUNT via SEGMENT-PUT.  If it interleaves
  between this function and apply, apply's %SEG-CLAIM-SLOT can find
  live >= capacity and reach %SEG-GROW after all -- inside apply, POST-DURABILITY.
  That is not a regression: wave 1's validate-only version had the identical
  hole.  And it is BENIGN while relocation is on, because that grow relocates
  and succeeds.  The wave-1 failure mode -- a persisted node with no segment
  entry -- returns only if *SEGMENT-RELOCATE-ON-EXHAUSTION* is NIL or relocation
  genuinely fails (out of address space) at that exact moment.
  Do not paper over this by claiming a serialisation that does not exist; if it
  ever needs closing, the fix is to make the batched rebuild's SEGMENT-PUTs
  visible to the pre-flight, not to reword the guarantee.

TWO ACCEPTED CONSEQUENCES, stated here rather than left implied:

  1. A transaction that fails LATER leaves an over-sized segment.  Only
     FINALIZE-TX-PERSISTENCE and APPLY-TRANSACTION remain after this point, so
     the window is small, but it is real.  It is harmless: capacity is not
     semantic.  LIVE-COUNT is untouched, no id-array cell is claimed, and the
     freshly added cells are free-marked exactly as %SEG-GROW always marks them,
     so the segment stays fully consistent -- the file is merely larger than it
     needed to be, and the next transaction uses the space.

  2. A crash MID-GROW leaves the segment dirty, so RESTORE-VECTOR-SEGMENTS
     rebuilds it at the next open.  That is the pre-existing recovery path and
     this does not make it worse -- but note it leans on wave 1: before rebuilds
     were created at the corpus size, that automatic rebuild could not complete
     above 131,072 entries.

Every per-segment access here takes the segment's OWN LOCK -- the read side while
counting new ids, the WRITE side around the grow (which mutates the segment and
may relocate its mapping).  Holding the manager
lock is NOT sufficient: REBUILD-VECTOR-SEGMENT-BATCHED deliberately runs WITHOUT
the manager lock (a long hold would stall every commit) and mutates LIVE-COUNT,
CAPACITY and the ID->SLOT table via SEGMENT-PUT while commits are in flight.
Unlocked, ID->SLOT could be read mid-rehash (undefined behaviour), and the
byte-wise header reads could tear -- either aborting a legitimate transaction or,
worse, missing a real exhaustion and failing after durability, which is precisely
what this function exists to prevent.  (REBUILD-VECTOR-SEGMENT, the non-batched
one, IS quiescent -- it runs only from RESTORE-VECTOR-SEGMENTS during OPEN-GRAPH
-- so it is not the reason for the lock.)  Lock order is manager -> segment, the
existing direction, and the batched rebuild never takes the manager lock, so no
inversion is possible.

The free list needs no separate accounting, and this is already tight against
it: SEGMENT-REMOVE decrements LIVE-COUNT while pushing the slot onto the free
list, and SEGMENT-PUT increments LIVE-COUNT even when it pops a freed slot, so
live + free = highwater <= capacity, and REQUIRED <= CAPACITY exactly when no
grow is needed.  Do not \"fix\" it by crediting the free list.  The one real
conservatism is that deletes in the SAME transaction are not credited, so a
transaction that frees at least as many slots as it claims can still grow the
segment it did not have to.  That wastes space, which is recoverable; failing
after durability is not.

A (owner, slot) with no committed segment yet is skipped -- there is nothing to
grow, since the segment does not exist until APPLY-TRANSACTION creates it, and
CREATE-VECTOR-SEGMENT sizes both the file and its reservation for
INITIAL-CAPACITY (1024) slots.  Such a segment can still need to grow inside
APPLY-TRANSACTION, if ONE transaction inserts more new vectors than the fresh
reservation covers (over a GiB of vectors in a single transaction, with the
defaults) -- not reachable per-document, but reachable by a bulk loader
committing a whole corpus at once.  That residual gap is now much narrower than
it was: %SEG-GROW relocates rather than signalling, so it fails only if the
process is out of address space."
  ;; Overwhelmingly common case: no vector segments at all.  Cost nothing there.
  (when (plusp (hash-table-count (vector-segments graph)))
    (let ((new-ids (make-hash-table :test 'equal)))
      ;; Count DISTINCT new ids per segment key: an id already in the segment
      ;; reuses its slot, and the same id written twice in one transaction still
      ;; claims only one.  The per-key set is a hash table, not a list: a bulk
      ;; transaction would otherwise cost O(n^2) 16-byte EQUALP comparisons
      ;; while holding the manager lock, blocking every other commit.
      (dolist (write (writes tx))
        (let ((node (node write)))
          (unless (deleted-p node)
            (dolist (slot (node-vector-index-slots (class-of node)))
              (let ((v (%node-segment-value node slot)))
                (when v
                  (let* ((key (%segment-key node slot))
                         (seg (gethash key (vector-segments graph))))
                    (when (and seg
                               (with-read-lock ((segment-lock seg))
                                 (null (%seg-slot-of seg (id node)))))
                      (setf (gethash (id node)
                                     (or (gethash key new-ids)
                                         (setf (gethash key new-ids)
                                               (make-hash-table :test 'equalp))))
                            t)))))))))
      (maphash
       (lambda (key ids)
         (let ((seg (gethash key (vector-segments graph))))
           ;; WRITE lock, not the read lock this used to take: the grow below
           ;; mutates the segment (and may relocate its mapping), which is
           ;; exactly what the segment's write side exists to make exclusive.
           ;; Lock order is unchanged -- manager -> segment.
           (with-write-lock ((segment-lock seg))
             (let ((required (+ (segment-live-count seg)
                                (hash-table-count ids))))
               (when (> required (segment-capacity seg))
                 ;; PRE-FLIGHT THE RESERVATION ONCE, FOR THE FULL TARGET.
                 ;; %SEG-GROW would re-reserve per doubling, and would signal
                 ;; from whichever doubling actually overruns -- i.e. possibly
                 ;; after earlier doublings have already extended the file and
                 ;; bumped CAPACITY, and carrying PATH instead of the OWNER and
                 ;; SLOT this pre-flight exists to add.  Obtaining a reservation
                 ;; that covers the FINAL capacity up front makes the abort
                 ;; genuinely atomic -- nothing changed at all -- whether
                 ;; relocation is switched off or attempted and failed.  It also
                 ;; costs at most one relocation for the whole grow instead of
                 ;; one per doubling.  The loop below then finds every
                 ;; intermediate %SEG-ENSURE-RESERVATION a no-op.
                 (let ((cap (segment-capacity seg)))
                   (loop while (< cap required) do (setf cap (* 2 cap)))
                   (let ((needed (%seg-file-bytes cap (segment-dimension seg))))
                     (handler-case
                         (%seg-ensure-reservation (segment-mmap seg) needed cap)
                       (vector-segment-capacity-exhausted (e)
                         ;; Re-signal naming the segment.  %SEG-ENSURE-RESERVATION
                         ;; knows only the path; REQUIRED is the transaction's
                         ;; own figure, which is the one an operator wants.
                         (error 'vector-segment-capacity-exhausted
                                :owner (car key) :slot (cdr key)
                                :required required :needed-bytes needed
                                :reserved (vsce-reserved e)
                                :reason (vsce-reason e))))))
                 ;; Now actually grow, so APPLY-TRANSACTION cannot need to.
                 ;; The reservation is already large enough, so no doubling
                 ;; below can signal.
                 (loop while (> required (segment-capacity seg))
                       do (%seg-grow seg)))))))
       new-ids))))

(defgeneric apply-tx-write-to-vector-segments (write graph)
  (:method (write graph) (declare (ignore write graph)) nil)
  ;; In an open's replay a segment may be of another width than the
  ;; vectors the log holds for it: one restored from before a reset
  ;; that the caller chose to restore across.  It is built again from
  ;; the nodes after the replay (REBUILD-MISMATCHED-SEGMENTS).
  (:method :around (write graph)
    (declare (ignorable graph))
    (if (eq *replay-segment-rebuilds* :none)
        (call-next-method)
        (handler-case (call-next-method)
          (vector-dimension-mismatch ()
            (let ((node (node write)))
              (dolist (slot (node-vector-index-slots (class-of node)))
                (pushnew (%segment-key node slot)
                         *replay-segment-rebuilds* :test #'equal))))))))

(defun rebuild-mismatched-segments (graph)
  "Build again each vector segment of GRAPH that the replay marked, at
the width its nodes have now.  => how many."
  (let ((keys (if (listp *replay-segment-rebuilds*)
                  *replay-segment-rebuilds*
                  '())))
    (dolist (key keys (length keys))
      (log:warn "Vector segment ~A was of another width than the ~
vectors the log holds for it; building it again from the nodes." key)
      (rebuild-vector-segment graph (car key) (cdr key) :dimension t))))

(defmethod apply-tx-write-to-vector-segments ((write tx-create) graph)
  (let ((node (node write)))
    (when (not (deleted-p node))
      (dolist (slot (node-vector-index-slots (class-of node)))
        (let ((v (%node-segment-value node slot)))
          (when v
            (let* ((key (%segment-key node slot))
                   (seg (%ensure-segment graph (car key) slot (length v))))
              (segment-put seg (id node) v))))))))

(defmethod apply-tx-write-to-vector-segments ((write tx-update) graph)
  (let* ((new-node (node write)))
    (dolist (slot (node-vector-index-slots (class-of new-node)))
      (let* ((key (%segment-key new-node slot))
             (v (and (not (deleted-p new-node)) (%node-segment-value new-node slot))))
        (if v
            (let ((seg (%ensure-segment graph (car key) slot (length v))))
              (segment-put seg (id new-node) v))
            ;; value cleared/invalidated or node now deleted -> drop any entry
            ;; from the OWNER's segment (gethash on the owner key, not the
            ;; node's exact class -- a subclass's entry lives there too)
            (let ((seg (gethash key (vector-segments graph))))
              (when seg (segment-remove seg (id new-node)))))))))

(defun %vector-unindex-node (graph node)
  "Take NODE out of every vector segment of GRAPH."
  (dolist (slot (node-vector-index-slots (class-of node)))
    (let ((seg (gethash (%segment-key node slot) (vector-segments graph))))
      (when seg (segment-remove seg (id node))))))

(defmethod apply-tx-write-to-vector-segments ((write tx-delete) graph)
  (%vector-unindex-node graph (node write)))

(defgeneric apply-tx-writes-to-vector-segments (writes graph)
  (:method (writes graph)
    (dolist (write writes) (apply-tx-write-to-vector-segments write graph))))

;; NB: the old free-the-prior-version GARBAGE-COLLECT-HEAP is gone.  Under MVCC
;; the prior version is retained (archived + chained) and reclaimed later by
;; REAP-OLD-VERSIONS; freeing it at commit would orphan the version chain.

(defvar *after-apply-tx-writes-hook* nil
  "When non-nil, a zero-argument function called after apply-tx-writes but
before apply-tx-writes-to-views.  The hook fires once and self-clears.
Intended for durability tests that need to simulate a crash between the
lhash write and the view update, leaving a pending .txn file for recovery.")

(defun filter-writes (writes filter)
  "Keep only the WRITES whose node FILTER accepts; with no FILTER, keep all.
Used for subset replication: a slave applies just the writes its filter accepts."
  (if filter
      (remove-if-not (lambda (w) (funcall filter (node w))) writes)
      writes))

;;; --- Subset-replication reconciliation -------------------------------------
;;;
;;; Plain FILTER-WRITES keeps a write iff its (new) node passes the filter.  That
;;; is wrong for a node that CROSSES the subset boundary on an update: a node that
;;; leaves the subset would be dropped, leaving the slave holding a stale in-subset
;;; copy; a node that enters the subset would be applied as an update the slave
;;; cannot satisfy (it never had the node).  RECONCILE-SLAVE-WRITES fixes both by
;;; considering the filter AND whether the slave currently holds the node:
;;;
;;;   update, passes, slave has it      -> apply update
;;;   update, passes, slave lacks it    -> apply as CREATE (node entered subset)
;;;   update, fails,  slave has it      -> apply as DELETE (node left subset)
;;;   update, fails,  slave lacks it    -> drop
;;;   create, passes / delete, present  -> keep; otherwise drop
;;;
;;; This is the generic predicate-filtered-replication MECHANISM (it works for any
;;; REPLICATION-FILTER, spatial or not); the area predicate itself is supplied by
;;; the application (e.g. MAKE-SPATIAL-REPLICATION-FILTER).

(defun %slave-current-node (node graph)
  "The slave's live local node with NODE's id (a vertex or edge), or NIL."
  (etypecase node
    (vertex (lookup-vertex (id node) :graph graph))
    (edge   (lookup-edge (id node) :graph graph))))

(defun %slave-has-node-p (node graph)
  (let ((n (%slave-current-node node graph)))
    (and n (not (deleted-p n)))))

(defun %make-slave-delete-write (write graph)
  "A tx-delete that removes the node from the slave because it left the subset.
Built from the slave's CURRENT local node (so the MVCC archive/chain uses local
heap addresses), mirroring DELETE-NODE."
  (let ((current (%slave-current-node (node write) graph)))
    (when current
      (let ((deleted (copy current)))
        (setf (bytes deleted) (bytes current)
              (deleted-p deleted) t)
        (make-instance 'tx-delete :node deleted :old-node current)))))

(defun reconcile-slave-write (write new-passes present graph)
  "Map one incoming WRITE to the write the slave should apply (or NIL to drop),
given whether its new node passes the filter and whether the slave holds it.
NB: tx-delete is a subclass of tx-update, so it must be matched first."
  (typecase write
    (tx-delete (and present write))
    (tx-create (and new-passes write))
    (tx-update
     (cond ((and new-passes present) write)
           (new-passes (make-instance 'tx-create :node (node write)))
           (present (%make-slave-delete-write write graph))
           (t nil)))
    (t (and new-passes write))))

(defun reconcile-slave-writes (writes filter graph)
  "FILTER-WRITES with boundary-crossing reconciliation (see commentary above).
With no FILTER, returns WRITES unchanged."
  (if (null filter)
      writes
      (loop for w in writes
            for reconciled = (reconcile-slave-write
                              w
                              (funcall filter (node w))
                              (%slave-has-node-p (node w) graph)
                              graph)
            when reconciled collect it)))

(defun %device-replay-p (graph)
  "GRAPH when it is a device's store, whose replay reconciles, else NIL
(GH #10121)."
  (and (peer-graph-p graph) (eq (peer-role graph) :device) graph))

(defun reconcile-absent-writes (writes graph)
  "WRITES as a device's replay applies them (GH #10121).  What a device
pulled has no log record, so a restore from a checkpoint, or a kill of
a memory device, leaves ops of its own on nodes that are not in the
store: an update of one becomes a create, and a delete of one is left
out.  The full sync that follows brings the rest.  A node that an
earlier write of WRITES makes is there: a transaction can make a node
and delete it.  => the writes, and true when one was changed or left
out: a pull was lost."
  (let ((made (make-hash-table :test 'equalp))
        (lost-p nil))
    (flet ((there-p (node)
             (or (gethash (id node) made)
                 (%slave-current-node node graph))))
      (values
       (loop for write in writes
             for node = (node write)
             ;; TX-DELETE is a TX-UPDATE: it is matched first.
             append (typecase write
                      (tx-delete
                       (cond ((there-p node) (list write))
                             (t (setf lost-p t)
                                nil)))
                      (tx-update
                       (cond ((there-p node) (list write))
                             (t (setf (gethash (id node) made) t
                                      lost-p t)
                                (list (make-instance 'tx-create
                                                     :node node)))))
                      ;; A create: what it makes is there.
                      (t
                       (setf (gethash (id node) made) t)
                       (list write))))
       lost-p))))

(defgeneric write-plan-of (transaction)
  (:documentation "TRANSACTION's plan, or NIL: a replay, a slave, a
restore and a pull have none, and call the application's code as they
write (GH #10046).")
  (:method (transaction)
    (declare (ignore transaction))
    nil)
  (:method ((transaction tx))
    (write-plan transaction)))

(defgeneric apply-transaction (transaction graph)
  (:method (transaction graph)
    (with-transaction-lock (transaction)
      (let* ((plan (write-plan-of transaction))
             (writes (if plan
                         (write-plan-writes plan)
                         (writes transaction)))
             ;; Bind *GRAPH* to the target so every index-maintenance sink
             ;; that still defaults its graph/heap to *GRAPH* (e.g. index-list
             ;; deserialization) targets THIS graph, not whatever is ambient
             ;; on a slave/replay/multi-graph apply thread.  Defense-in-depth:
             ;; the helpers below already thread GRAPH explicitly.
             (*graph* graph)
             ;; MVCC: every write in this transaction is stamped with this id.
             (*commit-epoch* (transaction-id transaction))
             ;; A pass runs here even inside another transaction's plan.
             (*planned-steps* :none)
             (count-pass nil))
        ;; Subset replication: on a slave with a replication-filter, drop the
        ;; writes outside its subset BEFORE applying, so the lhash, views and
        ;; spatial index all stay consistent.  The highest-transaction-id is
        ;; still advanced below, so filtered transactions are not re-requested.
        (when (and (slave-graph-p graph) (null plan))
          (setq writes (reconcile-slave-writes
                        writes (replication-filter graph) graph)))
        ;; A device's replay: what it pulled has no record.  A write
        ;; that had to be reconciled shows that a pull was lost, with
        ;; or without a restore: the store is marked for a full sync
        ;; before the write is applied (GH #10121).
        (when (eq *reconcile-absent-writes* graph)
          (multiple-value-bind (reconciled lost-p)
              (reconcile-absent-writes writes graph)
            (setq writes reconciled)
            (when (and lost-p
                       (not (probe-file (peer-resync-needed-file graph))))
              (%mark-device-restored (location graph)))))
        ;; The counts are planned and recorded before a write reaches
        ;; the heap, and set in the count pass's place (GH #521).
        (setq count-pass (prepare-count-pass transaction writes graph))
        (apply-tx-writes writes graph)
        (when *after-apply-tx-writes-hook*
          (let ((hook *after-apply-tx-writes-hook*))
            (setf *after-apply-tx-writes-hook* nil)
            (funcall hook)))
        (cond (plan
               (store-view-plans (write-plan-views plan) graph)
               (store-planned-steps (write-plan-spatial plan)))
              (t
               (apply-tx-writes-to-views writes graph)
               (apply-tx-writes-to-spatial-index writes graph)))
        (apply-tx-writes-to-vector-segments writes graph)
        (cond (plan
               (store-planned-steps (write-plan-unique plan))
               (store-planned-steps (write-plan-secondary plan)))
              (t
               (apply-tx-writes-to-unique-indexes writes graph) ; issue #6
               (apply-tx-writes-to-secondary-indexes writes graph)))
        (finish-count-pass count-pass writes graph) ; GH #361, #521
        (persist-highest-transaction-id (transaction-id transaction) graph)
        ;; After the mark: the transaction is whole without it, and no
        ;; replay comes back for it.  The next change of a node removes
        ;; what stays (GH #10043, its plan's task 7; GH #10077).
        (handler-case (reap-old-versions writes graph)
          (error (c)
            (log:error "Transaction ~D is applied, but old versions of ~
its nodes could not be removed (~A)"
                       (transaction-id transaction) c)))))))

;;;
;;; Serializing a transaction
;;;
;;; A transaction is serialized as a header chunk followed by a number
;;; of tx-write chunks.
;;;
;;; The transaction header is as follows:
;;;
;;;   - 8 bytes for the header size (fixed)
;;;
;;;   - 1 byte for flags: +TX-APPLIED+ in the .txn file of a transaction
;;;     that is applied, or refused; 0 otherwise, and always in a log and
;;;     on the wire (GH #10027)
;;;
;;;   - 1 byte for type (#\x72)
;;;
;;;   - 8 bytes for the transaction id
;;;
;;;   - 8 bytes for the tx-write count
;;;
;;;   - 8 bytes for the total size of following tx-writes
;;;

(defclass tx-header ()
  ((transaction-id
    :initarg :transaction-id
    :reader transaction-id)
   (write-count
    :initarg :write-count
    :accessor write-count)
   (write-size
    :initarg :write-size
    :accessor write-size
    :documentation "The number of bytes of serialized tx-write data
    following the tx-header.")
   (writes
    :initarg :writes
    :accessor writes)
   (op
    :initform nil
    :accessor tx-op
    :documentation "From a peer's .txn file, the identity of the op in
    it: (OP-ID ORIGIN LAMPORT).")
   (stamps
    :initform '()
    :accessor tx-stamps
    :documentation "From such a file, the changes the op makes to the
    field stamps, for APPLY-STAMP-CHANGES (GH #10041).")
   (graph
    :initarg :graph
    :accessor graph)))

(alexandria:define-constant +tx-header-size+ (+ 8 1 1 8 8 8))
(alexandria:define-constant +tx-header-type-code+ (char-code #\t))

(defun make-tx-header-vector ()
  (make-byte-vector +tx-header-size+))

;; The transaction-id's byte offset in the serialized header (and so in
;; the tx file): 8-byte size + 1 flag + 1 type code.  PREPARE writes 0
;; here; FINALIZE-TX-PERSISTENCE writes the id under the commit lock,
;; before the rename, and feed-journaling graphs patch it into the
;; in-memory bytes (#422, #537).
(defconstant +tx-header-id-offset+ 10)

(defconstant +tx-header-flags-offset+ 8)
(defconstant +tx-applied+ 1
  "In the flags of a .txn file: no open replays it (GH #10027).")

(defun serialize-tx-header (tx vector offset id)
  (serialize-uint64 vector +tx-header-size+ offset)
  (incf offset 8)
  ;; Skip flags
  (incf offset)
  (setf (aref vector offset) +tx-header-type-code+)
  (incf offset)
  (serialize-uint64 vector id offset)
  (incf offset 8)
  (let ((writes (writes tx)))
    (serialize-uint64 vector (length writes) offset)
    (incf offset 8)
    (let ((total-size (reduce #'+ writes :key 'tx-write-vector-size)))
      (serialize-uint64 vector total-size offset)
      (incf offset 8)
      (values vector offset))))

(defun deserialize-tx-header-vector (vector)
  ;; Skip the size and flags and type
  (let ((offset 10))
    (let ((transaction-id (deserialize-uint64 vector offset))
          (write-count (deserialize-uint64 vector (+ offset 8)))
          (write-size (deserialize-uint64 vector (+ offset 16))))
      (make-instance 'tx-header
                     :transaction-id transaction-id
                     :write-count write-count
                     :write-size write-size))))

(defun tx-header-vector (tx &optional (id (transaction-id tx)))
  (let ((vector (make-tx-header-vector)))
    (values (serialize-tx-header tx vector 0 id))))

(defun past-end-p (stream size)
  "True when STREAM, if it is a file's, has fewer than SIZE octets left.
Asked only of a SIZE large enough to matter: a damaged file can hold any."
  (and (> size 65536)
       (typep stream 'file-stream)
       (> size (- (file-length stream) (file-position stream)))))

(defun read-uint64-sized-vector (stream)
  (let ((size-vector (make-byte-vector 8)))
    (let ((last-position (read-sequence size-vector stream)))
      (when (= 0 last-position)
        (return-from read-uint64-sized-vector nil))
      (unless (= 8 last-position)
        (error "Could not read size information from ~A" stream))
      (let ((size (deserialize-uint64 size-vector 0)))
        (when (past-end-p stream (- size 8))
          (error "A packet of ~D bytes is not all in ~A" size stream))
        (let ((vector (make-byte-vector size)))
          (setf last-position (read-sequence vector stream :start 8))
          (unless (= last-position size)
            (error "Could not read to ~D  (got ~D) bytes from ~A"
                   size last-position stream))
          (replace vector size-vector)
          vector)))))


;;; Serializing tx-writes
;;;
;;; A tx-write consists of a header followed by one or two serialized
;;; nodes.
;;;
;;; tx-write header:
;;;
;;;   - 8 bytes for total tx-write size
;;;
;;;   - 1 byte for flags; currently unused
;;;
;;;   - 1 byte for type (#x63 for create, #x75 for update, #x64 for delete)
;;;
;;;   - 1 byte for node count
;;;
;;; A node:
;;;
;;;   - 8 bytes for size
;;;
;;;   - 1 byte flags; currently unused
;;;
;;;   - 1 byte for type (#x65 for edge, #x76 for vertex)
;;;
;;;   - 16 bytes for uuid
;;;
;;;   - 1 bytes for node header size
;;;
;;;   - N bytes for node header
;;;
;;;   - M bytes for node heap value
;;;



;;; Serialize a single node

(alexandria:define-constant +transaction-node-base-header-size+
    (+ 8 1 16 1 1))
(alexandria:define-constant +transaction-node-edge-code+ (char-code #\e))
(alexandria:define-constant +transaction-node-vertex-code+ (char-code #\v))

(defun transaction-node-header-size (node)
  (etypecase node
    (edge +edge-header-size+)
    (vertex +node-header-size+)))

(defun transaction-node-vector-size (node)
  (+ +transaction-node-base-header-size+
     (transaction-node-header-size node)
     (if (typep (bytes node) 'sequence)
         (length (bytes node))
         0)))

(defun transaction-node-type-code (node)
  (etypecase node
    (edge +transaction-node-edge-code+)
    (vertex +transaction-node-vertex-code+)))

(defun serialize-transaction-node-header (node vector offset)
  (etypecase node
    (edge
     (serialize-edge-head vector node offset))
    (vertex
     (serialize-node-head vector node offset))))

(defun serialize-transaction-uuid (uuid vector offset)
  (replace vector uuid :start1 offset))

(defun deserialize-transaction-uuid (vector offset)
  (subseq vector offset (+ offset 16)))

(defun serialize-transaction-node (node vector offset)
  (let* ((size (transaction-node-vector-size node))
         (type-code (transaction-node-type-code node))
         (header-size (transaction-node-header-size node))
         (bytes (bytes node))
         (flags 0))
    ;; 8 byte size
    (serialize-uint64 vector size offset)
    (incf offset 8)
    ;; 1 byte (unused) flags
    (set-byte vector offset flags)
    (incf offset)
    ;; 1 byte type
    (set-byte vector offset type-code)
    (incf offset)
    ;; 16 byte uuid
    (serialize-transaction-uuid (id node) vector offset )
    (incf offset 16)
    ;; 1 byte node header size
    (set-byte vector offset header-size)
    (incf offset)
    ;; header-size bytes of node header
    (serialize-transaction-node-header node vector offset)
    (incf offset header-size)
    ;; (length bytes) of node bytes
    (when (typep bytes 'sequence)
      (replace vector bytes :start1 offset)
      (incf offset (length bytes)))
    offset))

(defun transaction-node-vector (node)
  (let* ((size (transaction-node-vector-size node))
         (vector (make-byte-vector size))
         (offset 0))
    (serialize-transaction-node node vector offset)
    vector))

(defun deserialize-edge-transaction-node-vector (vector id
                                                 header-offset
                                                 data-offset
                                                 end)
  (let* ((edge (deserialize-edge-head vector header-offset))
         (bytes (subseq vector data-offset end)))
    (setf (id edge) id)
    (if (> (length bytes) 0)
        (progn
          (setf (data edge) (deserialize bytes))
          (setf (bytes edge) bytes))
        (setf (data edge) nil))
    edge))

(defun deserialize-vertex-transaction-node-vector (vector id
                                                   header-offset
                                                   data-offset
                                                   end)
  (let ((vertex (deserialize-vertex-head vector header-offset))
        (bytes (subseq vector data-offset end)))
    (setf (id vertex) id)
    (if (> (length bytes) 0)
        (progn
          (setf (data vertex) (deserialize bytes))
          (setf (bytes vertex) bytes))
        (setf (data vertex) nil))
    vertex))

;; Envelope's header-size byte MUST match this image's current head layout
;; before any head byte is interpreted -- a version-gate bypass (or a stale
;; on-disk txn-log predating a head-size change) would otherwise misparse
;; head fields as data, not fail loudly. Defense in depth for GH #206 gap 2;
;; the version/schema gates (peer-streaming.lisp) are the primary contract.
(define-condition node-head-size-mismatch-error (error)
  ((expected :initarg :expected :reader node-head-size-mismatch-expected)
   (actual   :initarg :actual   :reader node-head-size-mismatch-actual)
   (kind     :initarg :kind     :reader node-head-size-mismatch-kind))
  (:report (lambda (c s)
             (format s "Node head size mismatch for ~A: expected ~A byte~:P, ~
got ~A (old-format or corrupt wire data, refused rather than misparsed; ~
GH #206)"
                     (node-head-size-mismatch-kind c)
                     (node-head-size-mismatch-expected c)
                     (node-head-size-mismatch-actual c)))))

(defun deserialize-transaction-node-vector (vector &optional (offset 0))
  "Return the edge or vertex represented by VECTOR."
  (let (size uuid type header-size end)
    (setf size (deserialize-uint64 vector offset))
    (setf end (+ offset size))
    (incf offset 8)
    ;; Skip flags
    (incf offset)
    (setf type (get-byte vector offset))
    (incf offset)
    (setf uuid (deserialize-transaction-uuid vector offset))
    (incf offset 16)
    (setf header-size (get-byte vector offset))
    (incf offset)
    ;; Validate BEFORE any head byte is interpreted (below).
    (let ((expected (cond ((eql type +transaction-node-edge-code+)
                           +edge-header-size+)
                          ((eql type +transaction-node-vertex-code+)
                           +node-header-size+)
                          (t
                           (error "Unknown transaction node type ~S" type)))))
      (unless (= header-size expected)
        (error 'node-head-size-mismatch-error
               :expected expected :actual header-size
               :kind (if (eql type +transaction-node-edge-code+)
                         :edge
                         :vertex))))
    (let* ((header-offset offset)
           (data-offset (+ offset header-size))
           ;; TYPE is one of the two: the check above refused any other.
           (node
            (if (eql type +transaction-node-edge-code+)
                (deserialize-edge-transaction-node-vector vector
                                                          uuid
                                                          header-offset
                                                          data-offset
                                                          end)
                (deserialize-vertex-transaction-node-vector vector
                                                            uuid
                                                            header-offset
                                                            data-offset
                                                            end))))
      (values node end))))

;;; Serialize a tx-write

(alexandria:define-constant +tx-write-header-size+ (+ 8 1 1 1))
(alexandria:define-constant +tx-write-create-code+ (char-code #\c))
(alexandria:define-constant +tx-write-update-code+ (char-code #\u))
(alexandria:define-constant +tx-write-delete-code+ (char-code #\d))

(defun tx-write-vector-size (tx-write)
  (+ +tx-write-header-size+
     (transaction-node-vector-size (node tx-write))
     (if (typep tx-write 'tx-update)
         (transaction-node-vector-size (old-node tx-write))
         0)))

(defgeneric tx-write-vector-code (tx-write)
  (:method ((write tx-create))
    +tx-write-create-code+)
  (:method ((write tx-update))
    +tx-write-update-code+)
  (:method ((write tx-delete))
    +tx-write-delete-code+))

(defgeneric tx-write-node-count (tx-write)
  (:method ((write tx-write))
    1)
  (:method ((write tx-update))
    2))

(defun tx-write-vector (tx-write)
  "Serialize TX-WRITE to a byte vector and return the vector."
  (let* ((size (tx-write-vector-size tx-write))
         (vector (make-byte-vector size))
         (node-count (tx-write-node-count tx-write))
         (offset 0))
    ;; 8 byte size
    (serialize-uint64 vector size offset)
    (incf offset 8)
    ;; 1 byte flag (unused)
    (incf offset 1)
    ;; 1 byte type code
    (set-byte vector offset (tx-write-vector-code tx-write))
    (incf offset 1)
    ;; 1 byte count
    (set-byte vector offset node-count)
    (incf offset 1)
    ;; Nodes
    (setf offset (serialize-transaction-node (node tx-write)
                                             vector
                                             offset))
    (when (= 2 node-count)
      (setf offset (serialize-transaction-node (old-node tx-write)
                                               vector
                                               offset)))
    (values vector offset)))

(defun tx-write-class (type-code)
  "Return the class name designated by TYPE-CODE."
  (cond ((eql type-code +tx-write-create-code+)
         'tx-create)
        ((eql type-code +tx-write-update-code+)
         'tx-update)
        ((eql type-code +tx-write-delete-code+)
         'tx-delete)
        (t
         (error "Unknown type code ~S" type-code))))

(defun deserialize-tx-write-vector (vector)
  ;; Skip the size and flags
  (let* ((offset 9)
         type-code count node class)
    (setf type-code (get-byte vector offset))
    (setf class (tx-write-class type-code))
    (incf offset)
    (setf count (get-byte vector offset))
    (incf offset)
    (setf (values node offset)
          (deserialize-transaction-node-vector vector offset))
    (if (= count 2)
        (let ((old-node (deserialize-transaction-node-vector vector offset)))
          ;; The wire/txn copy of OLD-NODE carries the writer's LOCAL heap
          ;; addresses + epoch (the master's, for a replicated tx), which are
          ;; meaningless here.  Re-derive them from THIS graph's current node so
          ;; ARCHIVE-NODE-VERSION builds a correct local version chain (the MVCC
          ;; prev-pointer is a local heap address and must never be copied across
          ;; the wire).  COMMIT-EPOCH of the new live head is re-stamped from the
          ;; transaction-id in APPLY-TRANSACTION, so it stays consistent.
          (log:debug "FINDING PROPER DATA-POINTER FOR ~A (~A)"
                     (id old-node) (data-pointer old-node))
          (let ((local-old-node (if (vertex-p old-node)
                                    (lookup-vertex (id old-node))
                                    (lookup-edge (id old-node)))))
            (when local-old-node
              (setf (data-pointer old-node)  (data-pointer local-old-node)
                    (prev-pointer old-node)  (prev-pointer local-old-node)
                    (commit-epoch old-node)  (commit-epoch local-old-node))))
          (make-instance class
                         :node node
                         :old-node old-node))
        (make-instance class :node node))))

;;; Saving tx-writes to a file

(defun save-bytes-component-vector (vector tx)
  (push vector (bytes-components tx)))

(defun initialize-bytes-from-components (tx)
  (let* ((components (bytes-components tx))
         (length (reduce #'+ components :key 'length))
         (bytes (make-byte-vector length))
         (offset 0))
    (dolist (component (reverse components))
      (replace bytes component :start1 offset)
      (incf offset (length component)))
    (setf (bytes-components tx) nil)
    (setf (bytes tx) bytes)))

;; A test swaps it; ECL would compile a same-file call directly.
(declaim (notinline assemble-tx-bytes))
(defun assemble-tx-bytes (tx)
  "Serialize TX into its BYTES slot with header id 0: the bytes of its
.txn file as PREPARE-TX-PERSISTENCE writes it.  Returns them."
  (save-bytes-component-vector (tx-header-vector tx 0) tx)
  (dolist (write (writes tx))
    (save-bytes-component-vector (tx-write-vector write) tx))
  (initialize-bytes-from-components tx))

(defun load-tx-header (stream)
  (let ((vector (read-uint64-sized-vector stream)))
    (when vector
      (deserialize-tx-header-vector vector))))

(defun load-one-tx-write (stream)
  "Load a single write node from STREAM. Returns NIL if no writes are
left in the stream."
  (let ((vector (read-uint64-sized-vector stream)))
    (when vector
      (deserialize-tx-write-vector vector))))

(defun load-tx-file (file)
  (with-open-file (stream file :element-type '(unsigned-byte 8))
    (let ((tx-header (load-tx-header stream)))
      (setf (writes tx-header)
            (loop for i from 0
               repeat (write-count tx-header)
               for node = (load-one-tx-write stream)
               unless node do (error "Too few writes in ~A: expected ~A, ended at ~A"
                                     file
                                     (write-count tx-header)
                                     i)
               collect node))
      (setf (tx-op tx-header) (read-op-identity stream)
            (tx-stamps tx-header) (read-peer-record stream))
      tx-header)))

(defgeneric persistent-transaction-directory (graph)
  (:method (graph)
    (merge-pathnames "tx/" (location graph))))

(defgeneric transaction-pathname (transaction)
  (:method (transaction)
    (make-pathname :name (format nil "~16,'0X" (transaction-id transaction))
                   :type "txn"
                   :defaults (persistent-transaction-directory
                              (graph transaction)))))

(defun transaction-prepare-pathname (transaction)
  "A unique per-attempt temp pathname, keyed by SEQUENCE-NUMBER (the
transaction-id is not yet assigned at prepare time).  Type \"txn-tmp\" so
RECOVERY-TRANSACTION-FILES (which scans \"txn\" files) ignores it even if a
crash orphans one."
  (make-pathname :name (format nil "prep-~16,'0X" (sequence-number transaction))
                 :type "txn-tmp"
                 :defaults (persistent-transaction-directory
                            (graph transaction))))

;;; ---------------------------------------------------------------------------
;;; Peer replication (WP-0): the peer-meta packet.
;;;
;;; A peer-graph prefixes each transaction it journals to its feed with a
;;; self-size-framed peer-meta packet carrying the authored op's identity and
;;; logical clock, so the op can be deduped across re-homing (design §3) and
;;; ordered for conflict resolution (Branch B).  The inner transaction (tx-header
;;; + tx-writes) follows in the standard format, so the peer transport reads the
;;; peer-meta packet first, then the ordinary tx packets.  Layout:
;;;   size(8) flags(1) type(1=#\M) origin-id(16) op-id(16) lamport(8) op-class(1)
;;; ---------------------------------------------------------------------------

(alexandria:define-constant +peer-meta-type-code+ (char-code #\M))
(alexandria:define-constant +peer-meta-packet-size+ (+ 8 1 1 16 16 8 1)) ; 51
(alexandria:define-constant +peer-op-authored+ 0)      ; an authored user/automation op
(alexandria:define-constant +peer-op-state-create+ 1)  ; hub membership-create (WP-5)
(alexandria:define-constant +peer-op-purge+ 2)         ; hub scope-exit purge (WP-5)
(alexandria:define-constant +peer-null-origin+
    (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
  :test 'equalp)

(defun gen-op-id ()
  "A fresh 16-byte op-id (random v4 uuid) identifying an authored change event.
Stable across re-homing -- the hub never re-mints it (design §3 #2)."
  (gen-v4-uuid))

(defvar *peer-rehome-op* nil
  "Bound to (OP-ID ORIGIN LAMPORT) while a hub re-homes a device-pushed authored op
through a journaling transaction (peer-streaming REHOME-AUTHORED-OP, Branch B).  It
tells FINALIZE-TX-PERSISTENCE to preserve the ORIGINAL op identity on the
re-journaled feed entry (design §5) instead of minting a fresh one, and to set
the merge's per-field stamps, TX-STAMPS, in place of the whole diff's, which
would stamp a field the local copy won with the wrong lamport.  NIL in an
after-commit hook: what a hook commits is the hub's own (GH #562).
Bound too while a peer's recovery replays a .txn file, to the op in it.")

;;; Durable Lamport clock (PT-8).  The counter must be monotonic ACROSS restarts:
;;; if it reset to 0 after a crash, a replica's post-restart authored ops would get
;;; tiny stamps and silently lose every LWW race (safety data dropped).  So we
;;; persist it on every advance and reload it on open.  Wall-clock skew is
;;; irrelevant -- Lamport is logical -- a real win for GPS/EW-denied field devices.

(defgeneric lamport-counter-file (graph)
  (:method (graph)
    (make-pathname :name "lamport" :type "dat" :defaults (location graph))))

(defgeneric persist-lamport-counter (graph)
  (:method ((graph peer-graph))
    (when *tripwire-roots*
      (%tripwire-check (lamport-counter-file graph)))
    (let ((serialized (make-byte-vector 8)))
      (serialize-uint64 serialized (lamport-counter graph) 0)
      (with-open-file (stream (lamport-counter-file graph)
                              :direction :output :element-type '(unsigned-byte 8)
                              :if-does-not-exist :create :if-exists :overwrite)
        (write-sequence serialized stream))
      (lamport-counter graph)))
  (:method ((graph graph)) nil))

(defgeneric load-lamport-counter (graph)
  (:method (graph)
    (let ((file (lamport-counter-file graph))
          (serialized (make-byte-vector 8)))
      (if (probe-file file)
          (with-open-file (stream file :direction :input :element-type '(unsigned-byte 8))
            (if (= 8 (read-sequence serialized stream))
                (deserialize-uint64 serialized 0)
                0))
          0))))

;;; Device pull-cursor (Branch B).  Kept SEPARATE from HIGHEST-TRANSACTION-ID: the
;;; latter is the graph's OWN feed-seq (advanced + persisted on every local commit,
;;; APPLY-TRANSACTION), and a Branch B device authors locally, so overloading it as
;;; the pull-cursor would conflate the device's own feed-seq (device tx-id space)
;;; with the highest HUB feed-seq it has applied (hub tx-id space) -- corrupting both
;;; the pull position and the device's tx-id-counter restore on open.  A read-only
;;; Branch A device never writes, so the two coincided; once a device writes they do
;;; not.  So the pull-cursor gets its own durable scalar.
(defgeneric peer-pull-cursor-file (graph)
  (:method (graph)
    (make-pathname :name "pull-cursor" :type "dat" :defaults (location graph))))

(defgeneric persist-peer-pull-cursor (cursor graph)
  ;; No lock of its own: past the gate (store-gate.lisp, GH #10119).
  (:method :around (cursor (graph peer-graph))
    (declare (ignorable cursor))
    (with-store-gate (graph) (call-next-method)))
  (:method (cursor (graph peer-graph))
    (when *tripwire-roots*
      (%tripwire-check (peer-pull-cursor-file graph)))
    (let ((serialized (make-byte-vector 8)))
      (serialize-uint64 serialized cursor 0)
      (with-open-file (stream (peer-pull-cursor-file graph)
                              :direction :output :element-type '(unsigned-byte 8)
                              :if-does-not-exist :create :if-exists :overwrite)
        (write-sequence serialized stream))
      cursor))
  (:method (cursor (graph graph)) (declare (ignore cursor)) nil))

(defgeneric load-peer-pull-cursor (graph)
  (:method (graph)
    (let ((file (peer-pull-cursor-file graph))
          (serialized (make-byte-vector 8)))
      (if (probe-file file)
          (with-open-file (stream file :direction :input :element-type '(unsigned-byte 8))
            (if (= 8 (read-sequence serialized stream)) (deserialize-uint64 serialized 0) 0))
          0))))

;;; A pull under way (GH #573).  A device applies what it pulls in steps and
;;; journals none of it, while the cursor and the applied op-ids are written at
;;; once.  A kill between the steps leaves its views and indexes behind its heap
;;; on disk; in memory, everything pulled since the last checkpoint is gone.
;;; The marker goes down before a pulled write is applied, and comes up once
;;; that is safe: on disk at a clean close, which writes the sidecars too, in
;;; memory with the next checkpoint.  A pulled write that failed part way
;;; keeps it down for good.  An open that finds it repairs the device
;;; (REPAIR-CUT-PULL, peer-streaming.lisp).

(defun peer-pull-pending-file (graph)
  (make-pathname :name "pull-pending" :type "dat" :defaults (location graph)))

(defun peer-resync-needed-file (graph)
  "Present when a device lost what it had pulled, in memory by a kill,
in memory or on disk by a restore from a checkpoint: its next PEER-SYNC
is a full resync."
  (make-pathname :name "resync-needed" :type "dat" :defaults (location graph)))

(defun %touch-file (path)
  (with-open-file (stream path :direction :output :if-exists :supersede
                               :if-does-not-exist :create)
    (declare (ignore stream)))
  path)

(defun %mark-device-restored (location)
  "Put down the two marks of the device's store at LOCATION, which was
put back from a checkpoint, or whose replay met an op of its own on a
node that is not there, each flushed: what it pulled since is gone.
Its open builds its views and indexes again from the nodes
(REPAIR-CUT-PULL), and its next PEER-SYNC is a full resync.  Before
anything of the store is open (GH #10121)."
  (dolist (name '("pull-pending.dat" "resync-needed.dat"))
    (let ((path (%store-file location name)))
      (%touch-file path)
      (%flush-written path :new-p t))))

(defun note-peer-pull-pending (graph)
  "Put the pull-pending marker down for the device GRAPH, before a pulled write
is applied.  The caller holds the manager lock."
  (when (and (peer-graph-p graph)
             (eq (peer-role graph) :device)
             (not (pull-pending-p graph)))
    (%touch-file (peer-pull-pending-file graph))
    (setf (pull-pending-p graph) t)))

(defun clear-peer-pull-pending (graph)
  "Take the pull-pending marker up: what GRAPH pulled is safe.  Not while a
pulled write that failed part way has left GRAPH to repair."
  (when (and (peer-graph-p graph) (not (pull-damaged-p graph)))
    (let ((file (peer-pull-pending-file graph)))
      (when (probe-file file)
        (%delete-file file)))
    (setf (pull-pending-p graph) nil)))

;;; Device push-ack (Branch B): the highest of the device's OWN feed-seqs that the
;;; hub has confirmed it re-homed.  The push feed's lower bound -- the device streams
;;; its own authored ops with feed-seq > push-ack.  Its own durable scalar (device
;;; tx-id space), distinct from the pull-cursor (hub tx-id space) and the own feed-seq.
;;; The hub dedups every op by op-id, so a device that loses its
;;; push-ack merely re-streams already-applied ops (re-deduped), never
;;; double-applies.  It is also what the device's commit log may let go
;;; of (LOG-RETIRE-FLOOR, GH #10080): an op at or below it is the hub's
;;; to keep.
(defgeneric peer-push-ack-file (graph)
  (:method (graph)
    (make-pathname :name "push-ack" :type "dat" :defaults (location graph))))

(defgeneric persist-peer-push-ack (ack graph)
  ;; As the pull cursor: past the gate (GH #10119).
  (:method :around (ack (graph peer-graph))
    (declare (ignorable ack))
    (with-store-gate (graph) (call-next-method)))
  (:method (ack (graph peer-graph))
    (when *tripwire-roots*
      (%tripwire-check (peer-push-ack-file graph)))
    (let ((serialized (make-byte-vector 8)))
      (serialize-uint64 serialized ack 0)
      (with-open-file (stream (peer-push-ack-file graph)
                              :direction :output :element-type '(unsigned-byte 8)
                              :if-does-not-exist :create :if-exists :overwrite)
        (write-sequence serialized stream))
      ack))
  (:method (ack (graph graph)) (declare (ignore ack)) nil))

(defgeneric load-peer-push-ack (graph)
  (:method (graph)
    (let ((file (peer-push-ack-file graph))
          (serialized (make-byte-vector 8)))
      (if (probe-file file)
          (with-open-file (stream file :direction :input :element-type '(unsigned-byte 8))
            (if (= 8 (read-sequence serialized stream)) (deserialize-uint64 serialized 0) 0))
          0))))

(defun peer-next-lamport (graph)
  "Advance and return GRAPH's Lamport clock, persisting the new value (PT-8).
Called under the manager lock, before an authored op's .txn is renamed; the
lamport-lock (innermost) makes the read-modify-write atomic against a concurrent
PEER-OBSERVE-LAMPORT on another thread."
  (with-recursive-lock-held ((lamport-lock graph))
    (prog1 (incf (lamport-counter graph))
      (persist-lamport-counter graph))))

(defun peer-observe-lamport (graph received)
  "Advance GRAPH's Lamport clock to at least RECEIVED (a stamp carried by an
applied op), so the replica's next mint is causally after everything it has seen
(PT-8: on receipt, advance to MAX(local,received); the +1 happens at the next
mint).  Persists if it moved.  A NIL/zero RECEIVED is a no-op."
  (when (and received (> received 0) (typep graph 'peer-graph)
             ;; A look without the lock: one that moves nothing
             ;; writes nothing and enters no gate (GH #10119).
             (> received (lamport-counter graph)))
    (with-store-gate (graph)
      (with-recursive-lock-held ((lamport-lock graph))
        (when (> received (lamport-counter graph))
          (setf (lamport-counter graph) received)
          (persist-lamport-counter graph)))))
  graph)

(defun peer-observe-rejections (graph)
  "Raise GRAPH's Lamport counter to the highest stamp among the
rejections it keeps.  A hub raises its counter for an op it refuses,
which has no log record: a counter restored from a checkpoint is
raised by this at the open (GH #10120, decision 14)."
  (peer-observe-lamport
   graph (reduce #'max (peer-rejections graph)
                 :key (lambda (rejection)
                        (or (peer-rejection-lamport rejection) 0))
                 :initial-value 0))
  graph)

(defun peer-observe-epoch (graph epoch)
  "Advance GRAPH's epoch source so it STRICTLY EXCEEDS EPOCH -- the MVCC
commit epoch of an op this peer just APPLIED from a remote origin (a pulled
node carries the HUB's epoch).  A device seeds its counter from its OWN
feed-seq; without this the counter can sit at or below the epochs it
applied, so a subsequent LOCAL edit transaction starts at a START-TX-ID that
MVCC-hides the very node it means to edit (the node is invisible until the
counter passes its epoch).  With an image clock bound (GH #168), TX-ID-
COUNTER is dead -- TM-NEXT-EPOCH/TM-CURRENT-EPOCH/TM-PEEK-EPOCH all route
around it -- so the observation goes to CLOCK-OBSERVE-EPOCH instead,
taking only the clock's lock, not the tm lock.  That is safe only because
this function runs solely on the device's peer-writer thread -- WP-8 funnels
every local write through the same thread (see PEER-WRITER-LOOP and
PEER-ENQUEUE-WRITE, peer-streaming.lisp) -- so it can never interleave with
a local CREATE-TRANSACTION on this store.  Without a clock it falls back to
the manager's own counter under its lock.  Idempotent + monotonic; a
NIL/zero EPOCH is a no-op.  The durable side is the pull-cursor, which the
barrier advances to the pull frontier T (>= every applied epoch), and until
then the watermark of PERSIST-HIGHEST-TRANSACTION-ID, which each shipped node
moves (GH #564): TX-ID-COUNTER is re-seeded from both on open."
  (when (and epoch (> epoch 0) (typep graph 'peer-graph))
    (let* ((tm (transaction-manager graph))
           (clock (tm-clock tm)))
      (if clock
          (clock-observe-epoch clock epoch)
          (with-tried-lock ((lock tm))
            (when (>= epoch (tx-id-counter tm))
              (setf (tx-id-counter tm) (1+ epoch)))))))
  graph)

(defun serialize-peer-meta (origin-id op-id lamport op-class)
  "Build the 51-byte peer-meta packet (see layout above)."
  (let ((v (make-byte-vector +peer-meta-packet-size+)) (i 0))
    (serialize-uint64 v +peer-meta-packet-size+ i) (incf i 8)
    (setf (aref v i) 0) (incf i)                       ; flags (unused)
    (setf (aref v i) +peer-meta-type-code+) (incf i)   ; type
    (replace v origin-id :start1 i :end2 16) (incf i 16)
    (replace v op-id :start1 i :end2 16) (incf i 16)
    (serialize-uint64 v (or lamport 0) i) (incf i 8)
    (setf (aref v i) op-class)
    v))

(defun deserialize-peer-meta (vector &optional (offset 0))
  "Parse a peer-meta packet at OFFSET.  Returns (values origin-id op-id lamport
op-class).  Asserts the packet's type byte."
  (assert (= (aref vector (+ offset 9)) +peer-meta-type-code+))
  (let ((i (+ offset 10)))
    (values (subseq vector i (+ i 16))
            (subseq vector (+ i 16) (+ i 32))
            (deserialize-uint64 vector (+ i 32))
            (aref vector (+ i 40)))))

(defun join-octets (&rest vectors)
  (apply #'concatenate '(simple-array (unsigned-byte 8) (*)) vectors))

(defun mint-op-identity (graph)
  "The identity, (OP-ID ORIGIN LAMPORT), of an op authored on the peer
GRAPH, past every stamp GRAPH has made or seen."
  (list (gen-op-id)
        (or (origin-id graph) +peer-null-origin+)
        (peer-next-lamport graph)))

(defun commit-op-identity (graph)
  "The identity of the op the current commit puts in the peer GRAPH's
feed: the author's for one a hub re-homes (B2d-2, design §5), so that
device E pulls it as the author's op and the author dedups its own
bounce-back; a new one otherwise.  GRAPH's clock is past its stamp."
  (cond (*peer-rehome-op*
         (peer-observe-lamport graph (third *peer-rehome-op*))
         *peer-rehome-op*)
        (t (mint-op-identity graph))))

(defun op-identity-packet (op)
  "The peer-meta packet of the authored OP, (OP-ID ORIGIN LAMPORT)."
  (destructuring-bind (op-id origin lamport) op
    (serialize-peer-meta origin op-id lamport +peer-op-authored+)))

(defun read-op-identity (stream)
  "The identity at STREAM, after the writes of a .txn file, or NIL when
there is none, or a part: ADD-OP-IDENTITY was killed."
  (let ((packet (make-byte-vector +peer-meta-packet-size+)))
    (when (= (read-sequence packet stream) +peer-meta-packet-size+)
      (multiple-value-bind (origin op-id lamport)
          (deserialize-peer-meta packet)
        (list op-id origin lamport)))))

;;; A record: the length of a serialized list, and the list.  A .txn file
;;; ends in one, of its op's stamps; the logs beside field-stamps.dat and
;;; node-origins.dat (peer-merge.lisp) are made of them (GH #10041).

(defun peer-record (list)
  "The octets of the record of LIST."
  (let* ((octets (serialize list))
         (size (length octets))
         (record (make-byte-vector (+ 8 size))))
    (serialize-uint64 record size 0)
    (replace record octets :start1 8)))

(defun read-peer-record (stream)
  "The list of the record at STREAM; NIL when there is none, or a part.
The second value is true when there was a whole one."
  (let ((head (make-byte-vector 8)))
    (when (= 8 (read-sequence head stream))
      (let ((size (deserialize-uint64 head 0)))
        (when (<= size (- (file-length stream) (file-position stream)))
          (let ((octets (make-byte-vector size)))
            (read-sequence octets stream)
            (values (deserialize octets) t)))))))

(defun op-stamp-changes (transaction op)
  "What OP, TRANSACTION's, does to the field stamps, as APPLY-STAMP-CHANGES
takes it.  An op authored here stamps each field it changed with
(lamport . origin), the basis a later concurrent edit is compared with
(B2b); a re-homed one has the stamps of its merge."
  (if *peer-rehome-op*
      (stamp-changes (tx-stamps transaction))
      (destructuring-bind (op-id origin lamport) op
        (declare (ignore op-id))
        (loop for w in (writes transaction)
              for slots = (authored-changed-slots w)
              when slots
                collect (list* (id (node w)) lamport origin slots)))))

;; Tests swap it; ECL would compile a same-file call directly.
(declaim (notinline record-committed-op))
(defun record-committed-op (graph op changes record)
  "Put CHANGES, OP's, in the field stamps of the peer GRAPH, and note that
it has applied OP, so that a re-homed bounce-back is deduped (design §6).
RECORD is PEER-RECORD's of CHANGES."
  (apply-stamp-changes graph changes record)
  (record-applied-op graph (first op) (third op)))

;; Tests swap it with (SETF FDEFINITION).  Before its first caller: ECL
;; calls a function of the same file directly.
(declaim (notinline %flag-transaction-file))

(defvar *delete-committed-transaction-files* t
  "NIL keeps a commit's .txn file, under the type \"committed\".")

(defun withdraw-transaction-file (transaction fd)
  "Undo the rename that committed TRANSACTION, which could not be logged.
FD is its file's descriptor."
  (let ((file (transaction-pathname transaction)))
    (handler-case (%flag-transaction-file fd)
      (error (c)
        (log:error "Transaction ~D was refused, but ~A cannot be marked ~
(~A): if it cannot be deleted either, the next open will apply it"
                   (transaction-id transaction) file c)
        (note-unmarked-file file (transaction-manager transaction))))
    ;; Never kept as "committed".
    (let ((*delete-committed-transaction-files* t))
      (discard-transaction-file file (transaction-manager transaction)))))

(defun prepare-tx-persistence (transaction)
  "Serialize TRANSACTION into its BYTES slot and write them to a temp file.
Runs BEFORE the transaction-manager lock, so the bulk serialization + disk
write are off the serialized commit path.  The header id is written as 0: it
is not assigned yet.  FINALIZE-TX-PERSISTENCE writes it into the header and
then renames the file to its id (#422, #537).  Returns the temp pathname and
the file's open descriptor, which the caller closes; on a failure here the
descriptor is closed and the temp file removed.

WAL-suppressed (GH #170 Task 4): when (GRAPH TRANSACTION)'s WAL-SUPPRESSED-P
is set, no temp file is written and BYTES is left unpopulated -- FINALIZE-TX-
PERSISTENCE checks the same slot and skips both the rename and the
replication-log write, so nothing here would ever be read.  Each written
node's BYTES re-derive themselves from a mutated DATA on read (GH #136), so
nothing is refreshed by hand before ASSEMBLE-TX-BYTES freezes them into
the wire vector."
  (let ((tmp (transaction-prepare-pathname transaction))
        (fd nil))
    (unless (wal-suppressed-p (graph transaction))
      (assemble-tx-bytes transaction)
      ;; Descriptor calls, no stream: one write, and the descriptor is
      ;; kept for the id (GH #537).
      (setf fd (%posix-open tmp (logior +o-creat+ +o-wronly+ +o-trunc+)))
      (let ((written nil))
        (unwind-protect
             (progn (%posix-write-octets fd (bytes transaction))
                    (setf written t))
          (unless written
            (%posix-close fd)
            (ignore-errors (%delete-file tmp))))))
    (values tmp fd)))

;;; The .txn header id is written under the manager lock, before the
;;; rename that commits, and cross-checked by recovery against the
;;; filename (#422; #537, docs/superpowers/specs/
;;; 2026-12-04-txn-id-at-commit-design.md).
(defun finalize-tx-persistence (transaction tmp fd)
  "Under the transaction-manager lock, once TRANSACTION-ID is assigned: make the
durable, recovery-visible record by writing the id into the prepared temp
file's header through FD and renaming the file to its final id-keyed name.
For a non-replicated graph that is one 8-byte pwrite and one rename — the only
file I/O left in the commit critical section (the bulk write happened in
PREPARE-TX-PERSISTENCE before the lock).  The filename is recovery's replay
key and the header says the same from the moment the name exists: a file a
killed process leaves carries its id (#422, #537).  A failed write of the id
signals before the rename, so the transaction is not committed.  Master graphs
additionally patch the real id into the in-memory bytes and append them to the
replication log in commit order for downstream slaves.  The file and the log
entry hold the same octets: see LOG-RECOVERED-TRANSACTIONS (GH #551).  A peer's
entry starts with the op's identity, which its file has after the writes, from
before the rename (GH #555); the op's field stamps come next in the file, and
nowhere in the entry (GH #10041).  The conflicts of a re-homed op are on disk
before the rename: once it is committed, its merge does not run again (GH
#558).  When the append fails, or is left, the rename is undone: the
transaction is not committed (GH #556).

WAL-suppressed (GH #170 Task 4): when (GRAPH TRANSACTION)'s WAL-SUPPRESSED-P
is set, this whole body is skipped -- no rename (PREPARE-TX-PERSISTENCE wrote
no TMP file to rename), no replication-log entry.  Checked on the transaction's
own GRAPH, a per-graph slot, never a dynamic variable -- a special would leak
suppression onto any OTHER graph committing on the same thread."
  (unless (wal-suppressed-p (graph transaction))
    (let* ((tm (transaction-manager transaction))
           (gr (graph tm))
           (op (when (peer-graph-p gr) (commit-op-identity gr)))
           (packet (when op (op-identity-packet op)))
           (changes (when op (op-stamp-changes transaction op)))
           (record (when op (peer-record changes)))
           (id-bytes (make-byte-vector 8)))
      (serialize-uint64 id-bytes (transaction-id transaction) 0)
      (%posix-pwrite-octets fd id-bytes +tx-header-id-offset+)
      (when op
        (%posix-pwrite-octets fd (join-octets packet record)
                              (length (bytes transaction)))
        (record-peer-conflicts gr (tx-conflicts transaction)))
      ;; Use POSIX rename(2) (atomic; replaces an existing target) rather
      ;; than cl:rename-file: CCL's signals "File exists" on an existing
      ;; target (intermittently crashed concurrent-stress), and ECL 26.5.5
      ;; does too (GH #313 — an earlier version of this comment claimed
      ;; ECL overwrites; it does not).
      (%rename-file tmp (transaction-pathname transaction))
      ;; peer-replication WP-2: generalized from MASTER-GRAPH-P so a
      ;; peer-graph also journals its own committed writes (a device's
      ;; push feed / a hub's pull feed).  The patched-in transaction-id
      ;; is the per-origin feed sequence (design §3 #3).
      (when (journals-own-feed-p gr)
        (serialize-uint64 (bytes transaction)
                          (transaction-id transaction)
                          +tx-header-id-offset+)
        (log-transaction transaction
                         (if op
                             (join-octets packet (bytes transaction))
                             (bytes transaction))
                         fd)
        (when op
          (record-committed-op gr op changes record))))))

(defmacro ensure-transaction ((transaction-manager) &body body)
  `(if *transaction*
       (call-next-method)
       (with-transaction (,transaction-manager) ,@body )))

(defgeneric %create-node (node graph transaction)
  (:method (node graph transaction)
    (let ((write (make-instance 'tx-create :node node)))
      (add-to-object-set write (create-set *transaction*))
      (when (typep transaction 'tx)
        (%note-own-write write transaction)))
    node))

(defun %check-not-committing (operation node &optional slot)
  "Signal when *TRANSACTION* is being committed: its log file is written,
and what a function that the commit calls writes is not in it (GH #10053)."
  (when (and (typep *transaction* 'tx)
             (eql (state *transaction*) :committing))
    (error 'write-during-commit-error
           :operation operation :node node :slot slot)))

(defun %check-node-not-committing (node slot)
  "Signal when *TRANSACTION* is being committed and NODE is one it writes.
A copy that was not saved is the function's own."
  (when (typep *transaction* 'tx)
    (let ((write (gethash (id node) (table (write-set *transaction*)))))
      (when (or (and write (eq node (node write)))
                (node-created-in-transaction-p node *transaction*))
        (%check-not-committing :set node slot)))))

(defgeneric create-node (node graph)
  (:method (node graph)
    ;; A read-write transaction is single-graph (GH #53).  ENSURE-TRANSACTION
    ;; reuses the ambient *TRANSACTION* rather than one scoped to GRAPH, so
    ;; without this check a node stamped :GRAPH GA inside a transaction on GB
    ;; is created and silently written into GB (GH #96).  The :AROUND
    ;; guarantees *TRANSACTION* is bound here, so no guard on it.
    ;;
    ;; Only a user-level TX carries a graph.  RECOVERY-TRANSACTION does not
    ;; (only its REPLICATED-TRANSACTION subclass does), and logical-snapshot
    ;; replay re-creates nodes through this same public constructor path under
    ;; a RESTORE-TRANSACTION -- so the test is load-bearing, not defensive:
    ;; reading GRAPH unconditionally is a NO-APPLICABLE-METHOD on every replay.
    ;; Replay targets GRAPH by construction and has no second graph to disagree
    ;; with.  Tested positively on TX because RECOVERY-TRANSACTION is defined
    ;; further down this file.
    (when (typep *transaction* 'tx)
      (let ((txn-graph (graph *transaction*)))
        (unless (eq graph txn-graph)
          (error 'cross-graph-transaction-error
                 :node node :transaction-graph txn-graph :node-graph graph))))
    (%check-not-committing :make node)
    (%create-node node graph *transaction*)))

(defmethod create-node :around (node graph)
  (ensure-transaction ((transaction-manager graph))
    (call-next-method)))

(defun %committed-pre-image (node tx)
  "NODE's committed version: the OLD-NODE of TX's update of it when NODE
is (by EQ) that update's own copy -- what a read inside TX now returns
(GH #408 layer 1) -- else NODE itself.  A copy or a delete chains to
this, never to an uncommitted head (spec §4.4; the #135 fault class)."
  (let ((w (and (typep tx 'tx)
                (gethash (id node) (table (write-set tx))))))
    (if (and w (typep w 'tx-update) (eq (node w) node))
        (old-node w)
        node)))

(defun %transaction-pre-image (node tx)
  "The base a write of NODE chains to under TX: the version TX sees for
NODE's id -- a lookup inside the transaction, then %COMMITTED-PRE-IMAGE
of it -- not the object the caller handed in.  That object may be an
as-of result, a history entry or a head read before TX began
\(MARK-DELETED's own idiom); basing the write on it archived it over the
live head and cut the chain (GH #355).  Based on the visible version,
the save is a proper new revision and a concurrent commit is an OCC
retry.  NODE itself when TX is not a TX, or when its id resolves to
nothing in TX's graph (a foreign node, refused later)."
  (if (typep tx 'tx)
      (let* ((graph (graph tx))
             ;; Not a read for OCC: the write set already covers the id,
             ;; and reading an own write must add nothing (GH #408).
             (seen (let ((*record-reads* nil))
                     (lookup-object (id node) (tx-write-table node graph)
                                    tx graph))))
        (%committed-pre-image (or seen node) tx))
      node))

(defgeneric copy-node (node)
  (:method ((node node))
    (maybe-init-node-data node)
    (let ((new-node
           ;; Internal construction of a node not yet registered with this
           ;; transaction: any :INITFORM MAKE-INSTANCE applies here must not
           ;; fire through the guarded funnel.  DATA is set below, not as an
           ;; initarg here -- NODE's own alist may be short an entry
           ;; (SLOT-MAKUNBOUND; GH #128 schema evolution on a memory graph),
           ;; and today's behavior for that gap must not change: it stays a
           ;; gap on the copy, not backfilled from the class default (GH #135).
           (let ((*initializing-node* t))
             (make-instance (type-of node)
                            :id (slot-value node 'id)
                            :type-id (slot-value node 'type-id)
                            :revision (slot-value node 'revision)
                            :deleted-p (slot-value node 'deleted-p)
                            :written-p (slot-value node 'written-p)
                            :data-pointer (slot-value node 'data-pointer)))))
      (setf (node-graph new-node) (node-graph node))
      (setf (data new-node) (copy-tree (slot-value node 'data)))
      ;; Copy bytes so maybe-init-node-data on the copy does not try to
      ;; re-read from data-pointer (which may be freed by a concurrent commit).
      (setf (bytes new-node) (bytes node))
      (if *transaction*
          (setf (gethash new-node (copies *transaction*))
                (%transaction-pre-image node *transaction*))
          (warn 'no-transaction-in-progress-warning))
      new-node)))

(defgeneric %copy (node)
  (:documentation
   "Dispatch NODE to COPY-VERTEX or COPY-EDGE with no create-set guard --
the same dispatch the public COPY (interface.lisp) uses, minus the guard.
COPY-EDGE additionally copies FROM/TO/WEIGHT, which COPY-NODE does not; a
delete's new node (the one persisted as the live head) must carry those or
COMPACT-EDGES and the peer purge path unindex nothing and orphan the
ve/vev entries (GH #135).  DELETE-NODE calls this directly, bypassing the
guard: a node created and then MARK-DELETED in one transaction has no
committed version either, but must keep working.")
  (:method ((vertex vertex))
    (copy-vertex vertex))
  (:method ((edge edge))
    (copy-edge edge)))

(defgeneric update-node (new-node graph)
  (:documentation
   "Persist NEW-NODE -- which must be a COPY (made with COPY inside the current
transaction) of an existing node -- recording the change in the transaction's
write set.  Prefer the SAVE method, which calls this.  Signals
NO-TRANSACTION-IN-PROGRESS outside a transaction, or MODIFYING-NON-COPY if
NEW-NODE was not produced by COPY.")
  (:method (new-node graph)
    ;; This does not automatically ensure a transaction, because you
    ;; have to COPY any node you want to modify within a transaction
    ;; anyway. That compound action inhibits auto-wrapping.
    (unless *transaction*
      (error 'no-transaction-in-progress))
    (%check-not-committing :save new-node)
    (let ((old-node (gethash new-node (copies *transaction*))))
      (unless old-node
        (error 'modifying-non-copy
               :node new-node))
      ;; A read-write transaction is single-graph (GH #53).  A NIL home is
      ;; unknown, not foreign.
      (let ((home (node-home-graph new-node nil))
            (txn-graph (graph *transaction*)))
        (when (and home (not (eq home txn-graph)))
          (error 'cross-graph-transaction-error
                 :node new-node :transaction-graph txn-graph :node-graph home)))
      ;; NEW-NODE is a COPY whose slot writes marked its BYTES stale; the
      ;; .txn log and replication stream read them re-derived (GH #136).
      (let ((write (make-instance 'tx-update :node new-node
                                             :old-node old-node)))
        (add-to-object-set write (write-set *transaction*))
        (when (typep *transaction* 'tx)
          (%note-own-write write *transaction*)))
      new-node)))

(defgeneric delete-node (node graph)
  (:documentation
   "Soft-delete NODE from GRAPH within a transaction (auto-wrapping one if
needed): records a deletion of a copy with its deleted flag set, so the node
stops appearing in queries.  MARK-DELETED is the usual entry point.")
  (:method (node graph)
    ;; A read-write transaction is single-graph (GH #53).  A NIL home is
    ;; unknown, not foreign.  DELETE-NODE bypasses UPDATE-NODE, so it needs its
    ;; own check.  The :AROUND guarantees *TRANSACTION* is bound here, so no
    ;; guard on it -- a foreign delete must error, never pass silently.
    (let ((home (node-home-graph node nil))
          (txn-graph (graph *transaction*)))
      (when (and home (not (eq home txn-graph)))
        (error 'cross-graph-transaction-error
               :node node :transaction-graph txn-graph :node-graph home)))
    (%check-not-committing :delete node)
    (let ((old-node (%transaction-pre-image node *transaction*))
          ;; %COPY, not the public COPY: same dispatch (so an edge's
          ;; FROM/TO/WEIGHT survive), minus the create-set guard -- a node
          ;; created and then MARK-DELETED in this same transaction must
          ;; keep working (GH #135).
          (new-node (%copy node)))
      ;; The tombstone carries NODE's bytes, as before the pre-image rule.
      (setf (bytes new-node) (bytes node))
      (setf (deleted-p new-node) t)
      (let ((write (make-instance 'tx-delete :old-node old-node
                                             :node new-node)))
        (add-to-object-set write (write-set *transaction*))
        (when (typep *transaction* 'tx)
          (%note-own-write write *transaction*))
        new-node))))

(defmethod delete-node :around (node graph)
  (ensure-transaction ((transaction-manager graph))
    (call-next-method)))


(defclass transaction-manager ()
  ((sequence-number
    :initarg :sequence-number
    :accessor sequence-number
    :initform 0)
   (tx-id-counter
    :initarg :tx-id-counter
    :accessor tx-id-counter
    :initform 0)
   (transactions
    :initarg :transactions
    :reader transactions
    ;; Synchronized AND every accessor takes the manager lock (GH #318):
    ;; CLEANUP-TRANSACTION's remhash ran outside the lock and raced the
    ;; commit path's locked traversals.
    :initform #+sbcl (make-hash-table :synchronized t)
              #+ccl (make-hash-table :shared t)
              #+lispworks (make-hash-table :single-thread nil)
              #+ecl (make-hash-table #+graph-db-ecl-sync-hash :synchronized
                                     #+graph-db-ecl-sync-hash t))
   (lock
    :initarg :lock
    :reader lock
    ;; Tried before a sleep: tried-lock.lisp, GH #10056.
    :initform (make-tried-lock "transaction manager lock"))
   (replication-log-file
    :initarg :replication-log-file
    :accessor replication-log-file
    :initform nil)
   (replication-log
    :initarg :replication-log
    :accessor replication-log
    :documentation "The descriptor of the open replication log, or NIL."
    :initform nil)
   (replication-log-size
    :accessor replication-log-size
    :documentation "Where the log's last whole transaction ends, and the
    next one goes."
    :initform 0)
   (replication-log-torn-p
    :accessor replication-log-torn-p
    :documentation "True while part of a transaction may follow that."
    :initform nil)
   (replication-log-lock
    :initarg :replication-log-lock
    :reader replication-log-lock
    :initform (make-recursive-lock "replication log lock"))
   (graph
    :initarg :graph
    :reader graph
    :initform *graph*)
   ;; MVCC read-epoch pins: TOKEN -> epoch for each in-flight non-transactional
   ;; read.  REAP-SAFE-FLOOR folds in the minimum so the reaper never frees a
   ;; version a pinned reader could still dereference (the basis for dropping the
   ;; read-after-free finalizer).  Transactional reads need no pin -- their
   ;; start-tx-id already lower-bounds the floor.
   (read-pins
    :reader read-pins
    :initform (make-hash-table :test 'eql))
   (read-pins-lock
    :reader read-pins-lock
    :initform (make-recursive-lock "read-pins lock"))
   (read-pin-counter
    :accessor read-pin-counter
    :initform 0)
   (storing-epoch
    :accessor storing-epoch
    :documentation "An id no later than that of the commit that is being
    stored, or NIL.  Set under READ-PINS-LOCK."
    :initform nil)
   ;; Detach quiescence (GH #170).  T = accepting everything.  :READ-ONLY =
   ;; pins/reads yes, new transactions no (Task 2's shadow window).
   ;; :OPENING = same admit-pins/refuse-transactions shape as :READ-ONLY,
   ;; but for OPEN-GRAPH's own mid-open window (review round 3): every
   ;; construction site starts here, before the graph is published to
   ;; *GRAPHS* -- a name-lookup writer racing the open now gets a loud
   ;; STORE-NOT-ACCEPTING-ERROR reason :OPENING instead of colliding with
   ;; a still-running rebuild/recovery.  :DETACHING / :SWAPPING = nothing
   ;; new -- a full drain is in progress.  :INITARG so OPEN-GRAPH can set
   ;; this at construction (GH #170, I4/round 3).
   (accepting-p
    :accessor accepting-p
    :initarg :accepting-p
    :initform t)
   (left-files
    :accessor left-files
    :documentation "The .txn files, the oldest first, that are done with
    and could not be deleted: another program holds them (GH #10008).
    Read and set under the manager lock."
    :initform nil)
   (unmarked-files
    :accessor unmarked-files
    :documentation "The .txn files whose transaction is applied, or was
    refused, and that do not say so: the mark failed (GH #10029).  Read
    and set under the manager lock."
    :initform nil)))

(defmethod print-object ((transaction-manager transaction-manager) stream)
  (print-unreadable-object (transaction-manager stream :type t)
    (format stream "~D transaction~:P, sequence number ~D"
            (hash-table-count (transactions transaction-manager))
            (sequence-number transaction-manager))))

(defun replication-log-pathname (graph start-id)
  "GRAPH's replication log whose first transaction is START-ID or later."
  (make-pathname :name (format nil "replication-~16,'0X" start-id)
                 :type "log"
                 :defaults (persistent-transaction-directory graph)))

(defun first-tx-id (graph)
  "The first id for a transaction of GRAPH, just opened: above every one
applied, and every one that still has a file.  A refused one may (GH
#10027), and its id must not get a second."
  ;; A peer device applies pulled nodes at the HUB's epoch, so its counter
  ;; must dominate the pull-cursor (the pull frontier T >= every applied
  ;; epoch) as well as its own feed-seq -- else a local edit transaction
  ;; opens below a pulled node's epoch and MVCC-hides it (peer-observe-epoch).
  (1+ (max (load-highest-transaction-id graph)
           (if (peer-graph-p graph)
               (load-peer-pull-cursor graph)
               0)
           (reduce #'max (transaction-files graph)
                   :key #'transaction-file-id :initial-value 0))))

(defmethod initialize-instance :after ((instance transaction-manager)
                                       &key &allow-other-keys)
  (let* ((graph (graph instance))
         (tx-id-counter (first-tx-id graph)))
    (setf (left-files instance)
          (remove-if-not #'transaction-file-flagged-p
                         (transaction-files graph)))
    (setf (tx-id-counter instance) tx-id-counter)
    (setf (replication-log-file instance)
          (replication-log-pathname graph tx-id-counter))))

(defmethod replication-log-file ((graph graph))
  (replication-log-file (transaction-manager graph)))

(defgeneric init-replication-log (graph)
  (:method (graph)
    ;; A store with a commit log feeds from that, and makes no file
    ;; here (GH #10078).
    (unless (uses-commit-log-p graph)
      (let* ((tm (transaction-manager graph))
             (file (replication-log-file tm)))
        (setf (replication-log tm)
              (%posix-open file (logior +o-creat+ +o-wronly+)))
        ;; An open finds a log of this name only when nothing was
        ;; committed since one started it.  Part of a transaction in it
        ;; was refused, and could not be removed then (GH #556).
        (with-open-file (stream file :element-type '(unsigned-byte 8))
          (let ((size (replication-log-end stream)))
            (setf (replication-log-size tm) size)
            (when (< size (file-length stream))
              (mend-replication-log tm))))))))

(defun mend-replication-log (tm)
  "Cut the part of a transaction off the end of TM's replication log."
  (%posix-ftruncate (replication-log tm) (replication-log-size tm))
  (setf (replication-log-torn-p tm) nil))

(defun log-transaction (transaction octets fd)
  "Append OCTETS, the log entry of TRANSACTION, whose .txn file, open as FD,
has its name, to the replication log.  When that fails, or is left, undo both:
the log is cut back, then the file is removed.  The manager lock is held
and nothing is applied, so TRANSACTION is not committed (GH #556).  A log
that cannot be cut back takes no entry until it can."
  (let ((tm (transaction-manager transaction)))
    (with-recursive-lock-held ((replication-log-lock tm))
      (let ((size (replication-log-size tm))
            (logged-p nil))
        (unwind-protect
             (progn
               (when (replication-log-torn-p tm)
                 (mend-replication-log tm))
               (setf (replication-log-torn-p tm) t)
               (%posix-pwrite-octets (replication-log tm) octets size)
               (setf (replication-log-size tm) (+ size (length octets))
                     (replication-log-torn-p tm) nil
                     logged-p t))
          (unless logged-p
            (setf (replication-log-size tm) size
                  (replication-log-torn-p tm) t)
            (handler-case (mend-replication-log tm)
              (error (c)
                (log:error "~A has part of a transaction at its end: ~A"
                           (replication-log-file tm) c)))
            (withdraw-transaction-file transaction fd)))))))

(defgeneric close-replication-log (graph)
  (:method (graph)
    (let ((tm (transaction-manager graph)))
      (when (replication-log tm)
        (when (replication-log-torn-p tm)
          (ignore-errors (mend-replication-log tm)))
        (%posix-close (replication-log tm))
        (setf (replication-log tm) nil)))))

(defgeneric call-with-transaction-manager-lock (fun transaction-manager)
  (:method (fun transaction-manager)
    (call-with-tried-lock (lock transaction-manager) fun)))

(defmacro with-transaction-manager-lock ((transaction-manager) &body body)
  `(call-with-transaction-manager-lock (lambda () ,@body)
                                       ,transaction-manager))

(defun %call-with-gate-and-manager-lock (function graph)
  "Call FUNCTION, which writes GRAPH's files, past its gate and then
under its manager's lock: the order every writer takes them in
(store-gate.lisp, GH #10119)."
  (call-with-store-gate
   (lambda ()
     (call-with-transaction-manager-lock function
                                         (transaction-manager graph)))
   graph))

(defmacro %with-gate-and-manager-lock ((graph) &body body)
  "BODY under %CALL-WITH-GATE-AND-MANAGER-LOCK."
  `(%call-with-gate-and-manager-lock (lambda () ,@body) ,graph))

(defun %log-skipped-hooks (tx)
  "Log that TX has taken effect and its thread leaves before the hooks."
  (when (and *after-commit-hooks* (transaction-committed-p tx))
    (log:error "Transaction ~D is committed, but its thread leaves before ~
the after-commit hooks, told to or because its record is not known to be on ~
the disk: none of them is called for it"
               (transaction-id tx))))

(defmethod call-with-transaction (fun transaction-manager)
  (let* ((committed-tx nil)
         (last-tx nil)
         (hooks-due-p t)
         (attempt-count 0)
         ;; This transaction's alone: not its body's, nor its hooks'.
         (level *durability*)
         (*durability* nil))
    (flet ((call-transaction-fun ()
             (let ((*transaction* (setf last-tx
                                        (create-transaction
                                         transaction-manager
                                         :initargs
                                         (list :durability level))))
                   ;; This attempt's: one before it may have ended (GH #563).
                   (completed nil))
               (unwind-protect
                    (prog1
                        (funcall fun)
                      (setf completed t))
                 ;; The commit runs INSIDE this cleanup, and it signals --
                 ;; VALIDATION-CONFLICT on every retry, and each
                 ;; pre-durability refusal (unique, value, cardinality,
                 ;; domain/range).  A signal in a cleanup form abandons the
                 ;; forms after it, so CLEANUP-TRANSACTION must be its own
                 ;; protected step or the transaction stays in the manager
                 ;; table as :COMMITTING and pins the prune floor for the
                 ;; life of the image (GH #150).
                 (unwind-protect
                      (when completed
                        (funcall *end-of-transaction-action* *transaction*)
                        ;; It is active yet if a commit's function only
                        ;; read in it.
                        (unless (eql (state *transaction*) :active)
                          (setf committed-tx *transaction*)))
                   ;; Whole, whatever the caller's limit: a file or an
                   ;; entry left here stays for the image's life.
                   (holding-off-interrupts
                     (cleanup-transaction *transaction*)))))))
      (unwind-protect
           (multiple-value-prog1
               (loop
                 (when (<= *maximum-transaction-attempts* attempt-count)
                   ;; The gate first: its commit is under the lock.
                   (with-store-gate ((graph transaction-manager))
                     (with-transaction-manager-lock (transaction-manager)
                       (return (call-transaction-fun)))))
                 (handler-case
                     (return (call-transaction-fun))
                   (validation-conflict ()
                     (incf attempt-count))))
             ;; Step 10, after every lock: the record is on the disk
             ;; before the commit returns.  COMMIT-NOT-DURABLE leaves
             ;; from here, before the hooks (GH #10077).
             (when committed-tx
               (await-durable committed-tx))
             ;; *AFTER-COMMIT-HOOKS*: here, after the loop, so the
             ;; retry-exhausted path's manager lock is released too.
             (setf hooks-due-p nil)
             (when committed-tx
               ;; A hook's commits are not the re-homed op (GH #562).
               (let ((*peer-rehome-op* nil))
                 (dolist (hook *after-commit-hooks*)
                   (funcall hook committed-tx)))
               ;; Last: a caller's handler may leave from here (GH #10029).
               (mapc #'warn (kept-warnings committed-tx))))
        ;; A late limit leaves from the commit itself (GH #10029).
        (when (and hooks-due-p last-tx)
          (flush-left-commit last-tx)
          (%log-skipped-hooks last-tx))))))

(defgeneric add-transaction (transaction transaction-manager)
  (:method (transaction transaction-manager)
    ;; The manager lock is recursive, so taking it here is safe under
    ;; CREATE-TRANSACTION's hold and mandatory everywhere else (GH #318).
    (with-transaction-manager-lock (transaction-manager)
      (setf (gethash (sequence-number transaction)
                     (transactions transaction-manager))
            transaction))))

(defgeneric call-for-transactions (fun transaction-manager)
  (:method (fun (transaction-manager transaction-manager))
    ;; Locked traversal: an unlocked REMHASH concurrent with this MAPHASH
    ;; is how a committer's validation missed entries (GH #318).
    (with-transaction-manager-lock (transaction-manager)
      (maphash (lambda (sequence-number tx)
                 (declare (ignore sequence-number))
                 (funcall fun tx))
               (transactions transaction-manager)))))

(defmacro do-transactions ((transaction transaction-manager) &body body)
  `(call-for-transactions (lambda (,transaction) ,@body)
                          ,transaction-manager))

(defmacro do-committed-transactions ((transaction transaction-manager)
                                     &body body)
  `(call-for-transactions (lambda (,transaction)
                            (when (transaction-id ,transaction)
                              ,@body))
                          ,transaction-manager))

(defmacro do-active-transactions ((transaction transaction-manager)
                                  &body body)
  `(call-for-transactions (lambda (,transaction)
                            (when (eql (state ,transaction) :active)
                              ,@body))
                          ,transaction-manager))

(defmethod overlapping-transactions (transaction transaction-manager)
  (let ((start (start-tx-id transaction))
        (finish (finish-tx-id transaction))
        (result '()))
    (do-committed-transactions (tx transaction-manager)
      (when (<= start (transaction-id tx) finish)
        (push tx result)))
    result))

(defun minimum-start-transaction-id (transaction-manager)
  ;; Include :committing transactions, not just :active ones.  A :committing
  ;; transaction is blocked waiting for the TM lock but will validate against
  ;; committed transactions with tx-id >= its start-tx-id once it acquires the
  ;; lock.  If we used only :active starts, a newer :active transaction could
  ;; push the minimum high enough that prune-committed-transactions removes a
  ;; record the :committing thread needs, causing a silent lost update.
  (let (min)
    (do-transactions (tx transaction-manager)
      (when (or (eql (state tx) :active)
                (eql (state tx) :committing))
        (let ((start (start-tx-id tx)))
          (if min
              (setf min (min start min))
              (setf min start)))))
    min))

(defun prune-committed-transactions (transaction-manager)
  ;; Only prune when active transactions exist.  When every in-flight thread is
  ;; in :committing state, min-id is nil here; pruning everything then would
  ;; delete committed entries that the waiting committers still need for
  ;; validation (causing lost updates).
  (let ((min-id (minimum-start-transaction-id transaction-manager)))
    (when min-id
      (do-committed-transactions (tx transaction-manager)
        (when (< (transaction-id tx) min-id)
          (remove-transaction tx transaction-manager))))))

(defun tm-clock (transaction-manager)
  "TRANSACTION-MANAGER's image clock, or NIL for its own counter (GH #168).
A transaction-manager always has a graph -- INITIALIZE-INSTANCE :AFTER
dereferences it immediately, so a NIL graph dies there first."
  (graph-system-clock (graph transaction-manager)))

(defun tm-lease (transaction-manager)
  "TRANSACTION-MANAGER's leased epoch range, or NIL -- shadow stores
only (GH #170).  Checked BEFORE both the clock and the per-store
counter in TM-NEXT-EPOCH/TM-CURRENT-EPOCH/TM-PEEK-EPOCH: a shadow's
transaction ids must come from its lease, never from either."
  (graph-epoch-lease (graph transaction-manager)))

(defun tm-next-epoch (transaction-manager)
  "Allocate a fresh epoch: from the lease when TRANSACTION-MANAGER's
graph has one (shadow stores, GH #170), else from the image clock when
the graph has one, otherwise from this manager's own counter (pre-#168
behaviour)."
  (let ((lease (tm-lease transaction-manager)))
    (if lease
        (let ((next (epoch-lease-next lease)))
          (when (>= next (epoch-lease-end lease))
            (error 'epoch-lease-exhausted
                   :name (graph-name (graph transaction-manager))
                   :end (epoch-lease-end lease)))
          (setf (epoch-lease-next lease) (1+ next))
          next)
        (let ((clock (tm-clock transaction-manager)))
          (if clock
              (clock-next-epoch clock)
              (prog1 (tx-id-counter transaction-manager)
                (incf (tx-id-counter transaction-manager))))))))

(defun tm-current-epoch (transaction-manager)
  "The next epoch TM-NEXT-EPOCH would return."
  (let ((lease (tm-lease transaction-manager)))
    (if lease
        (epoch-lease-next lease)
        (let ((clock (tm-clock transaction-manager)))
          (if clock
              (clock-current-epoch clock)
              (tx-id-counter transaction-manager))))))

(defun tm-peek-epoch (transaction-manager)
  "Like TM-CURRENT-EPOCH but lock-free under a clock -- see
CLOCK-PEEK-EPOCH.  For PIN-READ-EPOCH, where a racy read is fine."
  (let ((lease (tm-lease transaction-manager)))
    (if lease
        (epoch-lease-next lease)
        (let ((clock (tm-clock transaction-manager)))
          (if clock
              (clock-peek-epoch clock)
              (tx-id-counter transaction-manager))))))

(defun attach-to-system-clock (graph clock)
  "Raise CLOCK above GRAPH's persisted history and record the attach --
the spec §6 watermark, applied per store at attach rather than as a
separate migration pass.  Mirrors TRANSACTION-MANAGER's own counter-
seeding rule: a peer-graph's pull cursor is a distinct number space from
its local highest id (see PEER-OBSERVE-EPOCH's docstring), so both are
watermarked, not just the local one.  Refuses -- signals
ATTACH-WITH-ACTIVE-TRANSACTIONS -- while GRAPH has any in-flight
transaction; see that condition for why.

The :ATTACH record also carries :LOCATION (a namestring): a swap-in-
shadow crash between its two renames leaves no :SWAP record at all, so
:ATTACH is the only surviving trace REPAIR-INTERRUPTED-SWAP's pre-check
can use to find the store's live directory once the graph itself is no
longer open (GH #171, spec R6)."
  (let ((tm (transaction-manager graph)))
    (with-transaction-manager-lock (tm)
      (when (minimum-start-transaction-id tm)
        (error 'attach-with-active-transactions :graph graph))
      (let ((watermark (max (load-highest-transaction-id graph)
                            (if (peer-graph-p graph)
                                (load-peer-pull-cursor graph)
                                0))))
        ;; One clock-lock hold over raise+record, so no allocator slots
        ;; between them.  Lock ordering invariant: manager -> clock,
        ;; never the reverse -- every site that holds both takes the TM
        ;; lock first (GH #184).
        (with-recursive-lock-held ((system-clock-lock clock))
          (clock-observe-epoch clock watermark)
          (journal-append clock :attach :store (graph-name graph)
                          :location (namestring (location graph)))
          (setf (%graph-system-clock graph) clock)))))
  graph)

(defgeneric remove-transaction (transaction transaction-manager)
  (:method (transaction transaction-manager)
    ;; CLEANUP-TRANSACTION and the read-snapshot teardown call this with
    ;; no lock held; the recursive lock closes the race (GH #318).
    (with-transaction-manager-lock (transaction-manager)
      (remhash (sequence-number transaction)
               (transactions transaction-manager)))))

(defgeneric next-sequence-number (transaction-manager)
  (:method (transaction-manager)
    (incf (sequence-number transaction-manager))))

(defmethod create-transaction (transaction-manager
                               &key allow-read-only start-epoch (class 'tx)
                               initargs)
  ;; ALLOW-READ-ONLY is CALL-WITH-READ-SNAPSHOT's escape hatch: its
  ;; bookkeeping TX is never committed, so it follows the read-pin
  ;; rule (admitted under :READ-ONLY) rather than the write rule
  ;; (refused under any non-T state) -- see PIN-READ-EPOCH (GH #170).
  ;; START-EPOCH: an as-of snapshot starts in the past (GH #115); it may
  ;; never start in the future, or the floor would rise above live data.
  (with-tried-lock ((lock transaction-manager))
    (let ((state (accepting-p transaction-manager)))
      (unless (or (eq state t)
                  (and allow-read-only (eq state :read-only)))
        (error 'store-not-accepting-error
               :name (graph-name (graph transaction-manager))
               :reason (if (eq state :read-only) :shadow-load state))))
    ;; A stopped store begins no transaction; a read snapshot, which
    ;; is never committed, it does (GH #10077).
    (unless allow-read-only
      (check-store-not-stopped (graph transaction-manager)))
    (let* ((graph (graph transaction-manager))
           (cache (cache graph))
           (current (tm-current-epoch transaction-manager))
           (start-tx-id (or start-epoch current)))
      ;; Before a sequence number is consumed or a transaction consed, and
      ;; typed; unreachable from the public path, which refuses earlier
      ;; (CALL-WITH-READ-SNAPSHOT, GH #356).
      (when (> start-tx-id current)
        (error 'as-of-refused :graph graph :epoch start-tx-id
                              :reason :future-epoch))
      (let ((tx (apply #'make-instance class
                       :sequence-number (next-sequence-number
                                         transaction-manager)
                       :start-tx-id start-tx-id
                       :finish-tx-id nil
                       :tx-id nil
                       :transaction-manager transaction-manager
                       :graph graph
                       :graph-cache cache
                       initargs)))
        (add-transaction tx transaction-manager)
        (setf (state tx) :active)
        tx))))

(defun %transaction-covers-graph-p (transaction graph)
  "True when TRANSACTION governs reads of GRAPH.  RECOVERY-TRANSACTION and its
subclasses carry no graph at all, and covered everything before (GH #53)."
  (let ((tg (and (slot-exists-p transaction 'graph)
                 (slot-boundp transaction 'graph)
                 (slot-value transaction 'graph))))
    (or (null tg) (eq tg graph))))

(defun read-transaction (&optional (graph *graph*))
  "The transaction a read of GRAPH resolves through: the read-write
*TRANSACTION* when it is on GRAPH, otherwise GRAPH's read-only snapshot from
*READ-SNAPSHOTS*, otherwise NIL (read non-transactionally).  Enforcement of the
cross-graph rule lives at the read/write sites themselves, not here (GH #53)."
  (if (and *transaction* (%transaction-covers-graph-p *transaction* graph))
      *transaction*
      (and *read-snapshots* (gethash graph *read-snapshots*))))

(defun call-with-read-snapshot (thunk &optional (graph *graph*)
                                &key as-of (if-reaped :error))
  "Run THUNK with reads of GRAPH resolving through a fresh, read-only MVCC
snapshot of GRAPH, so every such read resolves at one consistent epoch (a node
committed after the snapshot started is invisible).  The snapshot transaction is
registered active for THUNK's dynamic extent -- which holds the reaper's floor
so the observed versions are retained -- and is simply discarded on exit, never
validated or committed (a query writes nothing).

The snapshot is recorded in *READ-SNAPSHOTS* under GRAPH rather than bound to
*TRANSACTION*, so snapshots on several graphs COMPOSE: a cross-graph query holds
one snapshot per participating graph, each internally consistent, with
deliberately no single instant across them (GH #53).  An enclosing snapshot of
the SAME graph is inherited, as is a read-write transaction on it; an
as-of extent at the same epoch is inherited POLICY INCLUDED, so the
inner :IF-REAPED is discarded (spec §3.4, GH #356).  A no-op (THUNK runs
directly) when GRAPH has no transaction manager yet.

Also takes a read-epoch pin on GRAPH's own manager for the extent (GH #168):
under a shared image clock, a cross-store composition holds one such pin per
participating store, so store B's reaper cannot free a version store A's
snapshot could still dereference.  Nesting composes this for free -- each
graph's own CALL-WITH-READ-SNAPSHOT pins only its own manager, and the named
cost (spec sec.6) is that a long cross-store query delays reaping in every
store it touched.

:AS-OF EPOCH (GH #115, spec §2) opens the snapshot at EPOCH instead of now:
a read-only transaction started at EPOCH+1, so every read resolves to the
version whose commit epoch is the newest at or below EPOCH.  Refused with
AS-OF-REFUSED for an epoch not yet committed, inside a read-write
transaction on GRAPH, inside a snapshot of GRAPH at another epoch (the
same epoch inherits), on a memory graph, or before GRAPH has a manager.
:IF-REAPED (:ERROR, or :SKIP) says what a read of a version reaped past
:KEEP-REVISIONS does -- see VERSION-REAPED-ERROR."
  ;; &OPTIONAL GRAPH before &KEY is the brief's interface (GH #115); every
  ;; caller supplies GRAPH positionally when passing keys, so this one
  ;; SBCL lambda-list warning is a false positive -- muffle only it, not
  ;; STYLE-WARNING broadly, so real warnings in the body still surface.
  ;; #+SBCL guards the READ: the SB-KERNEL symbol does not exist on ECL
  ;; or CCL, where an unguarded declare breaks loading graph-db.
  #+sbcl
  (declare (sb-ext:muffle-conditions
            sb-kernel:&optional-and-&key-in-lambda-list))
  (let ((tm (and graph
                 (slot-boundp graph 'transaction-manager)
                 (transaction-manager graph))))
    (flet ((refuse (reason)
             (error 'as-of-refused :graph graph :epoch as-of
                                   :reason reason)))
      (when as-of
        (let ((mem (find-class 'memory-graph-mixin nil)))
          (when (or (null tm) (and mem (typep graph mem)))
            (refuse :no-version-history)))
        (when (>= as-of (tm-current-epoch tm)) (refuse :future-epoch))
        (when (and *transaction*
                   (%transaction-covers-graph-p *transaction* graph))
          (refuse :read-write-transaction))
        (let ((open (and *read-snapshots*
                         (gethash graph *read-snapshots*))))
          (when open
            (if (and (typep open 'as-of-tx) (= (as-of-epoch open) as-of))
                (return-from call-with-read-snapshot (funcall thunk))
                (refuse :snapshot-active)))))
      (cond
        ((null tm) (funcall thunk))
        ;; a read-write transaction on this graph already provides a
        ;; snapshot
        ((and *transaction* (%transaction-covers-graph-p *transaction* graph))
         (funcall thunk))
        ;; already snapshotted this graph -> inherit
        ((and *read-snapshots* (gethash graph *read-snapshots*))
         (funcall thunk))
        (t
         (let ((txn nil)
               (pin nil)
               (table (or *read-snapshots* (make-hash-table :test 'eq))))
           ;; Each acquisition is covered by cleanup from the instant it
           ;; succeeds -- a signal from PIN-READ-EPOCH after CREATE-
           ;; TRANSACTION already registered TXN must not leak the tx
           ;; entry (GH #181, #211).  Nested UNWIND-PROTECTs release in
           ;; reverse acquisition order and isolate each cleanup step, so
           ;; UNPIN runs regardless of what REMOVE-TRANSACTION later does.
           (unwind-protect
                (progn
                  (setq txn
                        (if as-of
                            (create-transaction
                             tm :allow-read-only t :start-epoch (1+ as-of)
                             :class 'as-of-tx
                             :initargs (list :as-of-epoch as-of
                                             :if-reaped if-reaped))
                            (create-transaction tm :allow-read-only t)))
                  (unwind-protect
                       (progn
                         (setq pin (pin-read-epoch tm))
                         (let ((*read-snapshots* table))
                           (setf (gethash graph table) txn)
                           (funcall thunk)))
                    (when pin (unpin-read-epoch tm pin))))
             ;; The entry must not outlive the extent: a stale snapshot
             ;; pins the reaper's floor and retains versions forever (GH
             ;; #53).  REMHASH is nested so REMOVE-TRANSACTION still runs
             ;; even if REMHASH itself signals (GH #181).
             (unwind-protect (remhash graph table)
               (when txn (remove-transaction txn tm))))))))))

(defmacro with-read-snapshot ((&optional (graph '*graph*)) &body body)
  "Evaluate BODY with reads of GRAPH pinned to a single consistent MVCC snapshot.
See CALL-WITH-READ-SNAPSHOT."
  `(call-with-read-snapshot (lambda () ,@body) ,graph))

(defmacro with-as-of (((&optional (graph '*graph*)) epoch
                       &key (if-reaped :error))
                      &body body)
  "Evaluate BODY with reads of GRAPH resolving as of EPOCH (GH #115).
See CALL-WITH-READ-SNAPSHOT :AS-OF."
  `(call-with-read-snapshot (lambda () ,@body) ,graph
                            :as-of ,epoch :if-reaped ,if-reaped))

(defun latest-epoch (graph)
  "The newest epoch an as-of read of GRAPH may name: one below the
manager's next epoch (GH #115).  Under a system clock this is the newest
epoch handed out to ANY store on it.  Signals AS-OF-REFUSED
:NO-VERSION-HISTORY for a graph with no transaction manager yet and for
a memory graph, the graphs WITH-AS-OF refuses for the same reason
(GH #356)."
  (let ((mem (find-class 'memory-graph-mixin nil)))
    (when (or (not (slot-boundp graph 'transaction-manager))
              (and mem (typep graph mem)))
      (error 'as-of-refused :graph graph :epoch nil
                            :reason :no-version-history)))
  (1- (tm-current-epoch (transaction-manager graph))))

(defun %as-of-snapshot (graph)
  "GRAPH's open as-of snapshot transaction, or NIL (GH #115)."
  (let ((s (and *read-snapshots* (gethash graph *read-snapshots*))))
    (and (typep s 'as-of-tx) s)))

(defun as-of-skipped-count (graph)
  "Reads skipped as reaped inside GRAPH's open as-of extent under
:IF-REAPED :SKIP; NIL when no as-of snapshot of GRAPH is open (GH #115)."
  (let ((s (%as-of-snapshot graph)))
    (and s (as-of-skipped s))))

;;; Commit sequence

(defun %flag-transaction-file (fd &optional (flags +tx-applied+))
  "Set the flags of the .txn file open as FD."
  (%posix-pwrite-octets fd
                        (make-array 1 :element-type '(unsigned-byte 8)
                                      :initial-element flags)
                        +tx-header-flags-offset+))

(defun %flag-transaction-file-at (file &optional (flags +tx-applied+))
  (let ((fd (%posix-open file +o-wronly+)))
    (unwind-protect (%flag-transaction-file fd flags)
      (%posix-close fd))))

(defun transaction-file-flagged-p (file)
  "True when FILE, a .txn file, says no open is to replay it (GH #10027)."
  (with-open-file (stream file :element-type '(unsigned-byte 8))
    (and (< +tx-header-flags-offset+ (file-length stream))
         (file-position stream +tx-header-flags-offset+)
         (= +tx-applied+ (read-byte stream)))))

(defun mark-as-committed (file &key (wait t))
  "Delete FILE, a .txn file no open is to replay, or give it the type
\"committed\" and take its flag off: its name says it then.  WAIT is
%DELETE-FILE's."
  (if *delete-committed-transaction-files*
      (%delete-file file :wait wait)
      (let ((committed (make-pathname :type "committed" :defaults file)))
        (%rename-file file committed)
        (ignore-errors (%flag-transaction-file-at committed 0)))))

(defun discard-transaction-file (file tm)
  "MARK-AS-COMMITTED of FILE, without a wait.  One that cannot go now is
added to TM's LEFT-FILES, for a later commit or the close (GH #10008)."
  (handler-case (mark-as-committed file :wait nil)
    (error (c)
      (when (probe-file file)
        (log:warn "~A cannot be deleted yet, and stays until it can: ~A"
                  file c)
        (with-transaction-manager-lock (tm)
          (unless (member file (left-files tm) :test #'equal)
            (setf (left-files tm)
                  (append (left-files tm) (list file)))))))))

(defun note-unmarked-file (file tm)
  "Have FILE, a .txn file that should say it is done with and does not,
settled before anything newer is applied."
  (with-transaction-manager-lock (tm)
    (setf (unmarked-files tm)
          (append (unmarked-files tm) (list file)))))

(defun settle-unmarked-files (tm)
  "Mark or delete each of TM's UNMARKED-FILES, or signal
OLDER-TRANSACTION-UNSETTLED-ERROR: an open would apply it over what is newer
(GH #10029).  None is kept as \"committed\", as it may be a refused one's,
but one that cannot go yet: DELETE-LEFT-FILES asks the option again."
  (when (unmarked-files tm)
    (with-transaction-manager-lock (tm)
      (let ((*delete-committed-transaction-files* t))
        (loop for file = (first (unmarked-files tm))
              while file
              do (when (probe-file file)
                   (handler-case (%flag-transaction-file-at file)
                     (error (c)
                       (handler-case (mark-as-committed file :wait nil)
                         (error ()
                           (when (probe-file file)
                             (error 'older-transaction-unsettled-error
                                    :file file :cause c))))))
                   (discard-transaction-file file tm))
                 (pop (unmarked-files tm)))))))

(defun delete-left-files (tm &key wait)
  "MARK-AS-COMMITTED of TM's LEFT-FILES, the oldest first, up to one that
still cannot go.  WAIT is %DELETE-FILE's."
  (when (left-files tm)
    (with-transaction-manager-lock (tm)
      (loop for file = (first (left-files tm))
            while file
            do (handler-case (mark-as-committed file :wait wait)
                 (error () (when (probe-file file) (return))))
               (pop (left-files tm))))))

(defun apply-transaction-file (function file fd tm)
  "Call FUNCTION, which applies FILE, a .txn file replayed or received, then
flag FILE and delete it.  FD is its descriptor, closed here: opened before
the apply, so that a file nobody may write to is refused with nothing
applied.  One that is flagged and cannot go is added to TM's LEFT-FILES; one
that is neither signals, and nothing newer is applied until it is settled:
an open would apply it over that (GH #10027, #10029).  The warnings of the
apply come last."
  (with-warnings-after
    (let ((flagged-p nil))
      (unwind-protect
           (with-id-file ((graph tm))
             (settle-unmarked-files tm)
             (holding-off-interrupts
               (funcall function)
               ;; Noted in here: a held-off limit leaves at the end of it.
               (handler-case (progn (%flag-transaction-file fd)
                                    (setf flagged-p t))
                 (error () (note-unmarked-file file tm)))))
        (%posix-close fd))
      (if flagged-p
          (discard-transaction-file file tm)
          (mark-as-committed file)))))

(defmethod %rollback ((tx tx))
  (unless (eql (state tx) :active)
    (error "Transaction ~A is not active" tx))
  (setf (state tx) :aborted))

(defun validate-live-heads (tx graph)
  "Signal STALE-REVISION-ERROR when an update's or delete's OLD-NODE is not
GRAPH's live head for that id, which the apply would archive over the real
head (GH #355), or when the id has no head, which a sync's purge leaves
(GH #572).  The safety net behind %TRANSACTION-PRE-IMAGE: runs after OCC
validation under the manager lock, before anything is journaled, so a
mismatch cannot be a concurrent commit.  Only an id that TX itself creates
may have no head yet."
  (dolist (write (writes tx))
    (when (typep write 'tx-update)
      (let* ((old (old-node write))
             (head (let ((*graph* graph))
                     (lookup-node (tx-write-table write graph)
                                  (id old) graph))))
        (cond ((node-p head)
               (when (or (/= (revision head) (revision old))
                         (/= (commit-epoch head) (commit-epoch old)))
                 (error 'stale-revision-error
                        :instance (string-id old)
                        :stale-revision (revision old)
                        :stale-epoch (commit-epoch old)
                        :current-revision (revision head)
                        :current-epoch (commit-epoch head))))
              ((not (nth-value 1 (gethash (id old)
                                          (table (create-set tx)))))
               (error 'stale-revision-error
                      :instance (string-id old)
                      :stale-revision (revision old)
                      :stale-epoch (commit-epoch old)
                      :current-revision nil)))))))

(defun check-disk-room (graph &optional (size 0))
  "Signal DISK-ROOM-LOW-ERROR when the disk of GRAPH's store has less free
than *MINIMUM-DISK-ROOM* and twice SIZE, the octets of the log files to be
applied.  A write into a hole of a mapped file that the disk cannot take
would stop a commit half applied (GH #10008).  Passes when the room is not
known, and for a memory graph, which maps no nodes."
  (when (and *minimum-disk-room* (not (memory-graph-p graph)))
    (let ((room (ignore-errors (%disk-room (location graph))))
          ;; Measured: large nodes take the size again, small indexed ones
          ;; up to 2.7 times it; the minimum covers the difference.
          (needed (+ *minimum-disk-room* (* 2 size))))
      (when (and room (< room needed))
        (error 'disk-room-low-error :location (location graph)
                                    :room room :needed needed)))))

(defun %commit-has-record-p (tx)
  "Does TX's commit write a record?  One that only read has none.  An
op that a hub re-homes has, though the merge left it nothing to write:
its conflicts are recorded, and it is known when it is pushed again
(GH #558)."
  (or (writes tx)
      (and *peer-rehome-op* (peer-graph-p (graph tx)))))

(defun %call-with-commit-lock (tx function)
  "FUNCTION under the lock of TX's manager, and past its store's gate
first when the commit has a record.  One that only read writes the
mark alone, which a checkpoint does not copy, and waits for no
checkpoint (store-gate.lisp, GH #10119)."
  (flet ((locked ()
           (call-with-transaction-manager-lock
            function (transaction-manager tx))))
    (if (%commit-has-record-p tx)
        (call-with-store-gate #'locked (graph tx))
        (locked))))

(defmacro with-commit-lock ((tx) &body body)
  "BODY, the commit of TX, under its manager's lock, and past its
store's gate when it writes.  Its warnings are put on TX, for after the
commit."
  (let ((kept (gensym "KEPT")))
    `(let ((,kept '()))
       (multiple-value-prog1
           (keeping-warnings ((lambda (c) (push c ,kept)))
             (%call-with-commit-lock ,tx (lambda () ,@body)))
         (setf (kept-warnings ,tx) (nreverse ,kept))))))

(defvar *committing* '()
  "The transactions that this thread is committing, the innermost first.")

(defun %inside-commit-p (tx)
  "Is TX begun by a function that a commit to the same store calls?  Signals
when it writes.  When not, there is nothing to commit: an id and an entry in
the log would come before those of the commit around it."
  (when (find (transaction-manager tx) *committing*
              :key #'transaction-manager)
    (when (writes tx)
      (error 'write-during-commit-error :operation :commit))
    t))

(defmethod %commit ((tx tx))
  (when (and (eql (state tx) :active)
             (not (%inside-commit-p tx)))
    (let ((tm (transaction-manager tx))
          (*committing* (cons tx *committing*))
          ;; The store's commit log, or NIL: then a .txn file.
          (log (transaction-log tx))
          (crc nil)
          (tmp nil)
          (fd nil)
          (renamed nil))
      (setf (state tx) :committing)
      (unwind-protect
           (progn
             ;; Serialize the transaction and write its log file BEFORE taking
             ;; the manager lock, so the bulk serialization + disk write are off
             ;; the serialized commit path (this is the main relief for the
             ;; commit-lock convoy on CCL/ECL).  Under the lock,
             ;; FINALIZE-TX-PERSISTENCE only writes its id and renames it
             ;; to its durable, recovery-visible, id-keyed name.
             (when (writes tx)
               (check-disk-room (graph tx)))
             (cond ((null log)
                    (multiple-value-setq (tmp fd)
                      (prepare-tx-persistence tx))
                    ;; A bulk load without a log file has no size to go by.
                    (when (and fd (writes tx))
                      (check-disk-room (graph tx) (length (bytes tx)))))
                   ((%commit-has-record-p tx)
                    (let ((octets (assemble-tx-bytes tx)))
                      (check-disk-room (graph tx) (length octets))
                      (setf crc (crc32c octets)))))
             (with-commit-lock (tx)
               ;; One that began before the stop: it would put the
               ;; mark past the record the stop is about.
               (check-store-not-stopped (graph tx))
               (when (and (writes tx) (null log))
                 (settle-unmarked-files tm))
               ;; finish-tx-id is read under the manager lock so no commit of
               ;; THIS store can allocate an epoch between the read and VALIDATE
               ;; (GH #168 for the shared-clock case).
               (setf (finish-tx-id tx) (tm-current-epoch tm))
               (unless (validate tx)
                 (error 'validation-conflict :transaction tx))
               ;; After OCC, so a mismatch is a stale object, never a
               ;; concurrent commit (GH #355).
               (validate-live-heads tx (graph tx))
               ;; The validators compose their own overlay over committed
               ;; state, so they read with the engine's off (GH #408,
               ;; spec §4.6).
               (let ((*read-own-writes* nil))
                 ;; Unique constraints (issue #6): a pre-durability check
                 ;; under the same manager lock -- a violation aborts before
                 ;; FINALIZE-TX-PERSISTENCE, so nothing is journaled (the
                 ;; UNWIND-PROTECT below drops the temp file).
                 (validate-unique-constraints tx (graph tx))
                 ;; Declarative value constraints (GH #149): same region,
                 ;; same reason -- a violation aborts before anything is
                 ;; journaled.
                 (validate-value-constraints tx (graph tx))
                 ;; Cardinality (GH #155): same region; counts the store's
                 ;; adjacency overlaid with this transaction's edge writes.
                 (validate-cardinality-constraints tx (graph tx))
                 ;; Domain and range (GH #156): same region; the other end
                 ;; is read through the commit view.
                 (validate-domain-range-constraints tx (graph tx))
                 ;; Subsystem validators (GH #157 4b): same region, same
                 ;; abort-before-durability contract.
                 (dolist (fn *commit-validators*)
                   (funcall fn tx (graph tx))))
               ;; Vector-segment dimension check (Task 4 fix): same pre-durability,
               ;; manager-locked region as the unique-constraint check above -- a
               ;; mismatch aborts before FINALIZE-TX-PERSISTENCE, so the node write
               ;; is never journaled/applied and no node/segment drift can occur.
               (validate-vector-segment-dimensions tx (graph tx))
               ;; The application's code, all of it.  The id is drawn once
               ;; it is done: a reader or another store of the clock may
               ;; come meanwhile, and to them an id drawn is one stored.
               (plan-writes tx (graph tx) (tm-current-epoch tm))
               ;; Vector-segment capacity: same region, same reason.  This one
               ;; does not merely check -- it GROWS each segment to the capacity
               ;; this transaction needs, so APPLY-TRANSACTION does not need to
               ;; grow (and cannot fail a grow after the node write is durable).
               ;; The manager lock serialises COMMITS, so no other commit can
               ;; consume the capacity in between.  It does NOT exclude
               ;; REBUILD-VECTOR-SEGMENT-BATCHED, which runs lock-free by
               ;; design; read ENSURE-VECTOR-SEGMENT-CAPACITY's docstring for
               ;; exactly what that leaves reachable and why it is benign while
               ;; relocation is on.
               (ensure-vector-segment-capacity tx (graph tx))
               (prune-committed-transactions tm)
               ;; Cheap under the lock: rename temp to its final id-keyed name
               ;; (+ append replication log in commit order for masters).  Must
               ;; precede apply-transaction so the durable record exists before
               ;; the change is visible in memory.
               ;; From the rename on, the transaction is to take effect
               ;; whole: a limit on its caller's time comes after it.
               (with-id-file ((graph tx))
                 (with-storing-epoch (tm)
                   (setf (transaction-id tx) (tm-next-epoch tm))
                   (holding-off-interrupts
                     ;; With a log the commit takes effect at the
                     ;; append (docs/commit-steps.md, step 7).
                     (if log
                         (when crc
                           (let ((op (and (peer-graph-p (graph tx))
                                          (commit-peer-op tx))))
                             (append-log-record tx log crc op)
                             ;; On the disk before anybody can read it.
                             (when (eq :strict (tx-level tx))
                               (%call-naming-commit
                                tx (lambda () (commit-log-flush log))))
                             ;; Before the apply, whose last write is
                             ;; the mark: an error here stops the store,
                             ;; and its open has the record (GH #10045).
                             (when op
                               (record-committed-op (graph tx) (first op)
                                                    (third op)
                                                    (fourth op)))))
                         (finalize-tx-persistence tx tmp fd))
                     (setf renamed t)
                     ;; Inside the manager lock so that:
                     ;; (a) applies happen in tx-id order (no lower-tx-id apply
                     ;;     overwrites a higher one);
                     ;; (b) the graph cache is updated before the lock is
                     ;;     released: a transaction created after this commit
                     ;;     (start-tx-id > this tx-id) reads the committed
                     ;;     value, not a stale pre-apply snapshot.
                     (apply-transaction tx (graph tx))
                     ;; TX itself is kept, to validate others against.
                     (setf (write-plan tx) nil)
                     ;; Under the lock too: once it is released, a newer commit
                     ;; may be applied, and this file must not be replayed over
                     ;; it (GH #10027).
                     (when (and fd (not (retain-committed-transaction-p
                                         (graph tx))))
                       (handler-case (%flag-transaction-file fd)
                         (error (c)
                           (log:error "Transaction ~D is committed, but ~A ~
cannot be marked (~A): killed before it is deleted, an open applies it again"
                                      (transaction-id tx)
                                      (transaction-pathname tx)
                                      c)
                           ;; Of one that wrote nothing, it is harmless.
                           (when (writes tx)
                             (note-unmarked-file (transaction-pathname tx)
                                                 tm)))))
                     (setf (state tx) :committed))))))
        ;; The .txn file's descriptor, on every way out.
        (when fd
          (%posix-close fd))
        ;; On validation conflict (retry) or any error before the rename, drop
        ;; the orphan temp file so prepared-but-not-committed attempts don't leak.
        (when (and tmp (not renamed))
          (ignore-errors (%delete-file tmp)))
        (when (and (write-plan tx) (not renamed))
          (withdraw-plan (shiftf (write-plan tx) nil)))
        ;; Its record is in the log and it is not applied whole: no
        ;; commit may put the mark past it (GH #10077; the rest of a
        ;; stop is GH #10045's).
        (when (and (log-position tx) (not (eql (state tx) :committed)))
          (stop-store (graph tx) "a commit was not applied whole"))))))

(defun transaction-committed-p (tx)
  "True once TX, a transaction, has taken effect.  Whatever its thread is
told after that, a time limit or an error of a hook, does not undo it."
  (eql (state tx) :committed))

(defgeneric retain-committed-transaction-p (graph)
  (:documentation "When true, GRAPH keeps the .txn files of its commits
until a checkpoint, where a store on disk deletes each once it is
applied.  Asked only of a store without a commit log, made under
*COMMITS-TO-FILES-P*: T for a memory graph, whose heap is no file.")
  (:method (graph) (declare (ignore graph)) nil))

(defmethod cleanup-transaction ((tx tx))
  (let ((transaction-manager (transaction-manager tx)))
    (if (eql (state tx) :committed)
        ;; WAL-suppressed (GH #170 Task 4): FINALIZE-TX-PERSISTENCE never
        ;; renamed a .txn file into place for this commit, so there is
        ;; nothing here for MARK-AS-COMMITTED to delete/rename -- calling
        ;; it anyway would RENAME-FILE a path that was never created.
        (progn
          (delete-left-files transaction-manager)
          (unless (or (wal-suppressed-p (graph tx))
                      (commit-log (graph tx))
                      (retain-committed-transaction-p (graph tx)))
            (discard-transaction-file (transaction-pathname tx)
                                      transaction-manager)))
        (remove-transaction tx transaction-manager))))


(defun commit (&optional (transaction *transaction*))
  "Commit TRANSACTION (the current one by default), making its changes durable.
WITH-TRANSACTION commits automatically on normal exit, so this is rarely
called directly.  Signals NO-TRANSACTION-IN-PROGRESS if none is active."
  (unless *transaction*
    (error 'no-transaction-in-progress))
  (%commit transaction))

(defun rollback (&optional (transaction *transaction*))
  "Abort TRANSACTION (the current one by default), discarding its changes.
Signals NO-TRANSACTION-IN-PROGRESS if none is active."
  (unless *transaction*
    (error 'no-transaction-in-progress))
  (%rollback transaction))


;;; The store's commit log (commit-log.lisp; GH #10077).  The steps are
;;; docs/commit-steps.md's, the rules docs/tla/Commit.tla's.

(defun transaction-log (tx)
  "The commit log that TX's record goes to, or NIL: then its store keeps
a .txn file for each commit, or nothing at all."
  (let ((graph (graph tx)))
    (and (not (wal-suppressed-p graph))
         (commit-log graph))))

(defun %call-naming-commit (tx function)
  "Call FUNCTION; a COMMIT-NOT-DURABLE from it says which commit."
  (handler-bind ((commit-not-durable
                   (lambda (c)
                     (setf (commit-not-durable-transaction-id c)
                           (transaction-id tx)
                           (commit-not-durable-store c)
                           (graph-name (graph tx))))))
    (funcall function)))

(defun commit-peer-op (tx)
  "What the commit of TX to a peer puts in its record after the writes,
as (OP PACKET CHANGES RECORD): the op's identity, its packet, its stamp
changes and their record.  The peer's clock is past the op's stamp, and
the conflicts of a re-homed op are on the disk: once it is committed its
merge does not run again (GH #558)."
  (let* ((graph (graph tx))
         (op (commit-op-identity graph))
         (changes (op-stamp-changes tx op)))
    (record-peer-conflicts graph (tx-conflicts tx))
    (list op (op-identity-packet op) changes (peer-record changes))))

(defun append-log-record (tx log crc &optional peer-op)
  "Append TX's record to LOG: step 7.  CRC is the CRC-32C of its BYTES.
With PEER-OP, COMMIT-PEER-OP's, the record is a peer's op: the identity
and the stamps follow the writes, as in its .txn file (the spec, section
4).  Signals LOG-APPEND-ERROR when the commit is to be refused."
  (let ((tail (and peer-op
                   (join-octets (second peer-op) (fourth peer-op)))))
    (%call-naming-commit
     tx (lambda ()
          (setf (log-position tx)
                (commit-log-append
                 log (transaction-id tx) (bytes tx)
                 (if tail (crc32c tail :crc crc) crc)
                 :kind (if peer-op +log-peer-op+ +log-transaction+)
                 :tail tail))))))

(defun tx-level (tx)
  "TX's level: the one it was given, or its store's."
  (or (tx-durability tx) (graph-durability (graph tx))))

;; Tests swap it; ECL would compile a same-file call directly.
(declaim (notinline await-durable))
(defun await-durable (tx)
  "Return once TX's record is flushed: step 10; a :RELAXED one's will be
within *LOG-FLUSH-INTERVAL*.  Signals COMMIT-NOT-DURABLE when that is
not known; the store has stopped then."
  (let ((log (commit-log (graph tx)))
        (position (log-position tx)))
    (when (and log position)
      (if (eq :relaxed (tx-level tx))
          (commit-log-flush-soon log)
          (%call-naming-commit
           tx (lambda () (commit-log-await log position)))))))

(defun flush-left-commit (tx)
  "Have the log flushed soon when TX took effect and its thread leaves
before the wait of step 10: on an idle store nobody else would, and no
slave is sent what is not flushed (GH #10078)."
  (let ((log (commit-log (graph tx))))
    (when (and log (log-position tx) (transaction-committed-p tx))
      (commit-log-flush-soon log))))

(defun stop-store (graph cause)
  "Have GRAPH begin and commit no transaction until it is closed and
opened, because of CAUSE: its commit log failed, or a commit that is in
the log was not applied whole.  Reads outside a transaction go on.  The
rest of a stop is GH #10045's."
  (unless (store-stopped graph)
    (setf (store-stopped graph) (or cause t))
    (log:error "~A commits nothing more until it is closed and opened: ~A"
               (graph-name graph) cause)))

(defun check-store-not-stopped (graph)
  "Signal STORE-NOT-ACCEPTING-ERROR, reason :STOPPED, when GRAPH has
stopped."
  (when (store-stopped graph)
    (error 'store-not-accepting-error :name (graph-name graph)
                                      :reason :stopped)))

(defgeneric replay-floor (graph)
  (:documentation "The id above which an open of GRAPH applies the
records of its commit log: the mark.  A memory graph's is its image's
position (GH #10079; the spec's section 8).")
  (:method (graph) (load-highest-transaction-id graph)))

(defgeneric log-retire-mark (graph &key closing)
  (:documentation "The highest id that GRAPH's own files hold, its mark
or a memory graph's image: no segment with a record above it may go.
With CLOSING, at a close.  LOG-RETIRE-FLOOR has the rest.")
  (:method (graph &key closing)
    ;; At a close not the id file: a close must not fail on it (GH #168).
    ;; A store that has committed knows its mark without the file.
    (or (watermark-cache graph)
        (if closing 0 (load-highest-transaction-id graph)))))

(defun %open-log-in (graph directory)
  "Open the commit log in DIRECTORY as GRAPH's.  Nothing goes here: the
open retires after its replay (RETIRE-LOG)."
  (setf (commit-log graph)
        (open-commit-log
         directory
         :keep nil
         ;; A log that is made is for a store that holds every id up to
         ;; its mark: its first segment says so (GH #10080).
         :above (replay-floor graph)
         :retire (lambda () (retire-log graph) nil)
         :with-lock (lambda (function)
                      (with-transaction-manager-lock
                          ((transaction-manager graph))
                        (funcall function)))
         :on-stop (lambda (cause) (stop-store graph cause)))))

(defgeneric open-store-log (graph)
  (:documentation "Open GRAPH's commit log: when it keeps one, or when
one is there, for REPLAY-COMMIT-LOG alone."))

(defmethod open-store-log ((graph graph))
  "A store on disk says in its heap that it keeps one.  A store of an
older format, which MIGRATE-GRAPH opens to read, gets none (GH #543)."
  (let* ((directory (persistent-transaction-directory graph))
         (heap (memory-mmap (heap graph)))
         (found (get-byte heap +memory-storage-version-offset+))
         (keeps-p (and (uses-commit-log-p graph)
                       (member found (list +storage-version+
                                           +log-storage-version+)))))
    (when (and keeps-p (/= found +log-storage-version+))
      (set-byte heap +memory-storage-version-offset+
                +log-storage-version+))
    ;; A store that feeds says so in its files: an open in another
    ;; role must not retire what a slave or a device has yet to get.
    (when (and keeps-p (journals-own-feed-p graph))
      (ensure-directories-exist directory)
      (note-commit-log-feed directory))
    (when (or keeps-p
              (and (probe-file directory) (%segment-files directory)))
      (%open-log-in graph directory))))

(defun feeds-from-log-p (graph)
  "True when GRAPH's commit log is one that slaves or devices are sent
from, by this role or an earlier one: a role that does not feed lets
none of its segments go (LOG-RETIRE-FLOOR).  The note says so, and so do
the replication logs of an engine before the commit log that hold
something (OLDER-FEED-P): it wrote no note, and a store of such a
master, hub or device may be opened first in a role that does not feed
(GH #10080, #10114)."
  (and (commit-log graph)
       (or (commit-log-feed-p (commit-log-directory (commit-log graph)))
           (older-feed-p graph))
       t))

;; A test swaps it; ECL would compile a same-file call directly.
(declaim (notinline log-retire-floor))
(defun log-retire-floor (graph &key closing)
  "=> the id at or below which GRAPH's commit log may let go of segments,
and the octets of them to keep; or NIL: nothing may go.  With the
readers' lock held.  The spec's section 17:
- a plain store and a slave: what the store's files hold;
- a master and a hub: that, no further than what each reader has had,
  and the size the store keeps for readers that are away;
- a device: that, no further than what its hub has acknowledged;
- a store that has fed, in a role that does not: nothing, since such an
  open does not know the store's readers.
In each, what the store's files hold is no further than its checkpoint:
the records above that are what goes on from it (CHECKPOINT-LOG-FLOOR,
GH #10119; the checkpoint design, section 7)."
  (let ((mark (let ((mark (log-retire-mark graph :closing closing))
                    (floor (checkpoint-log-floor graph)))
                (if floor (min mark floor) mark))))
    (cond ((not (journals-own-feed-p graph))
           (unless (feeds-from-log-p graph)
             (values mark 0)))
          ((and (peer-graph-p graph) (eq :device (peer-role graph)))
           (values (min mark (load-peer-push-ack graph)) 0))
          ((graph-log-keep-size graph)
           (values (reduce #'min (log-readers graph)
                           :key #'funcall :initial-value mark)
                   (graph-log-keep-size graph))))))

(defun feed-starts-above (graph)
  "The id below which a reader of GRAPH's feed would miss a record: where
its commit log starts, or before that the replication logs that an older
engine left, as long as the commit log goes on from them.  0 without
either.  With the readers' lock held, the feed does not move meanwhile."
  (let* ((log (commit-log graph))
         (older (all-replication-logs graph))
         (start (if log (commit-log-starts-above log) 0)))
    (if (and older
             (or (null log) (<= start (older-feed-end graph))))
        (1- (minimum-transaction-id (first older)))
        start)))

(defun retire-log (graph &key closing)
  "Let go of what GRAPH's commit log may, by LOG-RETIRE-FLOOR: an older
engine's replication logs first, then segments, the oldest first.  The
readers' lock is held from the floor to the last delete.  => how many
segments went."
  (let ((log (commit-log graph)))
    (if (or (null log) (commit-log-in-doubt log))
        0
        (with-recursive-lock-held ((log-readers-lock graph))
          (multiple-value-bind (mark keep)
              (log-retire-floor graph :closing closing)
            (cond (mark
                   (retire-older-logs graph log mark keep)
                   (commit-log-retire log mark :keep keep))
                  (t 0)))))))

(defun retire-log-at-open (graph)
  "RETIRE-LOG for an open, which does not fail for it: what may go is
looked at again by the log's thread, and by the next open."
  (handler-case (retire-log graph)
    (error (c)
      (log:warn "~A retires nothing of its commit log at this open: ~A"
                (graph-name graph) c)
      0)))

(defun call-as-log-reader (graph position function)
  "Call FUNCTION as a reader of GRAPH's feed whose last id is what
POSITION, a function of no arguments, gives: no segment with a record
above it goes meanwhile.  FUNCTION is given FEED-STARTS-ABOVE as it was
when the reader was listed, in the same hold of the readers' lock, and
decides what a reader below it gets.  => what FUNCTION returns."
  (unwind-protect
       (funcall function
                (with-recursive-lock-held ((log-readers-lock graph))
                  (prog1 (feed-starts-above graph)
                    (push position (log-readers graph)))))
    (with-recursive-lock-held ((log-readers-lock graph))
      (setf (log-readers graph)
            (remove position (log-readers graph) :count 1)))
    ;; What it held may go.
    (let ((log (commit-log graph)))
      (when log
        (commit-log-retire-soon log)))))

(defun close-store-log (graph)
  "Flush and close GRAPH's commit log, if it has one open, and let go of
what it may by LOG-RETIRE-FLOOR.  A floor that cannot be had is logged:
then nothing goes."
  (when (commit-log graph)
    (multiple-value-bind (mark keep)
        (handler-case
            (with-recursive-lock-held ((log-readers-lock graph))
              (multiple-value-bind (mark keep)
                  (log-retire-floor graph :closing t)
                (when (and mark
                           (not (commit-log-in-doubt (commit-log graph))))
                  (retire-older-logs graph (commit-log graph) mark keep))
                (values mark keep)))
          (error (c)
            (log:warn "~A retires nothing of its commit log at this ~
close: ~A" (graph-name graph) c)
            nil))
      ;; Not under the readers' lock: the close waits for the log's
      ;; thread, which may be in RETIRE-LOG.
      (close-commit-log (shiftf (commit-log graph) nil)
                        :mark (or mark 0) :keep (and mark keep)))))

(defun commit-log-replay-due-p (graph)
  "True when GRAPH's commit log holds a record above its REPLAY-FLOOR:
one that an open is to apply."
  (let ((log (commit-log graph)))
    (and log
         (> (commit-log-highest-id log) (replay-floor graph)))))

(defun record-packets-end (body)
  "Where the header and the writes end in BODY, a record's: what is
sent.  A peer's op goes on from there (+LOG-PEER-OP+)."
  (+ +tx-header-size+
     (write-size (deserialize-tx-header-vector body))))

(defun load-tx-octets (octets)
  "The TX-HEADER, with its writes, of a transaction's OCTETS as
ASSEMBLE-TX-BYTES makes them: a record's body."
  (let ((offset 0) (end (length octets)))
    (flet ((packet ()
             (let* ((size (and (<= (+ offset 8) end)
                               (deserialize-uint64 octets offset)))
                    (next (and size (+ offset size))))
               (unless (and next (<= 8 size) (<= next end))
                 (error "A transaction's record ends inside a packet, at ~
octet ~D of ~D" offset end))
               (prog1 (subseq octets offset next)
                 (setf offset next)))))
      (let ((header (deserialize-tx-header-vector (packet))))
        (setf (writes header)
              (loop repeat (write-count header)
                    collect (deserialize-tx-write-vector (packet))))
        header))))

(defun load-peer-tail (body)
  "The op, (OP-ID ORIGIN LAMPORT), and its stamp changes, of BODY, a
record's of +LOG-PEER-OP+: they follow its writes."
  (let* ((start (record-packets-end body))
         (stamps (+ start +peer-meta-packet-size+))
         (size (deserialize-uint64 body stamps)))
    (multiple-value-bind (origin op-id lamport)
        (deserialize-peer-meta body start)
      (values (list op-id origin lamport)
              (deserialize (subseq body (+ stamps 8) (+ stamps 8 size)))))))

(defun %replay-record (graph id kind body newest-p)
  "Apply the transaction ID of GRAPH's log, whose record is of KIND with
the body BODY.  A peer's op is applied as its author's, with its stamps,
and is known as applied when it comes back (GH #555, #10041).  Only the
newest's count work can be in doubt (GH #521)."
  (multiple-value-bind (op stamps)
      (if (= kind +log-peer-op+)
          (load-peer-tail body)
          (values nil nil))
    ;; A counter restored from a checkpoint is below this op's stamp.
    ;; Before the id file's lock: the gate comes first (GH #10120).
    (when (and op (peer-graph-p graph))
      (peer-observe-lamport graph (third op)))
    (let* ((transaction (make-instance
                         'recovery-transaction
                         :transaction-id id
                         :writes (let ((*adopt-types-at-decode* t))
                                   (writes (load-tx-octets body)))
                         :op op :stamps stamps))
           (*peer-rehome-op* op)
           (*add-to-indexes-unless-present-p* t)
           (*skip-list-sole-writer-p* t)
           (*reconcile-absent-writes* (%device-replay-p graph))
           (*count-replay* (count-replay-mode graph id newest-p)))
      (with-warnings-after
        (with-id-file (graph)
          (holding-off-interrupts
            ;; Before the apply, as in the commit: the mark is the
            ;; apply's last write, and no replay comes back after it.
            (when (and op (peer-graph-p graph))
              (apply-stamp-changes graph stamps)
              (unless (op-applied-p graph (first op))
                (record-applied-op graph (first op) (third op))))
            (apply-transaction transaction graph)))))))

(defun replay-commit-log (graph)
  "Apply the records of GRAPH's commit log above its REPLAY-FLOOR, the
highest id applied, in order, and nothing else (GH #10077; spec, section
6).  At most the first of them was applied in part.  The log is read
twice, and each record applied as it is read the second time: above a
checkpoint it has no bound (GH #10120).  => how many were applied."
  (let ((log (commit-log graph))
        (count 0))
    (when log
      (let ((floor (replay-floor graph))
            (last 0) (octets 0))
        (flet ((ours-p (kind)
                 (or (= kind +log-transaction+) (= kind +log-peer-op+))))
          (map-commit-log (lambda (id kind body)
                            (when (ours-p kind)
                              (setf last id)
                              (incf octets (length body))))
                          log :above floor)
          (when (plusp last)
            (check-disk-room graph octets)
            ;; UPTO: nothing the replay itself appends is read.
            (map-commit-log (lambda (id kind body)
                              (when (ours-p kind)
                                (%replay-record graph id kind body
                                                (= id last))
                                (incf count)))
                            log :above floor :upto last)))))
    count))


;;; Recovering/restoring transactions

(defclass recovery-transaction ()
  ((transaction-id
    :initarg :transaction-id
    :accessor transaction-id)
   (writes
    :initarg :writes
    :accessor writes)
   (op
    :initarg :op
    :initform nil
    :reader tx-op)
   (stamps
    :initarg :stamps
    :initform '()
    :reader tx-stamps
    :documentation "The changes its op makes to the field stamps, for
    APPLY-STAMP-CHANGES (GH #10041).")))

(defun transaction-file-id (file)
  (parse-integer (pathname-name file) :radix 16))

(defun load-recovery-transaction (file)
  ;; The filename (~16,'0X hex, set by the rename in
  ;; FINALIZE-TX-PERSISTENCE) is the replay key; the header id is written
  ;; after the lock and cross-checked here, 0 being the crash window
  ;; between the two (#422, the 2026-11-04 txn-header-id spec).
  (let* ((tx-header (load-tx-file file))
         (header-id (transaction-id tx-header))
         (filename-id (transaction-file-id file)))
    (unless (or (zerop header-id) (= header-id filename-id))
      (error 'transaction-file-id-mismatch
             :file file :header-id header-id :filename-id filename-id))
    (make-instance 'recovery-transaction
                   :transaction-id filename-id
                   :writes (writes tx-header)
                   :op (tx-op tx-header)
                   :stamps (tx-stamps tx-header))))

(defmethod call-with-transaction-lock ((transaction recovery-transaction) fun)
  ;; No locking during recovery
  (funcall fun))

(defun transaction-files (graph)
  "GRAPH's .txn files, the oldest first."
  (sort (directory
         (make-pathname :name :wild
                        :type "txn"
                        :defaults (persistent-transaction-directory graph)))
        #'string< :key 'pathname-name))

(defgeneric recovery-transaction-files (graph)
  (:documentation "The .txn files an open of GRAPH is to replay, the oldest
first: those not flagged (GH #10027).")
  (:method (graph)
    (remove-if #'transaction-file-flagged-p (transaction-files graph))))

(defun %recover-transaction-file (graph transaction-file newest-p)
  "Replay one logged transaction of GRAPH and consume its file.  Only
the newest file's count work can be in doubt (GH #521, design C3)."
  (let* ((transaction (load-recovery-transaction transaction-file))
         (op (tx-op transaction))
         ;; A node it creates is its author's (GH #555).
         (*peer-rehome-op* op)
         (*add-to-indexes-unless-present-p* t)
         ;; Nothing else writes during a replay, so a half-spliced
         ;; skip-list node is a killed writer's (GH #527).
         (*skip-list-sole-writer-p* t)
         (*reconcile-absent-writes* (%device-replay-p graph))
         (*count-replay*
           (count-replay-mode graph (transaction-id transaction)
                              newest-p)))
    (flet ((replay ()
             (apply-transaction transaction graph)
             (when (and op (peer-graph-p graph))
               ;; The kill can have come between the two (GH #10041).
               (apply-stamp-changes graph (tx-stamps transaction))
               (unless (op-applied-p graph (first op))
                 (record-applied-op graph (first op) (third op))))))
      ;; A memory-graph keeps its journal until a clean-close checkpoint
      ;; clears it, so replay must not consume the tail (a crash between
      ;; open and the next checkpoint would otherwise lose it).
      (if (retain-committed-transaction-p graph)
          (replay)
          (apply-transaction-file #'replay transaction-file
                                  (%posix-reopen transaction-file +o-wronly+)
                                  (transaction-manager graph))))))

(defun transaction-file-op-p (file)
  "True when FILE, a .txn file, has an op's identity after its writes: a
peer's, since GH #555."
  (with-open-file (stream file :element-type '(unsigned-byte 8))
    (let ((header (make-tx-header-vector)))
      (when (= (read-sequence header stream) +tx-header-size+)
        (let ((end (+ +tx-header-size+
                      (write-size (deserialize-tx-header-vector header)))))
          (when (<= end (file-length stream))
            (file-position stream end)
            (and (read-op-identity stream) t)))))))

(defun unfinished-peer-op (graph)
  "=> the id of the first op of a hub or a device that an open of GRAPH
is to finish, or NIL: a .txn file with an op's identity, or a record of
its commit log above the replay's floor."
  (or (loop for file in (recovery-transaction-files graph)
            when (transaction-file-op-p file)
              return (transaction-file-id file))
      (let ((log (commit-log graph)))
        (when log
          (map-commit-log (lambda (id kind body)
                            (declare (ignore body))
                            (when (= kind +log-peer-op+)
                              (return-from unfinished-peer-op id)))
                          log :above (replay-floor graph))
          nil))))

(defun check-replay-role (graph)
  "Signal UNFINISHED-PEER-OP-ERROR when GRAPH is not being opened as a
peer and has a peer's op to finish.  Before an open applies anything.
The restart APPLY-UNRECORDED goes on as an engine before GH #10115 did.
Not CONTINUE: a handler that finds none here takes the top level's."
  (unless (peer-graph-p graph)
    (let ((id (unfinished-peer-op graph)))
      (when id
        (restart-case (error 'unfinished-peer-op-error
                             :name (graph-name graph) :id id)
          (apply-unrecorded ()
            :report "Apply the op's writes and record nothing of it."
            nil))))))

(defgeneric recover-transactions (graph)
  (:method (graph)
    (let* ((files (recovery-transaction-files graph))
           (newest (car (last files))))
      (when files
        (check-disk-room graph (reduce #'+ files :key #'%file-size)))
      ;; A store that an older engine fed from, too, in whatever role
      ;; it is opened: a later feed would lack the file's transaction
      ;; (GH #10109).
      (when (and files
                 (or (journals-own-feed-p graph) (older-feed-p graph)))
        (log-recovered-transactions graph files))
      (dolist (transaction-file files)
        (%recover-transaction-file graph transaction-file
                                   (eq transaction-file newest))))))

(defclass restore-transaction (recovery-transaction) ()
  (:default-initargs
   :writes nil))

(defmethod %create-node (node graph (transaction recovery-transaction))
  (push (make-instance 'tx-create :node node) (writes transaction)))

(defclass replicated-transaction (recovery-transaction)
  ((graph
    :initarg :graph
    :reader graph))
  (:default-initargs
   :writes nil))

;;; Detach quiescence (GH #170).  A store hands its epoch range to its
;;; system clock and closes durably, so it can move (media swap, cold
;;; storage) and reopen later without colliding with epochs the clock
;;; issued elsewhere meanwhile.  See docs/superpowers/specs/
;;; 2026-08-20-namespaces-design.md.

(define-condition detach-unsupported-graph-error (error)
  ;; v1 scope (GH #170 review, finding I1): DETACH-STORE / SHADOW-STORE /
  ;; SWAP-IN-SHADOW all reopen with OPEN-GRAPH's plain default args, which
  ;; would silently drop a MASTER-GRAPH/SLAVE-GRAPH/PEER-GRAPH's
  ;; replication/peer configuration on the reopened generation.  Threading
  ;; the FULL open-args set (master-p, replication-key, peer-role, etc.)
  ;; through detachment/shadowing is deferred follow-on work -- see the
  ;; review thread on GH #170.
  ((graph :initarg :graph :reader detach-unsupported-graph-error-graph)
   (operation :initarg :operation
              :reader detach-unsupported-graph-error-operation))
  (:report (lambda (c s)
             (format s "~S does not support ~S: it is a ~S, and v1 of ~
detach/shadow covers only plain clocked stores.  Reopening a replicated ~
or peer graph with default OPEN-GRAPH args would silently strip its ~
replication/peer configuration (GH #170)."
                     (graph-name (detach-unsupported-graph-error-graph c))
                     (detach-unsupported-graph-error-operation c)
                     (class-name
                      (class-of (detach-unsupported-graph-error-graph c)))))))

(defun %check-detach-supported (graph operation)
  "Signal DETACH-UNSUPPORTED-GRAPH-ERROR unless GRAPH is a plain clocked
store -- MASTER-GRAPH, SLAVE-GRAPH and PEER-GRAPH are refused by all
three v1 entry points (GH #170, review finding I1)."
  (when (typep graph '(or master-graph slave-graph peer-graph))
    (error 'detach-unsupported-graph-error :graph graph :operation operation)))

(defparameter *quiesce-poll-interval* 0.05
  "Seconds between REAP-SAFE-FLOOR polls in %QUIESCE-TRANSACTION-MANAGER.")

(defun %set-accepting-p (transaction-manager reason)
  "Set ACCEPTING-P while holding TM-LOCK, then READ-PINS-LOCK, in that
fixed order -- the same order every caller of this function uses, and
the order PIN-READ-EPOCH is compatible with because it only ever takes
READ-PINS-LOCK alone (never TM-LOCK), so this can never deadlock against
it.  Grepped every existing site that takes both locks
(CREATE-TRANSACTION: TM-LOCK only; PIN-READ-EPOCH/UNPIN-READ-EPOCH/
MINIMUM-READ-PIN: READ-PINS-LOCK only) and found no path that nests them
in the opposite order.  Holding READ-PINS-LOCK across the SETF is what
makes the flip atomic with PIN-READ-EPOCH's own check-then-register
critical section: once this returns, no pin admitted after it can have
missed seeing REASON (GH #170, fix round 1)."
  (with-transaction-manager-lock (transaction-manager)
    (with-recursive-lock-held ((read-pins-lock transaction-manager))
      (setf (accepting-p transaction-manager) reason))))

(defun %quiesce-transaction-manager (transaction-manager reason timeout)
  "Flip TRANSACTION-MANAGER's ACCEPTING-P to REASON (a keyword) and wait,
in short sleeps, for REAP-SAFE-FLOOR to go NIL -- no active transaction and
no read pin left that could observe a version underneath the coming close.
On TIMEOUT seconds elapsed with no drain: restore ACCEPTING-P to whatever
it was PRIOR to this call (captured before the flip) and signal
DETACH-DRAIN-TIMEOUT -- NOT hardcoded T, which would silently lift an
already-in-force window (e.g. SHADOW-STORE's :READ-ONLY) that this call
did not open and has no business closing (GH #170, review finding C1).
On success return T with ACCEPTING-P left at REASON (GH #170)."
  (let ((prior (accepting-p transaction-manager)))
    (%set-accepting-p transaction-manager reason)
    (let ((deadline (+ (get-internal-real-time)
                       (round (* timeout internal-time-units-per-second)))))
      (loop
        (when (null (reap-safe-floor transaction-manager))
          (return t))
        (when (> (get-internal-real-time) deadline)
          (%set-accepting-p transaction-manager prior)
          (error 'detach-drain-timeout
                 :name (graph-name (graph transaction-manager))
                 :seconds timeout))
        (sleep *quiesce-poll-interval*)))))

(defstruct store-detachment
  "A detached store's handle: everything REATTACH-STORE needs to reopen it
and rejoin its system clock (GH #170)."
  graph-name location store-id lease-start lease-end)

(defun detach-store (graph &key (lease-epochs 1000000) (timeout 60))
  "Quiesce GRAPH (no new transactions or read pins), lease it
LEASE-EPOCHS of its system clock's epoch space, journal the handoff, and
CLOSE-GRAPH it durably.  Returns a STORE-DETACHMENT for REATTACH-STORE.

Refuses a MASTER-GRAPH/SLAVE-GRAPH/PEER-GRAPH with
DETACH-UNSUPPORTED-GRAPH-ERROR -- v1 scope, see that condition's
docstring (GH #170).

Requires (GRAPH-SYSTEM-CLOCK GRAPH) non-NIL: detach without an image
clock has no lease to hand over.  Propagates DETACH-DRAIN-TIMEOUT
unchanged if the quiesce wave cannot drain in TIMEOUT seconds -- GRAPH
is left open and accepting again (GH #170).

Signals DIRTY-MARKER-LEFT-WARNING, and returns the handle, when only the
.dirty marker of the closed store could not be deleted (GH #10009).

Between a successful quiesce and the durable CLOSE-GRAPH, CLOCK-LEASE-
EPOCHS or JOURNAL-APPEND can still fail; that span is wrapped so an
error there restores ACCEPTING-P to its pre-quiesce state (not left
stranded at :DETACHING) before re-signalling (GH #170, review finding
I3)."
  (%check-detach-supported graph 'detach-store)
  (let ((clock (graph-system-clock graph)))
    (unless clock
      (error "DETACH-STORE requires GRAPH to be attached to a system ~
clock (GRAPH-SYSTEM-CLOCK is NIL) -- detach without one has no lease to ~
hand over."))
    (let* ((tm (transaction-manager graph))
           (name (graph-name graph))
           (location (location graph))
           (store-id (store-id graph))
           (prior (accepting-p tm)))
      (%quiesce-transaction-manager tm :detaching timeout)
      (handler-case
          (multiple-value-bind (start end)
              ;; One clock-lock hold over lease+record (GH #184); no TM
              ;; lock is held here, so the manager->clock order holds.
              (with-recursive-lock-held ((system-clock-lock clock))
                (multiple-value-bind (start end)
                    (clock-lease-epochs clock lease-epochs)
                  (journal-append clock :detach :store name
                                  :lease-start start :lease-end end)
                  (values start end)))
            ;; CLOSE-GRAPH's own snapshot scans the graph via WITH-READ-PIN;
            ;; ACCEPTING-P is already :DETACHING, so it needs the one bypass
            ;; above -- see *QUIESCED-STORE-CLOSING-P*'s docstring.
            (let ((*graph* graph)
                  (*quiesced-store-closing-p* t))
              ;; Saved and closed, so the caller gets its handle.
              (handler-case (%close-and-clear-marker graph)
                (dirty-marker-left-error (problem)
                  (warn 'dirty-marker-left-warning
                        :location (dirty-marker-left-location problem)
                        :cause (dirty-marker-left-cause problem)))))
            (make-store-detachment :graph-name name
                                   :location location
                                   :store-id store-id
                                   :lease-start start
                                   :lease-end end))
        (error (c)
          (%set-accepting-p tm prior)
          (error c))))))

(defun reattach-store (detachment &key (buffer-pool-size nil bps-p))
  "Reopen the store DETACHMENT names at its recorded location and rejoin
it to the image clock.  REQUIRES *SYSTEM-CLOCK* to already be bound to
that clock in the caller's dynamic extent -- this function takes no
clock argument (the contract fixes its lambda list), so it reads the
ambient *SYSTEM-CLOCK* the same way MAKE-GRAPH/OPEN-GRAPH's own
:SYSTEM-CLOCK default does.  Passes :SYSTEM-CLOCK NIL to OPEN-GRAPH
itself (to avoid OPEN-GRAPH attaching a second time from its own
default) and then calls ATTACH-TO-SYSTEM-CLOCK explicitly -- which
already refuses active transactions and journals :ATTACH -- rather than
reimplementing either.  Returns the new GRAPH (GH #170)."
  (let* ((open-args (list (store-detachment-graph-name detachment)
                          (namestring (store-detachment-location detachment))
                          :system-clock nil))
        (graph (apply #'open-graph
                      (if bps-p
                          (append open-args
                                 (list :buffer-pool-size buffer-pool-size))
                          open-args))))
    (attach-to-system-clock graph *system-clock*)
    graph))
