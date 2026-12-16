;;;; Linking a claim to its endpoint nodes (GH #369, spec sec.4).
;;;;
;;;; Write-time here; the idempotent sweep (U2, spec sec.5) joins this
;;;; file.  Edges are derived: the (namespace, key) slots are the truth,
;;;; and nothing in this file may fail a claim write except a caller's
;;;; own mismatch (sec.4.2).

(in-package #:graph-db.spacetime)

(defun %binary-claim-p (claim)
  "True when CLAIM's class carries the binary arity's OBJECT-KEY slot."
  (slot-exists-p claim 'object-key))

(defun %identity-slot (class)
  "CLASS's identity key slot symbol (SOURCE-FACETS-IDENTITY :KEY-SLOT)."
  (getf (source-facets-identity (source-contract class)) :key-slot))

(defun %transaction-creates ()
  "Nodes GRAPH-DB::*TRANSACTION* is creating, computed once per claim
write rather than per candidate class per endpoint: a fresh
MAKE-COMMIT-VIEW is O(W) over the whole write set, quadratic over a bulk
transaction (GH #369).  NIL when no transaction is open."
  (let ((tx graph-db::*transaction*))
    (when tx
      (loop for w in (graph-db::writes tx)
            when (typep w 'graph-db::tx-create)
              collect (graph-db::node w)))))

(defun %uncommitted-creates (class slot key creates)
  "Nodes of CLASS in CREATES (see %TRANSACTION-CREATES) whose SLOT is
KEY -- what INDEX-LOOKUP cannot see, because the index is written at
commit apply (spec sec.4.1 'Same-transaction visibility'; the #324
overlay).  An unbound SLOT is 'no key', not a candidate."
  (loop for n in creates
        when (and (typep n class)
                  (slot-boundp n slot)
                  (let ((v (slot-value n slot)))
                    (and (stringp v) (string= v key))))
          collect n))

(defun %same-store-candidates (graph namespace key creates)
  "Distinct nodes in GRAPH that are registered sources of NAMESPACE with
identity key KEY: index hits unioned with CREATES, the open
transaction's own creates.  NIL, never a signal, for an unknown
namespace or a class with no index in GRAPH (spec sec.4.1 steps 1-2).
Reads *NAMESPACE-SOURCES* directly: an unregistered namespace is the
common case and must not cost a condition per write (GH #369)."
  (let ((hits '()))
    (dolist (class (gethash namespace *namespace-sources*))
      (let ((slot (%identity-slot class)))
        (dolist (n (handler-case
                       (graph-db:index-lookup graph class (list slot) key)
                     (graph-db:query-precondition-error () nil)))
          (push n hits))
        (dolist (n (%uncommitted-creates class slot key creates))
          (push n hits))))
    (remove-duplicates hits :key #'graph-db:id :test #'equalp)))

(defun source-node (graph namespace key)
  "The one live record in GRAPH that is a registered source of NAMESPACE
with identity key KEY, or NIL when none or deleted.  Returns (VALUES
NIL :AMBIGUOUS) when more than one live candidate matches.  Usable
inside or outside a transaction, same store only; never signals for
what it cannot find.  RESOLVE-ENDPOINT is the cross-store reader and
refuses a transaction."
  ;; GH #647: filter %TRANSACTION-CREATES to GRAPH so another store's
  ;; open transaction cannot leak into GRAPH.
  (let* ((creates (remove-if-not (lambda (n)
                                   (eq (graph-db::node-graph n) graph))
                                 (%transaction-creates)))
         (cands (remove-if #'graph-db:deleted-p
                           (%same-store-candidates
                            graph namespace key creates))))
    (cond ((null cands) nil)
          ((cdr cands) (values nil :ambiguous))
          (t (first cands)))))

(defun %verify-endpoint-node (node namespace key)
  "Signal ENDPOINT-MISMATCH unless NODE is a registered source of
NAMESPACE whose identity key is KEY (spec sec.4.2 step 1).  An
UNRESOLVED-NODE marker is never a source, so it is refused too; an
unbound identity slot is a :KEY mismatch, not an error.  Reads
*NAMESPACE-SOURCES* directly -- see %SAME-STORE-CANDIDATES."
  (let* ((classes (gethash namespace *namespace-sources*))
         (class (find-if (lambda (c) (typep node c)) classes)))
    (unless class
      (error 'endpoint-mismatch :node node :namespace namespace :key key
                                :reason :not-a-source))
    (let ((slot (%identity-slot class)))
      (unless (and (slot-boundp node slot)
                   (let ((v (slot-value node slot)))
                     (and (stringp v) (string= v key))))
        (error 'endpoint-mismatch :node node :namespace namespace
                                  :key key :reason :key)))
    node))

(defun %single-same-store-candidate (claim graph namespace key creates)
  "The one same-store source of NAMESPACE with identity KEY, or NIL for
zero.  Several candidates is ambiguous: warns ENDPOINT-LINK-SKIPPED (a
WARNING, so it still reaches the caller though the write never fails)
and returns NIL (spec sec.4.1 step 3)."
  (let ((cands (%same-store-candidates graph namespace key creates)))
    (cond ((null cands) nil)
          ((cdr cands)
           (warn 'endpoint-link-skipped
                 :claim claim :namespace namespace :key key
                 :classes (remove-duplicates
                           (mapcar (lambda (n) (class-name (class-of n)))
                                   cands)))
           nil)
          (t (first cands)))))

(defun %link-endpoint (claim graph ctor namespace key given creates)
  "Never fail the claim write for a link failure: log and return NIL
(GH #161, #369)."
  (let ((target (when given (%verify-endpoint-node given namespace key))))
    (handler-case
        (let ((node (or target
                         (%single-same-store-candidate
                          claim graph namespace key creates))))
          (when node
            (funcall ctor :from claim :to (graph-db:id node) :graph graph)))
      (error (c)
        (log:warn "GH #369: endpoint (~S ~S) of claim ~A not linked: ~A"
                  namespace key (graph-db:id claim) c)
        nil))))

(defun %link-producer (claim graph given creates)
  "Verify GIVEN or link the producer record in GRAPH (GH #646, spec 4.3)."
  (when (or given *link-claims-at-write*)
    (let (namespace name verifying)
      (handler-case
          (progn
            (multiple-value-setq (namespace name)
              (%producer-record-designator (claim-producer claim)))
            (when namespace
              (when given
                (setf verifying t)
                (%verify-endpoint-node given namespace name)
                (setf verifying nil))
              (when *link-claims-at-write*
                (let ((node (or given
                                (%single-same-store-candidate
                                 claim graph namespace name creates))))
                  (when (and node
                             (eq (graph-db::node-graph node) graph)
                             (%live-producer-record-p (graph-db:id node)
                                                      graph))
                    (make-producer-of :from claim :to node :graph graph))))))
        (error (c)
          (when (and verifying (typep c 'endpoint-mismatch))
            (error c))
          (log:warn "GH #646: producer (~S ~S) of claim ~A not linked: ~A"
                    namespace name (graph-db:id claim) c)
          nil)))))

(defun %verify-given-endpoints (claim subject-node object-node)
  "Verify the endpoint nodes the caller gave, creating no edge: the
*LINK-CLAIMS-AT-WRITE* NIL path, where the switch defers the edge but
not the check (GH #372).  Returns CLAIM; ENDPOINT-MISMATCH is the
caller's error either way."
  (when subject-node
    (%verify-endpoint-node subject-node (claim-subject-namespace claim)
                           (claim-subject-key claim)))
  (when (and object-node (%binary-claim-p claim))
    (%verify-endpoint-node object-node (claim-object-namespace claim)
                           (claim-object-key claim)))
  claim)

(defun %link-claim-at-write (claim &key subject-node object-node
                                        producer-node (producer-links t)
                                        verify-only)
  "Link CLAIM's endpoints in its own store, inside the caller's open
transaction (spec sec.4.1-4.2).  Returns CLAIM.  Never signals an ERROR
for the derived edge; ENDPOINT-MISMATCH is the caller's, not the edge's.
VERIFY-ONLY (write-time linking switched off) checks the given nodes --
pure: no candidate search, no transaction, no edge."
  (when verify-only
    (%verify-given-endpoints claim subject-node object-node)
    (when (and producer-links producer-node)
      (let ((*link-claims-at-write* nil))
        (%link-producer claim nil producer-node nil)))
    (return-from %link-claim-at-write claim))
  ;; NODE-GRAPH is internal to GRAPH-DB (not exported); GRAPH-DB::* is
  ;; the house idiom used elsewhere in this file for such symbols.
  (let ((graph (graph-db::node-graph claim))
        (creates (%transaction-creates)))
    (%link-endpoint claim graph #'make-subject-of
                    (claim-subject-namespace claim)
                    (claim-subject-key claim) subject-node creates)
    (when (%binary-claim-p claim)
      (%link-endpoint claim graph #'make-object-of
                      (claim-object-namespace claim)
                      (claim-object-key claim) object-node creates))
    (when producer-links
      (%link-producer claim graph producer-node creates))
    claim))

(defun %strip-endpoint-node-args (args)
  "ARGS without the caller's :SUBJECT-NODE, :OBJECT-NODE and :PRODUCER-NODE."
  (let ((copy (copy-list args)))
    (remf copy :subject-node)
    (remf copy :object-node)
    (remf copy :producer-node)
    copy))

;;; ---------------------------------------------------------------------------
;;; The sweep (GH #372, spec sec.5): read under a snapshot, resolve
;;; through RESOLVE-ENDPOINT (which may cross stores and refuses a
;;; write transaction), then one short write transaction.  Never prunes,
;;; never signals: the counts are the report.
;;; ---------------------------------------------------------------------------

(defun %family-parents-in (graph family)
  "The families to sweep in GRAPH: FAMILY's alone
(UNKNOWN-CLAIM-FAMILY if unregistered), else every registered family
GRAPH's schema carries -- a type defined but never written costs one
empty MAP-VERTICES.  CLAIM-FAMILYs, not parent names: with :LINKS the
parent is a mix-in, and the sweep scans the family's vertex types (GH
#630)."
  (if family
      (let ((fam (claim-family family)))
        (when (claim-family-in-store-p fam graph)
          (list fam)))
      (let ((families '()))
        (maphash (lambda (parent fam)
                   (declare (ignore parent))
                   (when (claim-family-in-store-p fam graph)
                     (push fam families)))
                 *claim-families*)
        families)))

(defun %sweep-producer-id (graph producer namespace name memo)
  "ID of the sole live producer record in GRAPH, memoizing misses too (#646)."
  (multiple-value-bind (id found) (gethash producer memo)
    (if found
        id
        (let ((nodes (remove-if #'graph-db:deleted-p
                                (%same-store-candidates
                                 graph namespace name nil))))
          (setf (gethash producer memo)
                (when (and nodes (null (rest nodes)))
                  (graph-db:id (first nodes))))))))

(defun %linked-producer-p (claim graph)
  ;; A link claim's own ends may be in another store.
  (some (lambda (edge)
          (and (not (graph-db:deleted-p edge))
               (%live-producer-record-p (graph-db:to edge) graph)))
        (graph-db:outgoing-edges claim :graph graph :edge-type 'producer-of
                                 :include-deleted-p t)))

(defun %missing-endpoints (claim graph &key producer-links producer-memo)
  "Return (CTOR TYPE NAMESPACE KEY) entries for missing subject and
object edges, and (CTOR PRODUCER-OF :RESOLVED NODE-ID) for a missing
producer edge whose record exists in GRAPH."
  (let ((out '()))
    (unless (typep claim 'graph-db:edge)
      (unless (%linked-edge claim graph 'subject-of)
        (push (list #'make-subject-of 'subject-of
                    (claim-subject-namespace claim) (claim-subject-key claim))
              out))
      (when (and (%binary-claim-p claim)
                 (null (%linked-edge claim graph 'object-of)))
        (push (list #'make-object-of 'object-of
                    (claim-object-namespace claim) (claim-object-key claim))
              out)))
    (when producer-links
      (let ((producer (claim-producer claim)))
        (multiple-value-bind (namespace name)
            (%producer-record-designator producer)
          (when (and namespace (not (%linked-producer-p claim graph)))
            (let ((id (%sweep-producer-id graph producer namespace name
                                          producer-memo)))
              (when id
                (push (list #'make-producer-of 'producer-of :resolved id)
                      out)))))))
    (nreverse out)))

(defun %sweep-collect (graph parents since limit)
  "Claims of PARENTS in GRAPH with a missing edge, at or above commit
epoch SINCE, at most LIMIT of them: (VALUES ((CLAIM-ID . MISSING)...)
MORE-P).  MORE-P means a further such claim exists; the scan then STOPS
there, so LIMIT bounds the scan as well as the work (GH #372).  Runs
inside the caller's read snapshot: the slots are read here, and only
ids escape the pin."
  (let ((work '()) (n 0) (more nil)
        (memo (make-hash-table :test 'equal)))
    (block scan
      (dolist (parent parents)
        (let ((producer-links (claim-family-producer-links parent)))
          (flet ((visit (c)
                   ;; No epoch = written before #347 or not yet committed:
                   ;; :SINCE cannot place it, so the window excludes it.
                   (when (or (null since)
                             (let ((epoch (claim-commit-epoch c)))
                               (and epoch (>= epoch since))))
                     (let ((missing (%missing-endpoints
                                     c graph :producer-links producer-links
                                     :producer-memo memo)))
                       (when missing
                         (when (and limit (>= n limit))
                           (setf more t)
                           (return-from scan))
                         (push (cons (graph-db:id c) missing) work)
                         (incf n))))))
            (if producer-links
                (map-claims #'visit graph parent)
                (graph-db:map-vertices
                 #'visit graph :include-vertex-types
                 (claim-family-vertex-types parent)))))))
    (values (nreverse work) more)))

(defun %sweep-resolution (namespace key seen)
  "RESOLVE-ENDPOINT for (NAMESPACE KEY), memoised in SEEN for the call:
a node id, :NONE, :AMBIGUOUS, or :SKIP for a namespace the call must
abandon (GH #372).  One resolution per endpoint value, however many
claims name it."
  (let ((cell (cons namespace key)))
    (multiple-value-bind (hit found) (gethash cell seen)
      (if found
          hit
          (setf (gethash cell seen)
                (handler-case
                    (let ((node (resolve-endpoint namespace key)))
                      (if node (graph-db:id node) :none))
                  ((or unknown-namespace unopened-source-graph) () :skip)
                  (ambiguous-endpoint () :ambiguous)))))))

(defun %sweep-resolve (work)
  "Resolve every missing endpoint in WORK: (VALUES PLAN UNRESOLVED
AMBIGUOUS SKIPPED), PLAN a list of (CLAIM-ID CTOR TYPE NODE-ID).  A
namespace that signals UNKNOWN-NAMESPACE or UNOPENED-SOURCE-GRAPH is
skipped for the rest of the call (spec sec.5 step 1).  The counts are
per ENDPOINT; the resolutions behind them are memoised per
(NAMESPACE . KEY)."
  (let ((plan '()) (unresolved 0) (ambiguous 0) (skipped '())
        (seen (make-hash-table :test 'equal)))
    (dolist (entry work)
      (destructuring-bind (claim-id . missing) entry
        (dolist (m missing)
          (destructuring-bind (ctor type namespace key) m
            (cond
              ((eq type 'producer-of)
               (push (list claim-id ctor type key) plan))
              ((not (member namespace skipped))
               (let ((hit (%sweep-resolution namespace key seen)))
                 (case hit
                   (:none (incf unresolved))
                   (:ambiguous (incf ambiguous))
                   (:skip (push namespace skipped))
                   (t (push (list claim-id ctor type hit) plan))))))))))
    (values (nreverse plan) unresolved ambiguous (nreverse skipped))))

(defun %sweep-write (graph plan)
  "Create PLAN's edges in one transaction on GRAPH; the number committed.
Each claim is re-checked as still present, not deleted and still
unlinked for that edge type, which is what makes SEQUENTIAL sweeps
idempotent; concurrent ones cannot happen, because LINK-CLAIM-ENDPOINTS
holds the graph's sweep lock.  A construction failure is logged, never
signalled."
  (if (null plan)
      0
      (handler-case
          (graph-db:with-transaction (:graph graph)
            ;; Counted INSIDE the body: a VALIDATION-CONFLICT retry
            ;; re-runs it, and an outer counter would double (GH #372).
            (let ((n 0))
              (dolist (step plan)
                (destructuring-bind (claim-id ctor type node-id) step
                  (let ((c (graph-db:lookup-edge-end claim-id :graph graph)))
                    (when (and c
                               (not (graph-db:deleted-p c))
                               (if (eq type 'producer-of)
                                   (and (%live-producer-record-p node-id graph)
                                        (not (%linked-producer-p c graph)))
                                   (null (%linked-edge c graph type))))
                      (funcall ctor :from claim-id :to node-id :graph graph)
                      (incf n)))))
              n))
        (error (c)
          (log:warn "GH #372: sweep on ~A wrote nothing: ~A"
                    (graph-db:graph-name graph) c)
          0))))

(defvar *sweep-locks* (make-hash-table :test 'eq)
  "GRAPH -> lock: one LINK-CLAIM-ENDPOINTS per graph at a time (GH #372).")
(defvar *sweep-locks-lock* (bt:make-lock "claim sweep locks"))

(defun %sweep-lock (graph)
  "GRAPH's sweep lock, made on first use.  Serializing the sweep is what
keeps two of them from both passing the write phase's re-check and
creating the same edge twice: the re-check reads nothing when it finds
nothing, so OCC cannot validate it (GH #372)."
  (bt:with-lock-held (*sweep-locks-lock*)
    (or (gethash graph *sweep-locks*)
        (setf (gethash graph *sweep-locks*)
              (bt:make-lock (format nil "claim sweep ~A"
                                    (graph-db:graph-name graph)))))))

(defun link-claim-endpoints (graph &key family since limit)
  "Link every claim in GRAPH whose endpoint now resolves: the idempotent
sweep and backfill (GH #372, spec sec.5).  (VALUES LINKED UNRESOLVED
AMBIGUOUS SKIPPED-NAMESPACES MORE-P): edges committed; endpoints with no
node; endpoints with several; namespaces skipped for the whole call
(unregistered, or a source store not open); whether a claim with a
missing edge exists beyond this call's window.  The sweep also links
a claim to its producer record in GRAPH.  A producer without a single
live record contributes nothing to the counts or the window (#646).

FAMILY is one parent class name (default: every family defined in
GRAPH's schema); an unregistered one signals UNKNOWN-CLAIM-FAMILY, the
sweep's only caller-error signal.  SINCE is a commit epoch
(CLAIM-COMMIT-EPOCH): only claims at or above it are visited, so a
regeneration's writes can be swept alone.  LIMIT bounds both the work
and the scan: collection stops at the first claim with a missing edge
past the window.

MORE-P is NOT 'progress remains'.  A window of permanently unresolvable
claims -- an unregistered namespace, a key nobody holds -- returns
LINKED 0 with MORE-P T for ever, because each call re-collects them.
Loop (LOOP WHILE (AND MORE-P (PLUSP LINKED))) and stop when LINKED is
0: widen :LIMIT, fix the sources, or use :SINCE.  A large backfill wants
:LIMIT (a few thousand) so each write transaction stays short.

Never prunes -- ACTIVE-EDGE-P hides a dead endpoint's edge and
COMPACT-EDGES reclaims it -- and never signals for what it could not do.
A source deleted and re-created under the same key gains a FRESH edge at
the next sweep; the superseded one stays hidden until COMPACT-EDGES, so
run that after a source regeneration.

Sweeps on one graph are serialized by a lock; the write phase's
re-check makes SEQUENTIAL sweeps idempotent.  A write-time link cannot
race the sweep on the same claim because write-time linking runs only
when the claim is created and the sweep visits committed claims.

Trap: must not be called inside a read-write transaction
(RESOLUTION-IN-TRANSACTION); run it between transactions."
  (bt:with-lock-held ((%sweep-lock graph))
    (let ((parents (%family-parents-in graph family)))
      (if (null parents)
          (values 0 0 0 '() nil)
          (multiple-value-bind (work more)
              (graph-db:with-read-snapshot (graph)
                (%sweep-collect graph parents since limit))
            (multiple-value-bind (plan unresolved ambiguous skipped)
                (graph-db:with-read-snapshot (graph)
                  (%sweep-resolve work))
              (values (%sweep-write graph plan)
                      unresolved ambiguous skipped more)))))))
