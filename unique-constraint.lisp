(in-package :graph-db)

;;;; Unique constraints (:UNIQUE slot option) -- issue #6.
;;;; See docs/unique-constraint-design.md for the full design.
;;;;
;;;; A :UNIQUE slot is backed by a per-(owner-class, slot) index mapping a canonical
;;;; key -> node-id.  Enforcement is a COMMIT-BOUNDARY constraint, split across the
;;;; durability line inside %COMMIT's single transaction-manager lock:
;;;;
;;;;   * CHECK  -- VALIDATE-UNIQUE-CONSTRAINTS, a lookup run right after VALIDATE and
;;;;               before FINALIZE-TX-PERSISTENCE.  Pre-durability, so a hit aborts
;;;;               cleanly (nothing is journaled).  This is the enforcement.
;;;;   * MAINTAIN -- APPLY-TX-WRITES-TO-UNIQUE-INDEXES, run in APPLY-TRANSACTION
;;;;               alongside the view/spatial passes.  Post-durability, so it is
;;;;               derived from the journal and crash-consistent, like the other
;;;;               indexes.
;;;;
;;;; Both run under the same manager lock, so check+insert is atomic across commits
;;;; -- no phantom, and OCC's id-based read/write sets (which cannot see two
;;;; different-id nodes claiming the same value) are not relied on.  This is why a
;;;; *view* cannot enforce uniqueness (view maintenance is post-durability); #6
;;;; sidesteps #7 by checking earlier in the pipeline.
;;;;
;;;; v1: the index is in-RAM and rebuilt on open (REBUILD-UNIQUE-INDEXES).
;;;; Persistence is the immediate follow-up -- it removes the open-time scan and,
;;;; on a lazy memory-graph, the materialization that scan forces.
;;;;
;;;; DEF-UNIQUE (below %UNIQUE-INDEX-FOR) extends this to MULTI-SLOT tuples --
;;;; a parallel declarative macro, not a flag on DEF-INDEX, since ordinary
;;;; indexes and unique constraints want OPPOSITE null behaviour (GH #107).

;; %NORMALIZE-SLOTS / %RESOLVE-INDEX-CANONICALIZERS are defined in index.lisp,
;; which loads AFTER this file (its own :DEPENDS-ON "unique-constraint" is
;; build-order bookkeeping only -- index.lisp calls nothing here).  Forward-
;; declared so DEF-UNIQUE's tuple-key/canonicalizer machinery below compiles
;; without a forward-reference warning, the same convention GRAPH.LISP /
;; TRANSACTIONS.LISP / MEMORY-GRAPH.LISP already use for functions this file
;; defines (GH #107).
(declaim (ftype (function (t) t) %normalize-slots)
         (ftype (function (t t) t) %resolve-index-canonicalizers)
         ;; The shared declaration-identity rule lives with the index registry
         ;; so both registries key alike (GH #139, #140).
         (ftype (function (t t t) t) %spec-identity))

(define-condition unique-constraint-violation (constraint-violation)
  ((class-name :initarg :class-name :reader ucv-class-name)
   (slot-name  :initarg :slot-name  :reader ucv-slot-name)
   (value      :initarg :value      :reader ucv-value)
   (existing-id :initarg :existing-id :reader ucv-existing-id))
  (:report (lambda (c s)
             (format s "Unique constraint on ~S.~S violated: value ~S is already held by node ~A."
                     (ucv-class-name c) (ucv-slot-name c) (ucv-value c)
                     (string-id (ucv-existing-id c))))))

(defmethod peer-refusal-text ((c unique-constraint-violation))
  ;; Not the holder: it may be outside the device's scope (GH #584).
  (format nil "Unique constraint on ~S.~S violated: value ~S is already ~
held by another node." (ucv-class-name c) (ucv-slot-name c) (ucv-value c)))

;;; ---------------------------------------------------------------------------
;;; Spec resolution: :UNIQUE <spec> -> CANONICALIZER
;;; ---------------------------------------------------------------------------

(defun %equalp-form (x)
  "The canonicalizer of :UNIQUE EQUALP: two values that are EQUALP have
forms that are KEY-EQUAL.  Strings and characters lose their case, in
lists and vectors too; numbers and the rest are themselves (GH #653)."
  (typecase x
    (string (string-downcase x))
    (character (char-downcase x))
    (cons (cons (%equalp-form (car x)) (%equalp-form (cdr x))))
    (vector (cons '%equalp-vector (map 'list #'%equalp-form x)))
    (t x)))

;; NOTINLINE: a test counts the calls by swapping it (CLAUDE.md traps).
(declaim (notinline %resolve-unique-canonicalizer))
(defun %resolve-unique-canonicalizer (spec)
  "The canonicalizer a :UNIQUE SPEC names, a 1-arg function applied to the
slot value before keying, or NIL for identity: T / EQUAL -> NIL; EQUALP ->
%EQUALP-FORM; a symbol / #'fn / lambda form -> that function."
  (cond
    ((or (eq spec t) (eq spec 'equal))            nil)
    ((eq spec 'equalp)                            #'%equalp-form)
    ((functionp spec)                             spec)
    ((and (consp spec) (eq (car spec) 'function)) (fdefinition (cadr spec)))
    ((and (consp spec) (eq (car spec) 'lambda))   (coerce spec 'function))
    ((symbolp spec)                               (fdefinition spec))
    (t (error "Invalid :UNIQUE spec ~S" spec))))

(defun %unfolded-equalp-p (slot spec)
  "True of a stored index of a :UNIQUE EQUALP SLOT from before GH #653: its
keys are not folded, so an open builds it again.  Since then the stored
SPEC is %EQUALP-FORM (%MAKE-UIX)."
  (and slot (symbolp slot) (eq spec 'equalp)))

;;; ---------------------------------------------------------------------------
;;; Per-class descriptors (MOP introspection)
;;; ---------------------------------------------------------------------------

(defun %unique-slot-owner-name (class slot-name)
  "The most-general node-class in CLASS's precedence list that declares SLOT-NAME as
a :UNIQUE direct slot -- the cross-subtype index owner (so a :UNIQUE slot on a parent
enforces across its subclasses through one shared index)."
  (let ((owner (loop for c in (reverse (class-precedence-list class))
                     when (and (typep c 'node-class)
                               (find-if (lambda (ds)
                                          (and (eq (slot-definition-name ds) slot-name)
                                               (unique-spec ds)))
                                        (class-direct-slots c)))
                     return c)))
    (class-name (or owner class))))

(defun class-unique-slots (class)
  "List of (SLOT-NAME OWNER-NAME SPEC SCOPE) for CLASS's :UNIQUE effective slots.
NIL for a class with none (the common case).  SPEC is the raw :UNIQUE value; the
canonicalizer is resolved lazily when the index is created."
  (when (class-finalized-p class)
    (loop for s in (class-slots class)
          for spec = (unique-spec s)
          when spec
          collect (list (slot-definition-name s)
                        (%unique-slot-owner-name class (slot-definition-name s))
                        spec (unique-scope s)))))

;;; ---------------------------------------------------------------------------
;;; The index + the graph's registry
;;; ---------------------------------------------------------------------------

(defstruct (unique-index (:constructor %make-unique-index))
  owner-name slot-name spec canonicalizer scope
  ;; SLOT-NAMES / CANONICALIZERS are the DEF-UNIQUE (multi-slot) equivalent of
  ;; SLOT-NAME / CANONICALIZER above -- populated instead of, never alongside,
  ;; the singular pair, mirroring SLOT-INDEX (index.lisp, Task 3).  Which pair
  ;; is set tells %UNIQUE-KEY vs %UNIQUE-TUPLE-KEY which one built this UIX
  ;; (GH #107).
  slot-names canonicalizers
  ;; Backing store -- exactly one is set.  TABLE: an in-RAM hash (memory backend;
  ;; persisted via the #50 checkpoint image).  SKIP-LIST: a persistent heap skip-list
  ;; keyed by the composite (canonical-key id) via REDUCE-COMP-LESSP, like a view (on-
  ;; disk backend; durable + incremental via mmap, address saved in a sidecar).
  ;; A multi-slot key is a flat list (v1 ... vn [origin-token]);
  ;; REDUCE-COMP-LESSP/REDUCE-EQUAL already order/compare nested-list keys
  ;; lexicographically via LESS-THAN's LIST method (utilities.lisp) -- proven
  ;; by the existing :ORIGIN-scoped single-slot key, itself a 2-list -- so no
  ;; new comparator is needed here.
  table skip-list)

(defun %make-uix (descriptor &rest store)
  "The UNIQUE-INDEX of DESCRIPTOR = (slot owner spec scope), its SPEC
resolved; a list for SLOT makes the multi-slot form.  STORE is :TABLE or
:SKIP-LIST and its value; without one the index holds nothing."
  (destructuring-bind (slot owner spec scope) descriptor
    (if (listp slot)
        (apply #'%make-unique-index
               :owner-name owner :slot-names slot :spec spec :scope scope
               :canonicalizers (%resolve-index-canonicalizers
                                spec (length slot))
               store)
        (apply #'%make-unique-index
               :owner-name owner :slot-name slot :scope scope
               ;; Stored so, which tells it from an index whose keys
               ;; EQUALP did not fold (%UNFOLDED-EQUALP-P).
               :spec (if (eq spec 'equalp) '%equalp-form spec)
               :canonicalizer (%resolve-unique-canonicalizer spec)
               store))))

;;; Backend-agnostic operations over the backing store (K = canonical key).
(defun make-unique-skip-list (graph)
  "The persistent ordered-map backing an on-disk unique index -- a view-style
composite (canonical-key id) map under REDUCE-COMP-LESSP.  Follows *INDEX-BACKEND*
(skip list or B+ tree); the chosen backend is persisted per index in the sidecar so
REOPEN uses the right opener (see SAVE/RESTORE-UNIQUE-INDEX-ROOTS)."
  (make-view-skip-list graph (make-view :sort-order :lessp)))

(defun %open-unique-skip-list (graph address &optional (backend :skip-list))
  "Reopen the unique index at ADDRESS with BACKEND's opener (same composite-key
codec as a view; REDUCE-COMP-LESSP order)."
  (open-heap-index backend :address address :heap (indexes graph)
                   :comparison 'reduce-comp-lessp))

(defun uix-lookup (uix key)
  "The id currently holding canonical KEY in UIX, or NIL.  A memory
graph's table is keyed by KEY-HASH-FORM: two keys equal in value are one
(GH #577).  A UIX with no store holds nothing (GH #416)."
  (let ((tbl (unique-index-table uix)) (sl (unique-index-skip-list uix)))
    (cond (tbl (gethash (key-hash-form key) tbl))
          (sl (let* ((cur (make-range-cursor sl (list key +null-key+)
                                             (list key +max-key+)))
                     (node (cursor-next cur)))
                (when node (second (%sn-key node))))))))

(defun uix-put (uix key id)
  "Claim canonical KEY for node ID."
  (let ((tbl (unique-index-table uix)))
    (if tbl
        (setf (gethash (key-hash-form key) tbl) id)
        ;; The id lives in the composite key's second slot (read back by UIX-LOOKUP);
        ;; the skip-list VALUE is unused -- store NIL, not the raw id byte array (which
        ;; SERIALIZE cannot round-trip).
        (add-to-skip-list (unique-index-skip-list uix) (list key id) nil))))

(defun uix-remove (uix key id)
  "Release node ID's claim on canonical KEY (only)."
  (let ((tbl (unique-index-table uix)))
    (if tbl
        (let ((form (key-hash-form key)))
          (when (equalp (gethash form tbl) id)
            (remhash form tbl)))
        ;; the composite (key id) is specific to this node -- removes only its entry
        (remove-from-skip-list (unique-index-skip-list uix) (list key id)))))

(defun %uix-place (uix)
  (list :unique-index (unique-index-owner-name uix)
        (or (unique-index-slot-names uix) (unique-index-slot-name uix))))

(defun %uix-step (function uix key id)
  "UIX-PUT or UIX-REMOVE, FUNCTION, now or in the plan that is being made,
which refuses a key that UIX cannot hold.  A memory graph's table takes any."
  (when (and (planning-p) (null (unique-index-table uix)))
    (if (eq function 'uix-put)
        (check-index-entry (unique-index-skip-list uix) (list key id) nil
                           (%uix-place uix))
        (check-entry-order key (%uix-place uix))))
  (plan-or-do function uix key id))

(defun uix-count (uix)
  "Number of live entries in UIX (backend-agnostic)."
  (let ((tbl (unique-index-table uix)))
    (if tbl
        (hash-table-count tbl)
        (let ((cur (make-cursor (unique-index-skip-list uix))) (n 0))
          (loop for node = (cursor-next cur) while node do (incf n))
          n))))

(defvar *peer-apply-origin* nil
  "Bound during device pull-apply (APPLY-PEER-CREATE-WRITES / APPLY-PEER-AUTHORED-OP)
to the incoming op's origin, so a node created off the %COMMIT path still records the
authoring origin for its :ORIGIN partition (#6).")

(defun %current-authoring-origin (graph)
  "The origin to attribute a node CREATED in the current apply context to: the
re-homed op's original author (hub), the pulled op's origin (device), else this
graph's own origin (a local authored commit)."
  (or (and (boundp '*peer-rehome-op*) *peer-rehome-op* (second *peer-rehome-op*))
      *peer-apply-origin*
      (ignore-errors (origin-id graph))
      :graph))

(defun %node-origin (node graph)
  "The origin an :ORIGIN-scoped unique value partitions by: the node's FIXED creation
origin if recorded (a peer graph's NODE-ORIGINS store), else the current authoring
context (a node being created now).  A non-peer graph has no store and a single
origin, so :ORIGIN collapses to :LOCAL there."
  (or (and (node-origins graph) (get-node-origin graph (id node)))
      (%current-authoring-origin graph)))

(defun %origin-token (origin)
  "A comparable, content-equal token for ORIGIN inside a composite unique key.  A
16-byte id array has no LESS-THAN/EQUAL content semantics (both are identity-ish on
raw ub8 vectors), so render it as its hex string; a keyword passes through."
  (if (typep origin '(array (unsigned-byte 8) (*)))
      (peer-id->hex origin)
      origin))

(defun %unique-key (uix value node graph)
  "The canonical key VALUE maps to in UIX (canonicalizer + scope applied), or NIL for
a NULL/unbound value (which is exempt from the constraint, SQL-style)."
  (when value
    (let ((k (let ((c (unique-index-canonicalizer uix)))
               (if c (funcall c value) value))))
      (if (eq (unique-index-scope uix) :origin)
          (list (%origin-token (%node-origin node graph)) k)
          k))))

(defun %unique-index-for (graph descriptor)
  "Get-or-create the (empty) UNIQUE-INDEX for DESCRIPTOR = (slot owner spec scope),
keyed by (owner . slot) in GRAPH's registry.  Resolves the canonicalizer
from SPEC on creation.  Trap: only for an open or an apply.  A reader
holds no lock, and would replace the index a commit had just claimed in:
%UNIQUE-INDEX-TO-CONSULT is its call (GH #650)."
  (destructuring-bind (slot-name owner-name &rest more) descriptor
    (declare (ignore more))
    (let* ((reg (or (unique-indexes graph)
                    (setf (unique-indexes graph) (%make-uix-registry-table))))
           (key (cons owner-name slot-name)))
      (or (gethash key reg)
          (let ((uix (%make-uix descriptor)))
            ;; On-disk (a heap is present) -> a persistent skip-list;
            ;; memory -> a hash.
            (if (indexes graph)
                (setf (unique-index-skip-list uix)
                      (make-unique-skip-list graph))
                (setf (unique-index-table uix) (%make-uix-registry-table)))
            (values (setf (gethash key reg) uix) t))))))

(defun %unique-index-to-consult (graph descriptor)
  "The UNIQUE-INDEX for DESCRIPTOR, of either form.  When none is built,
one with no store: nothing committed holds a key in it, and a
transaction's own writes can still be compared under it (GH #416).  Never
registers one (GH #650)."
  (let ((reg (unique-indexes graph)))
    (or (and reg (gethash (cons (second descriptor) (first descriptor)) reg))
        (%make-uix descriptor))))

(defun %unique-index-for-write (graph descriptor)
  "%UNIQUE-INDEX-FOR on the commit path: an index a first write creates
is in the root sidecar at once, as %SLOT-INDEX-FOR-WRITE's (GH #520)."
  (multiple-value-bind (uix created-p) (%unique-index-for graph descriptor)
    (when created-p (save-unique-index-roots graph))
    uix))

;;; ---------------------------------------------------------------------------
;;; DEF-UNIQUE: a class-level, MULTI-SLOT uniqueness constraint (GH #107).
;;;
;;; A PARALLEL macro to the (slot :UNIQUE t) option above, not a DEF-INDEX
;;; flag: ordinary indexes and unique constraints want OPPOSITE null
;;; behaviour.  DEF-INDEX stores +NULL-COMPONENT+ so a row with a null
;;; component stays findable by prefix scan; a DEF-UNIQUE tuple containing
;;; ANY null component is EXEMPT from the constraint entirely (SQL "unknown
;;; never equals unknown"), matching the single-slot :UNIQUE rule above.  Two
;;; records sharing their populated components but both null elsewhere do
;;; NOT collide -- intended: the record this exists to serve has an optional
;;; component, so identity tuples routinely carry a null in normal
;;; operation.  A flag on DEF-INDEX would silently switch the null semantics
;;; a reader would reasonably assume were unchanged; keeping the macros
;;; separate keeps that visible.
;;;
;;; Shares the UNIQUE-INDEX struct, the UNIQUE-INDEXES registry (keyed by
;;; (owner . slot-names) -- a list never collides with a bare-symbol
;;; single-slot key under EQUAL), MAKE-UNIQUE-SKIP-LIST/REDUCE-COMP-LESSP
;;; ordering, and the on-disk sidecar with the single-slot path, so
;;; persistence, reopen, and the commit-boundary enforcement point are one
;;; mechanism, not two.
;;; ---------------------------------------------------------------------------

(defvar *schema-unique-metadata* (make-hash-table)
  "graph-name (symbol) -> list of UNIQUE-TUPLE-SPECs (newest first): the
declarative DEF-UNIQUE registry, mirroring *SCHEMA-INDEX-METADATA*
(index.lisp).")

(defstruct (unique-tuple-spec (:constructor make-unique-tuple-spec))
  owner-name slot-names graph-name canonicalize scope name)

(defun unique-tuple-spec-identity (spec)
  "See %SPEC-IDENTITY (index.lisp).  The two registries share ONE identity rule
on purpose -- GH #140: \"the two registries want one mechanism, not two\"."
  (%spec-identity (unique-tuple-spec-owner-name spec)
                  (unique-tuple-spec-slot-names spec)
                  (unique-tuple-spec-name spec)))

(defun register-unique-tuple-spec (spec)
  "Phase 1: record SPEC, REPLACING any spec of the same identity in place.
Replacing rather than pushing is what stops the table growing one entry per
evaluation (GH #139)."
  (let* ((g (unique-tuple-spec-graph-name spec))
         (id (unique-tuple-spec-identity spec))
         (existing (gethash g *schema-unique-metadata*))
         (hit (find id existing :key #'unique-tuple-spec-identity
                                :test #'equal)))
    (setf (gethash g *schema-unique-metadata*)
          (if hit (substitute spec hit existing) (cons spec existing))))
  spec)

(defun unregister-unique-tuple-spec (owner-name graph-name
                                     &key slot-names name)
  "Withdraw the DEF-UNIQUE declaration identified by (OWNER . NAME) or
(OWNER . SLOT-NAMES).  Returns T if one was withdrawn; a no-op otherwise.

⚠ This withdraws the DECLARATION: the constraint stops being enforced from here
on, and stops being rebuilt at the next open.  Keys already claimed in the live
unique index are released at that open, not retroactively mid-image."
  (let* ((id (%spec-identity owner-name (%normalize-slots slot-names) name))
         (existing (gethash graph-name *schema-unique-metadata*))
         (hit (find id existing :key #'unique-tuple-spec-identity
                                :test #'equal)))
    (when hit
      (setf (gethash graph-name *schema-unique-metadata*) (remove hit existing))
      t)))

(defun %unique-spec-declared-p (owner-name slot-names graph)
  "True when a LIVE DEF-UNIQUE declaration, or the owner class's own :UNIQUE
slots, covers (OWNER-NAME . SLOT-NAMES).  The unique sidecar is reconciled
against this at open, for the same reason the secondary-index one is.

Fails safe towards KEEPING when the class is absent or unfinalized -- see
%INDEX-SPEC-DECLARED-P (index.lisp) for why the failure direction matters."
  (or (find-if (lambda (s)
                 (and (eq (unique-tuple-spec-owner-name s) owner-name)
                      (equal (unique-tuple-spec-slot-names s) slot-names)))
               (%registered-unique-tuple-specs graph))
      (let ((class (find-class owner-name nil)))
        (cond ((or (null class) (not (class-finalized-p class))) t)
              (t (and (find slot-names (class-unique-slots class)
                            :key (lambda (d) (%normalize-slots (first d)))
                            :test #'equal)
                      t))))))

(defun %registered-unique-tuple-specs (graph)
  "DEF-UNIQUE specs registered for GRAPH, de-duped by identity, newest-wins.
REGISTER now replaces in place; the de-dupe stays so a table populated by an
older build still resolves."
  (let ((seen (make-hash-table :test 'equal)) (result '()))
    (dolist (spec (gethash (graph-name graph) *schema-unique-metadata*))
      (let ((k (unique-tuple-spec-identity spec)))
        (unless (gethash k seen)
          (setf (gethash k seen) t)
          (push spec result))))
    (nreverse result)))

(defun class-unique-tuple-specs (class graph)
  "(slot-names owner spec scope) descriptors from the DEF-UNIQUE registry
applying to CLASS: owner is CLASS or an ancestor (subtype IS-A) and every
slot in SLOT-NAMES exists in CLASS.  Mirrors %APPLICABLE-INDEX-DESCRIPTORS
(index.lisp)."
  (when (class-finalized-p class)
    (loop for spec in (%registered-unique-tuple-specs graph)
          for owner = (unique-tuple-spec-owner-name spec)
          for slot-names = (unique-tuple-spec-slot-names spec)
          when (and (subtypep (class-name class) owner)
                    (every (lambda (s)
                             (find s (class-slots class)
                                   :key #'slot-definition-name))
                           slot-names))
          collect (list slot-names owner (unique-tuple-spec-canonicalize spec)
                        (unique-tuple-spec-scope spec)))))

(defun %unique-tuple-key (uix node graph)
  "The canonical key NODE maps to in the multi-slot UIX, or NIL when ANY
component is null -- a tuple containing an unknown is exempt, SQL-style,
UNLIKE an ordinary index's +NULL-COMPONENT+ substitution (GH #107).  Applies
UIX's per-position canonicalizers, then -- at :ORIGIN scope -- prefixes the
origin token, exactly mirroring %UNIQUE-KEY's single-slot :ORIGIN handling."
  (let ((vals (loop for s in (unique-index-slot-names uix)
                    for v = (slot-value node s)
                    when (null v) do (return-from %unique-tuple-key nil)
                    collect v)))
    (let ((k (loop for v in vals
                   for c in (unique-index-canonicalizers uix)
                   collect (if c (funcall c v) v))))
      (if (eq (unique-index-scope uix) :origin)
          (cons (%origin-token (%node-origin node graph)) k)
          k))))

(defun %make-uix-registry-table ()
  "An EQUAL-keyed hash table, thread-synchronized where the Lisp supports
it -- the shape both a GRAPH's UNIQUE-INDEXES registry and a memory-backed
UNIQUE-INDEX's own TABLE use (GH #107)."
  (make-hash-table :test 'equal
                   #+sbcl :synchronized #+sbcl t
                   #+ccl :shared #+ccl t
                   #+graph-db-ecl-sync-hash :synchronized
                   #+graph-db-ecl-sync-hash t))

(defun %unique-tuple-index-for (graph descriptor &key create-p)
  "The multi-slot UNIQUE-INDEX for DESCRIPTOR = (slot-names owner spec
scope), keyed by (owner . slot-names) in GRAPH's registry -- the SAME
registry %UNIQUE-INDEX-FOR uses (a list-shaped key never collides with a
bare-symbol single-slot key under EQUAL), so persistence and rebuild are
unified across both forms.

CREATE-P NIL (the default) returns NIL when the constraint is not built:
absence has to mean \"not built yet\" to every path that only CONSULTS the
index, or a read-side get-or-create conjures an empty one that enforces
nothing and blocks %ENSURE-UNIQUE-TUPLE-BUILT's retry forever (GH #129).
Only the three paths that go on to POPULATE the index pass CREATE-P T."
  (destructuring-bind (slot-names owner-name &rest more) descriptor
    (declare (ignore more))
    (let* ((reg (if create-p
                    (or (unique-indexes graph)
                        (setf (unique-indexes graph)
                              (%make-uix-registry-table)))
                    (unique-indexes graph)))
           (key (cons owner-name slot-names)))
      (or (and reg (gethash key reg))
          (when create-p
            (let ((uix (%make-uix descriptor)))
              (if (indexes graph)
                  (setf (unique-index-skip-list uix)
                        (make-unique-skip-list graph))
                  (setf (unique-index-table uix) (%make-uix-registry-table)))
              (setf (gethash key reg) uix)))))))

(defun %unregister-unique-tuple-index (graph owner slot-names)
  "Drop the multi-slot UIX for (OWNER . SLOT-NAMES) from GRAPH's registry,
freeing its on-disk backing pages first.  Unwinds a half-built constraint --
see %BUILD-UNIQUE-TUPLE-FOR-SPEC (GH #107)."
  (let* ((reg (unique-indexes graph))
         (key (cons owner slot-names))
         (uix (and reg (gethash key reg))))
    (when uix
      (let ((sl (unique-index-skip-list uix)))
        (when (and sl (view-index-p sl)) (delete-view-index sl)))
      (remhash key reg))))

;;; ---------------------------------------------------------------------------
;;; DEF-UNIQUE build + open-time install (mirrors DEF-INDEX, index.lisp)
;;; ---------------------------------------------------------------------------

(defun %build-unique-tuple-for-spec (graph spec &key strict-p)
  "Create and fully populate the UNIQUE-INDEX for a DEF-UNIQUE SPEC by
scanning OWNER's live nodes (and subclasses).  Not under WITH-TRANSACTION-
MANAGER-LOCK -- a concurrent commit could slip a duplicate in mid-scan; the
single locked call site remains VALIDATE-UNIQUE-CONSTRAINTS, but this is a
second place UNIQUE-CONSTRAINT-VIOLATION can originate from (GH #107).

STRICT-P T (DEF-UNIQUE's own eager path below, run when the graph is
already open and a NEW constraint is being declared) signals if any
duplicate tuple exists: the graph had conflicting data when the constraint
was declared, a genuine error.  The signal is deferred to the END of the
scan, so the published index covers every node -- signalling on the first
duplicate left the tail unscanned and its duplicates unenforced (GH #107).
STRICT-P NIL (INSTALL-UNIQUE-TUPLE-
CONSTRAINTS's open-time reconciliation, run on EVERY open, lazy included,
not only a fresh declaration) instead logs and keeps the first -- the SAME
tolerant fallback REBUILD-UNIQUE-INDEXES already uses, since a duplicate
here may have been written by a path that never ran VALIDATE-UNIQUE-
CONSTRAINTS (e.g. a peer/replication apply), and OPEN-GRAPH must not fail
hard on that.

ALL-OR-NOTHING, in two parts.  (1) The UIX, which must be absent before
the call (%ENSURE-UNIQUE-TUPLE-BUILT checks), is unregistered again if
the scan does not finish, so a mid-scan error leaves no partial
constraint and %ENSURE-UNIQUE-TUPLE-BUILT can retry -- which works only
because the read-side paths no longer get-or-create (GH #129).  (2) The
strict duplicate signal fires only after the scan completes, so the
constraint that survives it is whole; signalling on the first duplicate
left the un-scanned tail unenforced (GH #107).

A node whose key cannot be built is SKIPPED, not fatal -- the tolerance
%BUILD-INDEX-FOR-SPEC (index.lisp) already has for a legacy node whose
slots predate the declaration.  Scan-path only: the live commit path is
deliberately intolerant (GH #129)."
  (let* ((owner (unique-tuple-spec-owner-name spec))
         (slot-names (unique-tuple-spec-slot-names spec))
         (uix (%unique-tuple-index-for
               graph (list slot-names owner
                           (unique-tuple-spec-canonicalize spec)
                           (unique-tuple-spec-scope spec))
               :create-p t))
         (*graph* graph)
         (dup nil)                       ; first (raw-value existing-id) seen
         (done nil))
    (flet ((index-node (node)
             (let ((key (handler-case (%unique-tuple-key uix node graph)
                          (error (e)
                            (log:warn "unique-index ~S.~S: skipping ~A, ~
                                       key build failed: ~A"
                                      owner slot-names
                                      (string-id (id node)) e)
                            nil))))
               (when key
                 (let ((existing (uix-lookup uix key)))
                   ;; NODE itself, when a commit claimed it mid-scan.
                   (if (not (and existing
                                 (not (equalp existing (id node)))))
                       (uix-put uix key (id node))
                       (progn
                         (unless dup
                           (setf dup
                                 (list (mapcar (lambda (s)
                                                 (slot-value node s))
                                               slot-names)
                                       existing)))
                         (log:warn "unique-index ~S.~S: pre-existing ~
                                    duplicate key ~S (~A / ~A); keeping ~
                                    first"
                                   owner slot-names key
                                   (string-id existing)
                                   (string-id (id node))))))))))
      (unwind-protect
           (progn
             ;; OWNER may be a mix-in over both kinds (GH #631).
             (map-nodes-inheriting #'index-node graph owner)
             (setf done t))
        (unless done
          (%unregister-unique-tuple-index graph owner slot-names))))
    (when (and strict-p dup)
      (error 'unique-constraint-violation
             :class-name owner :slot-name slot-names
             :value (first dup) :existing-id (second dup)))
    uix))

(defun %ensure-unique-tuple-built (graph spec &key strict-p)
  "Build SPEC's multi-slot unique index unless it already exists in GRAPH's
registry (idempotent) -- mirrors %ENSURE-INDEX-BUILT (index.lisp), the
root sidecar written at the build included (GH #520).  See
%BUILD-UNIQUE-TUPLE-FOR-SPEC for STRICT-P."
  (let ((key (cons (unique-tuple-spec-owner-name spec)
                   (unique-tuple-spec-slot-names spec))))
    (unless (and (unique-indexes graph) (gethash key (unique-indexes graph)))
      (prog1 (%build-unique-tuple-for-spec graph spec :strict-p strict-p)
        (save-unique-index-roots graph)))))

(defun install-unique-tuple-constraints (graph)
  "Phase 2 (mirror INSTALL-SECONDARY-INDEXES, index.lisp): build any
DEF-UNIQUE registered for GRAPH that is missing from its registry -- one
defined before the graph opened, or added since the last close.  Called at
open right after the unique-index restore-or-rebuild, so a normal reopen
(sidecar restored all) does no work.  Runs TOLERANTLY (STRICT-P NIL): this
fires on every open, lazy included, not only a fresh DEF-UNIQUE, so it must not
turn a routine reopen into a hard OPEN-GRAPH failure over data that never
went through VALIDATE-UNIQUE-CONSTRAINTS (GH #107)."
  (dolist (spec (%registered-unique-tuple-specs graph))
    (%ensure-unique-tuple-built graph spec)))

;;; A :UNIQUE slot the open did not restore (GH #599): one declared since
;;; the store was last closed, or one an older release dropped from the
;;; sidecar.  Built from the owner's nodes, as a DEF-UNIQUE is above.

(defun %unique-slot-descriptors (graph)
  "Each :UNIQUE slot descriptor, (SLOT OWNER SPEC SCOPE), of GRAPH's node
types; an inherited slot once for each class that has it."
  (loop for name in (all-node-types graph)
        for class = (ignore-errors (find-class name nil))
        when (and class (class-finalized-p class))
          append (class-unique-slots class)))

;; NOTINLINE: a test counts the builds by swapping it (CLAUDE.md traps).
(declaim (notinline %build-unique-slot-index))
(defun %build-unique-slot-index (graph descriptor)
  "Create the :UNIQUE slot index for DESCRIPTOR, new, and fill it from
the owner's live nodes, tolerantly, as %BUILD-UNIQUE-TUPLE-FOR-SPEC does
at an open: a duplicate is logged and the first node kept, a node whose
key cannot be built is logged and skipped.  A scan cut short leaves no
index behind, so the next open tries again (GH #599)."
  (destructuring-bind (slot owner spec scope) descriptor
    (declare (ignore spec scope))
    (let ((uix (%unique-index-for graph descriptor))
          (*graph* graph)
          (done nil))
      (flet ((index-node (node)
               (let ((key (handler-case
                              (%unique-key uix (slot-value node slot)
                                           node graph)
                            (error (e)
                              (log:warn "unique-index ~S.~S: skipping ~A, ~
key build failed: ~A" owner slot (string-id (id node)) e)
                              nil))))
                 (when key
                   (let ((existing (uix-lookup uix key)))
                     (if existing
                         (log:warn "unique-index ~S.~S: pre-existing ~
duplicate key ~S (~A / ~A); keeping first" owner slot key
                                   (string-id existing)
                                   (string-id (id node)))
                         (uix-put uix key (id node))))))))
        (unwind-protect
             (progn
               (map-nodes-inheriting #'index-node graph owner)
               (setf done t))
          (unless done
            (%unregister-unique-tuple-index graph owner slot))))
      uix)))

(defun install-unique-slot-constraints (graph)
  "At open, after the unique indexes are restored or rebuilt: build each
:UNIQUE slot index GRAPH's types declare and its registry lacks, and
write the sidecar.  A normal reopen restored every one, and does no work
(GH #599)."
  (dolist (d (%unique-slot-descriptors graph))
    (let ((reg (unique-indexes graph)))
      (unless (and reg (gethash (cons (second d) (first d)) reg))
        (%build-unique-slot-index graph d)
        (save-unique-index-roots graph)))))

(defmacro def-unique (owner-class slots graph-name
                      &key canonicalize scope name)
  "Declare a MULTI-SLOT uniqueness constraint on OWNER-CLASS's SLOTS tuple in
GRAPH-NAME, enforced at commit (VALIDATE-UNIQUE-CONSTRAINTS) -- not merely
indexed, unlike DEF-INDEX.  A tuple with ANY null component is EXEMPT (SQL
unknown-never-equals-unknown), the opposite of DEF-INDEX's
+NULL-COMPONENT+ substitution -- see the section comment above.
Declarative and idempotent like DEF-INDEX: registers the constraint, and if
the graph is already open, builds it now, STRICTLY (a pre-existing
duplicate signals -- see %BUILD-UNIQUE-TUPLE-FOR-SPEC); otherwise
INSTALL-UNIQUE-TUPLE-CONSTRAINTS builds it TOLERANTLY at open.  The strict
signal comes AFTER the full scan, so the constraint left behind is whole
and enforcing (keep-first on the duplicate) rather than half-built.

:CANONICALIZE is NIL or a positional list, one entry per slot (NIL entry =
identity), exactly (LENGTH SLOTS) long -- signalled otherwise
(%RESOLVE-INDEX-CANONICALIZERS, index.lisp).  :SCOPE is :LOCAL (default) or
:ORIGIN, as UNIQUE-SCOPE on a single :UNIQUE slot.

A PARALLEL macro, not a DEF-INDEX flag: a flag would silently switch the
null semantics a reader would assume were unchanged (GH #107)."
  `(ensure-unique ',owner-class ',slots ',graph-name
                  :canonicalize ,(when canonicalize `',canonicalize)
                  :scope ,(or scope :local)
                  :name ',name))

(defun ensure-unique (owner-class slots graph-name
                      &key canonicalize (scope :local) name)
  "Runtime twin of DEF-UNIQUE (GH #378): declare the uniqueness
constraint on OWNER-CLASS's SLOTS tuple in GRAPH-NAME from data, building
it now -- STRICTLY, a pre-existing duplicate signals -- if the graph is
open: commits to it wait meanwhile.  Idempotent; returns the
UNIQUE-TUPLE-SPEC.  The macro expands to this."
  (let ((spec (make-unique-tuple-spec
               :owner-name owner-class
               :slot-names (%normalize-slots slots)
               :graph-name graph-name
               :name name
               :canonicalize canonicalize
               :scope scope)))
    ;; Or a commit planned before would not claim its keys (GH #10061).
    (let ((g (lookup-graph graph-name)))
      (with-commits-held-off (g)
        (register-unique-tuple-spec spec)
        (when g (%ensure-unique-tuple-built g spec :strict-p t))))
    spec))

(defmacro undef-unique (owner-class graph-name &key slots name)
  "Withdraw a DEF-UNIQUE declaration, by :NAME or by :SLOTS:

  (undef-unique owner :my-graph :name uq-key)
  (undef-unique owner :my-graph :slots (a b))

Keyword rather than positional for the same reason as UNDEF-INDEX: a graph name
is itself a keyword, so a positional slot list could only be told apart by
guessing.  Warns SCHEMA-WITHDRAWAL-MATCHED-NOTHING when nothing matches
(GH #152); see UNREGISTER-UNIQUE-TUPLE-SPEC for what withdrawal does and
does not undo."
  `(%withdrawn-p (unregister-unique-tuple-spec ',owner-class ',graph-name
                                               :slot-names ',slots
                                               :name ',name)
                 :unique ',owner-class ',graph-name ',name ',slots))

;;; ---------------------------------------------------------------------------
;;; Maintenance (APPLY, post-durability, journal-replayable)
;;; ---------------------------------------------------------------------------

(defun note-node-origin (node graph)
  "Fix NODE's :ORIGIN partition, unless it has one: that of the current
apply context.  A later release then has the key of its claim, when the
context is gone.  Only for a peer GRAPH's node with an :ORIGIN-scoped slot
or tuple."
  (when (and (node-origins graph)
             (or (find :origin (class-unique-slots (class-of node))
                       :key #'fourth)
                 (find :origin (class-unique-tuple-specs (class-of node) graph)
                       :key #'fourth)))
    (plan-or-do 'set-node-origin graph (id node)
                (%current-authoring-origin graph))))

(defun %uix-claim (node graph)
  "Claim NODE's unique keys -- both the single-slot (:UNIQUE) and multi-slot
(DEF-UNIQUE, GH #107) forms -- on create / new value of an update."
  (let ((slots (class-unique-slots (class-of node)))
        (tuples (class-unique-tuple-specs (class-of node) graph)))
    (note-node-origin node graph)
    (dolist (d slots)
      (let* ((uix (%unique-index-for-write graph d))
             (key (%unique-key uix (slot-value node (first d)) node graph)))
        (when key (%uix-step 'uix-put uix key (id node)))))
    ;; A NIL UIX means the constraint is not built; claiming into a
    ;; conjured empty one is what GH #129 fixed.  The build that
    ;; eventually runs scans this node like any other.
    (dolist (d tuples)
      (let ((uix (%unique-tuple-index-for graph d)))
        (when uix
          (let ((key (%unique-tuple-key uix node graph)))
            (when key (%uix-step 'uix-put uix key (id node)))))))))

(defun %uix-release (node graph)
  "Release NODE's unique keys -- both forms (GH #107) -- on delete / old value
of an update."
  (dolist (d (class-unique-tuple-specs (class-of node) graph))
    (let ((uix (%unique-tuple-index-for graph d)))   ; NIL = unbuilt, GH #129
      (when uix
        (let ((key (%unique-tuple-key uix node graph)))
          (when key (%uix-step 'uix-remove uix key (id node)))))))
  (dolist (d (class-unique-slots (class-of node)))
    (let* ((uix (%unique-index-for-write graph d))
           (key (%unique-key uix (slot-value node (first d)) node graph)))
      (when key (%uix-step 'uix-remove uix key (id node))))))

(defgeneric apply-tx-write-to-unique-indexes (write graph)
  (:method (write graph) (declare (ignore write graph)) nil))

(defmethod apply-tx-write-to-unique-indexes ((write tx-create) graph)
  (%uix-claim (node write) graph))

(defmethod apply-tx-write-to-unique-indexes ((write tx-update) graph)
  (%uix-release (old-node write) graph)
  (unless (deleted-p (node write))
    (%uix-claim (node write) graph)))

;; tx-delete is a tx-update subclass; the node is marked deleted -> release only.
(defmethod apply-tx-write-to-unique-indexes ((write tx-delete) graph)
  (%uix-release (old-node write) graph)
  (%uix-release (node write) graph))

(defun apply-tx-writes-to-unique-indexes (writes graph)
  (dolist (write writes) (apply-tx-write-to-unique-indexes write graph)))

;;; ---------------------------------------------------------------------------
;;; Enforcement (VALIDATE, pre-durability)
;;; ---------------------------------------------------------------------------

(defun %check-unique-key (uix key owner-name slot-designator raw-value
                           node-id intra &optional deleted-ids)
  "Signal UNIQUE-CONSTRAINT-VIOLATION if KEY is held by another node -- either
(a) an already-committed row in UIX (the index reflects it, since prior
commits' APPLY ran under this same lock), or (b) another write earlier in
this same transaction, tracked via INTRA.  A no-op when KEY is NIL (the
null-exempt case).  Shared by VALIDATE-UNIQUE-CONSTRAINTS's single-slot
(:UNIQUE) and multi-slot (DEF-UNIQUE) passes (GH #107)."
  (when key
    (unless (unique-index-table uix)
      (check-entry-order key (list :unique-index owner-name
                                   slot-designator)))
    (let ((holder (uix-lookup uix key)))
      (when (and holder
                 (not (equalp holder node-id))
                 (not (and deleted-ids (gethash holder deleted-ids))))
        (error 'unique-constraint-violation
               :class-name owner-name :slot-name slot-designator
               :value raw-value :existing-id holder)))
    (let* ((ik (list owner-name slot-designator (key-hash-form key)))
           (claimant (gethash ik intra)))
      (when (and claimant (not (equalp claimant node-id)))
        (error 'unique-constraint-violation
               :class-name owner-name :slot-name slot-designator
               :value raw-value :existing-id claimant))
      (setf (gethash ik intra) node-id))))

(defun allow-same-key-replacement (node)
  "In the open transaction, which deletes NODE: its unique keys are free
for a node this transaction writes, at this commit (GH #636).  A delete
and a create of one key in one transaction otherwise collide (#131).
Apply order is safe: UIX-REMOVE drops only the deleted node's entry."
  (when (typep *transaction* 'tx)
    (push (id node) (replaced-ids *transaction*))))

(defun %replaced-holders (tx)
  "An EQUALP set of the ids TX deletes after ALLOW-SAME-KEY-REPLACEMENT,
or NIL."
  (when (and (typep tx 'tx) (replaced-ids tx))
    (let ((marked (make-hash-table :test 'equalp))
          (out (make-hash-table :test 'equalp)))
      (dolist (id (replaced-ids tx))
        (setf (gethash id marked) t))
      (dolist (write (writes tx) out)
        (let ((n (node write)))
          (when (and (deleted-p n) (gethash (id n) marked))
            (setf (gethash (id n) out) t)))))))

(defun validate-unique-constraints (tx graph)
  "Signal UNIQUE-CONSTRAINT-VIOLATION if any write in TX would duplicate
another live node's unique value/tuple, or duplicate another write in the
same transaction.  Called in %COMMIT's manager-locked region, after
VALIDATE and before durability, so a violation aborts before anything is
journaled.  Checks both the single-slot (:UNIQUE) and multi-slot
(DEF-UNIQUE, GH #107) forms.  VALIDATE-WRITES calls it with no lock, so
it creates no index (GH #650)."
  (let ((intra (make-hash-table :test 'equal))
        (deleted-ids (%replaced-holders tx))
        (consulted '()))                ; ((descriptor . uix) ...)
    (flet ((uix-for (d)
             ;; Once a check: with no index built, each call resolves the
             ;; spec, and a LAMBDA one is compiled.
             (or (cdr (assoc d consulted :test #'equal))
                 (let ((uix (%unique-index-to-consult graph d)))
                   (push (cons d uix) consulted)
                   uix))))
      (dolist (write (writes tx))
        (let ((node (node write)))
          (unless (deleted-p node)      ; a delete/mark-deleted claims nothing
            (dolist (d (class-unique-slots (class-of node)))
              (let* ((uix (uix-for d))
                     (val (slot-value node (first d)))
                     (key (%unique-key uix val node graph)))
                (%check-unique-key uix key (unique-index-owner-name uix)
                                   (unique-index-slot-name uix) val
                                   (id node) intra deleted-ids)))
            (dolist (d (class-unique-tuple-specs (class-of node) graph))
              (let ((uix (%unique-tuple-index-for graph d)))
                (if (null uix)
                    ;; Unbuilt: consult-only, never conjure (GH #129).
                    ;; Loud, not silent -- a declared constraint is not
                    ;; enforcing.
                    (log:warn "unique constraint ~S.~S is not built; this ~
                               commit is unchecked against it"
                              (second d) (first d))
                    (let ((key (%unique-tuple-key uix node graph)))
                      (when key
                        (%check-unique-key
                         uix key (unique-index-owner-name uix)
                         (unique-index-slot-names uix)
                         (mapcar (lambda (s) (slot-value node s))
                                 (unique-index-slot-names uix))
                         (id node) intra deleted-ids))))))))))))

;;; ---------------------------------------------------------------------------
;;; The public read (GH #415)
;;; ---------------------------------------------------------------------------

(defun %unique-index-for-read (graph class-name slot-names)
  "The UNIQUE-INDEX a read of CLASS-NAME.SLOT-NAMES probes, as
%UNIQUE-INDEX-TO-CONSULT answers it.  One slot name is a :UNIQUE slot's,
else a one-slot DEF-UNIQUE's (GH #598).  Signals
QUERY-PRECONDITION-ERROR when nothing declares the constraint."
  (let* ((class (ignore-errors
                 (let ((c (find-class class-name nil)))
                   ;; A mix-in may not be, until asked (GH #631, #654).
                   (when c (%finalized-precedence-list c))
                   c)))
         (descriptor
           (and class
                (or (and (= 1 (length slot-names))
                         (find (first slot-names) (class-unique-slots class)
                               :key #'first))
                    (find slot-names (class-unique-tuple-specs class graph)
                          :key #'first :test #'equal)))))
    (unless descriptor
      (error 'query-precondition-error
             :reason (format nil "No unique constraint on ~S.~S in ~S"
                             class-name slot-names (graph-name graph))))
    (%unique-index-to-consult graph descriptor)))

(defun %unique-probe-key (uix value graph)
  "The canonical key VALUE probes UIX with: the canonicalizers applied
and, at :ORIGIN scope, this graph's own authoring origin prefixed -- the
partition a local commit would claim in.  NIL when VALUE, or any
component of a tuple, is null: nothing holds a null (SQL-style).  Signals
on a tuple of the wrong arity."
  (let* ((slots (unique-index-slot-names uix))
         (k (if slots
                (let ((vals (if (listp value) value (list value))))
                  (unless (= (length vals) (length slots))
                    (error 'query-precondition-error
                           :reason (format nil "A probe of ~D component(s) ~
for the unique constraint on ~S" (length vals) slots)))
                  (loop for v in vals
                        for c in (unique-index-canonicalizers uix)
                        when (null v)
                          do (return-from %unique-probe-key nil)
                        collect (if c (funcall c v) v)))
                (when value
                  (let ((c (unique-index-canonicalizer uix)))
                    (if c (funcall c value) value))))))
    (cond ((null k) nil)
          ((eq (unique-index-scope uix) :origin)
           (let ((o (%origin-token (%current-authoring-origin graph))))
             (if slots (cons o k) (list o k))))
          (t k))))

(defun %node-unique-key (uix node graph)
  "NODE's key in UIX at its current slot values, by whichever form built
UIX; NIL when exempt."
  (if (unique-index-slot-names uix)
      (%unique-tuple-key uix node graph)
      (%unique-key uix (slot-value node (unique-index-slot-name uix))
                   node graph)))

(defun %own-unique-candidates (ov uix key graph)
  "The transaction's own live nodes that may hold KEY in UIX, the caller
to check each.  Filed without an :ORIGIN key's origin, which a peer's
apply can bind anew between two reads (GH #658)."
  (let ((owner (unique-index-owner-name uix)))
    (flet ((form (key)
             (key-hash-form (if (eq (unique-index-scope uix) :origin)
                                (rest key)
                                key))))
      (remove-if
       #'deleted-p
       (%own-filed ov (list :unique owner (unique-index-slot-name uix)
                            (unique-index-slot-names uix))
                   (form key)
                   (lambda () (make-hash-table :test 'equal))
                   (lambda (n)
                     (when (typep n owner)
                       (let ((k (%node-unique-key uix n graph)))
                         (and k (form k))))))))))

(defun unique-lookup (graph class-name slot-name value)
  "The live node holding VALUE under the unique constraint on
CLASS-NAME.SLOT-NAME, or NIL.  SLOT-NAME is a :UNIQUE slot, or a
DEF-UNIQUE slot list with VALUE its components in order.  The
constraint's canonicalizer applies to VALUE, so the probe compares as a
commit would; a null value, or tuple component, is nothing's value.  The
holder may be of any class under the constraint's owner: a parent's
constraint is one index across its subclasses.  Inside a transaction the
answer is what it will commit (GH #408): a committed holder this
transaction wrote is skipped, and its own live node holding VALUE is
answered at its current slots; *READ-OWN-WRITES* NIL reads committed
state.  Signals QUERY-PRECONDITION-ERROR when nothing declares the
constraint; a DEF-UNIQUE declared but not built answers only the
transaction's own writes (GH #415)."
  (let* ((*graph* graph)
         (slot-names (%normalize-slots slot-name))
         (uix (%unique-index-for-read graph class-name slot-names))
         (key (%unique-probe-key uix value graph))
         (ov (current-overlay graph)))
    (when key
      (or (let ((id (uix-lookup uix key)))
            (and id
                 (not (and ov (overlay-effective-write ov id)))
                 (let ((node (%node-by-id id graph)))
                   ;; The version resolved at a read snapshot must still
                   ;; hold VALUE: membership is live, versions are not
                   ;; (GH #345).  KEY-EQUAL, as the index compares: a key
                   ;; read back is a new object (GH #652).
                   (and node (not (deleted-p node))
                        (key-equal key (%node-unique-key uix node graph))
                        node))))
          (and ov
               (find-if (lambda (n)
                          (key-equal key (%node-unique-key uix n graph)))
                        (%own-unique-candidates ov uix key graph)))))))

;;; ---------------------------------------------------------------------------
;;; Rebuild on open (v1)
;;; ---------------------------------------------------------------------------

(defun %graph-has-unique-slots-p (graph)
  "Cheap guard so a graph with no :UNIQUE slots or DEF-UNIQUE constraints pays
nothing at open."
  (and (or (%unique-slot-descriptors graph)
           (%registered-unique-tuple-specs graph))
       t))

(defun rebuild-unique-indexes (graph)
  "v1 rebuild-on-open: (re)populate the unique indexes -- both the single-slot
(:UNIQUE) and multi-slot (DEF-UNIQUE, GH #107) forms -- by scanning live nodes
once.  Runs off the commit path (at open), so no lock contention.  NOTE: on a
lazy memory-graph this materializes the scanned nodes; persistence (v1.1)
removes it.  Past GRAPH's gate: it takes no lock of its own (GH #10119)."
  (with-store-gate (graph)
    (%rebuild-unique-indexes graph)))

(defun %rebuild-unique-indexes (graph)
  (when (%graph-has-unique-slots-p graph)
    (let ((*graph* graph))
      (flet ((index-node (node)
               (unless (deleted-p node)
                 (dolist (d (class-unique-slots (class-of node)))
                   (let* ((uix (%unique-index-for graph d))
                          (key (%unique-key uix (slot-value node (first d)) node graph)))
                     (when key
                       (let ((existing (uix-lookup uix key)))
                         (if (and existing (not (equalp existing (id node))))
                             (log:warn "unique-index ~S.~S: pre-existing duplicate key ~S (~A / ~A); keeping first"
                                       (unique-index-owner-name uix) (unique-index-slot-name uix)
                                       key (string-id existing) (string-id (id node)))
                             (uix-put uix key (id node)))))))
                 (dolist (d (class-unique-tuple-specs (class-of node) graph))
                   (let* ((uix (%unique-tuple-index-for graph d :create-p t))
                          (key (%unique-tuple-key uix node graph)))
                     (when key
                       (let ((existing (uix-lookup uix key)))
                         (if (and existing (not (equalp existing (id node))))
                             (log:warn "unique-index ~S.~S: pre-existing ~
                                        duplicate key ~S (~A / ~A); ~
                                        keeping first"
                                       (unique-index-owner-name uix)
                                       (unique-index-slot-names uix)
                                       key (string-id existing)
                                       (string-id (id node)))
                             (uix-put uix key (id node))))))))))
        (map-vertices #'index-node graph)
        ;; Past the liveness test, as commit maintenance is (GH #630).
        (map-edges #'index-node graph :include-deleted-p t)))))

(defun drop-unique-indexes (graph)
  "Free every on-disk unique index of GRAPH and forget it.  Trap: until a
rebuild, nothing enforces a unique constraint, and a close then saves an
empty sidecar that a reopen trusts.  Past GRAPH's gate (GH #10119)."
  (with-store-gate (graph)
    (%drop-unique-indexes graph)))

(defun %drop-unique-indexes (graph)
  (when (unique-indexes graph)
    (maphash (lambda (k uix)
               (declare (ignore k))
               (let ((sl (unique-index-skip-list uix)))
                 (when (and sl (view-index-p sl))
                   (delete-view-index sl))))     ; free the old heap pages
             (unique-indexes graph))
    (clrhash (unique-indexes graph)))
  graph)

(defun regenerate-unique-indexes (graph)
  "Drop every on-disk unique index and rebuild it using GRAPH's CURRENT index
backend (its INDEX-BACKEND slot -- see MAKE-GRAPH / OPEN-GRAPH :INDEX-BACKEND).
Use this to switch a graph's unique indexes to a different backend in place (e.g.
skip list -> B+ tree): reopen with :INDEX-BACKEND :BPLUS-TREE, then call this (the
parallel of REGENERATE-ALL-VIEWS / REBUILD-SPATIAL-INDEX).  Unlike REBUILD-UNIQUE-
INDEXES, which reuses whatever index is already present, this frees the old backing
stores first so the rebuild creates fresh ones on the new backend, then persists
the new backend tags to the sidecar.  Commits to GRAPH wait meanwhile."
  (with-commits-held-off (graph)
    (drop-unique-indexes graph)          ; %UNIQUE-INDEX-FOR now recreates fresh
    (rebuild-unique-indexes graph)       ; repopulate on the current backend
    ;; One whose type has no node, as an open's installs (GH #651).
    (install-unique-slot-constraints graph)
    (install-unique-tuple-constraints graph)
    (save-unique-index-roots graph))     ; persist new backend tags
  graph)

;;; ---------------------------------------------------------------------------
;;; Durable persistence -- MEMORY backend (rides the #50 checkpoint image, so no
;;; open-time scan and no lazy-materialization).  On-disk persistence (an
;;; incremental mmap skip-list) is the follow-up; on-disk still rebuilds on open.
;;; ---------------------------------------------------------------------------

;; *MEMORY-IMAGE-UNIQUE-LOADED* is defined in memory-graph.lisp (bound by
;; OPEN-MEMORY-GRAPH, which loads before this file).

(defun %dump-unique-indexes (graph)
  "Self-contained snapshot of a memory GRAPH's unique indexes for the
checkpoint image: a list of (owner slot spec scope ((canonical-key id)
...)).  SLOT is a bare symbol for a single-slot (:UNIQUE) index or a LIST
for a multi-slot (DEF-UNIQUE) one, the same shape SAVE-UNIQUE-INDEX-ROOTS
writes to the on-disk sidecar -- %LOAD-UNIQUE-INDEXES dispatches on it.
Emitting the singular SLOT-NAME unconditionally wrote NIL for a multi-slot
index and made the graph UNOPENABLE (GH #107).  Proper-list pairs so the
image codec's tagged value writer handles the byte-array ids."
  (let ((acc '()))
    (when (unique-indexes graph)
      (maphash (lambda (k uix)
                 (declare (ignore k))
                 (let ((pairs '()))
                   (maphash (lambda (key id) (push (list key id) pairs))
                            (unique-index-table uix))
                   (push (list (unique-index-owner-name uix)
                               (or (unique-index-slot-names uix)
                                   (unique-index-slot-name uix))
                               (unique-index-spec uix)
                               (unique-index-scope uix) pairs)
                         acc)))
               (unique-indexes graph)))
    acc))

(defun %load-unique-indexes (graph dump)
  "Restore GRAPH's unique indexes from a %DUMP-UNIQUE-INDEXES snapshot -- no node
scan.  Sets *MEMORY-IMAGE-UNIQUE-LOADED* so OPEN skips the rebuild.  Dispatches
on SLOT's shape exactly as RESTORE-UNIQUE-INDEX-ROOTS does for the on-disk
sidecar.  A NIL SLOT is a multi-slot record from an image written before the
dump was fixed: skip it, so the constraint is rebuilt by INSTALL-UNIQUE-TUPLE-
CONSTRAINTS instead of crashing the open (GH #107).  One of unfolded EQUALP
keys is skipped as well, for INSTALL-UNIQUE-SLOT-CONSTRAINTS (GH #653)."
  (dolist (u dump)
    (destructuring-bind (owner slot spec scope pairs) u
      (let ((uix (cond ((null slot)
                        (warn "Unique index ~S in the checkpoint image has no ~
slot field; rebuilding it from live nodes." owner)
                        nil)
                       ((%unfolded-equalp-p slot spec) nil)
                       ((listp slot)
                        (%unique-tuple-index-for
                         graph (list slot owner spec scope) :create-p t))
                       (t (%unique-index-for
                           graph (list slot owner spec scope))))))
        (when uix
          (dolist (p pairs)
            (destructuring-bind (key id) p
              ;; An image from before GH #577 has the keys as written.
              (setf (gethash (key-hash-form key) (unique-index-table uix))
                    id)))))))
  (setf *memory-image-unique-loaded* t))

;;; ---------------------------------------------------------------------------
;;; Durable persistence -- ON-DISK backend.  Each unique index is a persistent heap
;;; skip-list, maintained incrementally in APPLY (mmap-durable, journal-replayable).
;;; Its heap address is saved in a sidecar at CLOSE-GRAPH and reopened at OPEN, like
;;; the spatial index -- so no open-time scan.  (A cl-store of the index *contents*
;;; would be wrong: stale after a crash, since nodes committed since the last close
;;; are in the heap but not the sidecar.  Only the address is persisted here; the
;;; contents live in the mmap skip-list.)
;;; ---------------------------------------------------------------------------

(defun unique-index-root-file (location)
  (format nil "~A/unique-indexes.dat" location))

(defun save-unique-index-roots (graph)
  "Persist the on-disk unique indexes' roots (owner slot[s] spec scope address
backend).  SLOT is a bare symbol for a single-slot (:UNIQUE) index or a list
for a multi-slot (DEF-UNIQUE) one -- RESTORE dispatches on that shape (GH
#107).  No-op with no heap (memory) or no unique indexes.  Called at
CLOSE-GRAPH.  A plain graph in a peer's store removes the sidecar
instead, as %PLAIN-IN-A-PEER-STORE-P says (GH #583)."
  (when (and (indexes graph) (unique-indexes graph))
    (if (%plain-in-a-peer-store-p graph)
        (let ((file (unique-index-root-file (location graph))))
          (when (probe-file file) (%delete-file file)))
        (%save-unique-index-roots graph))))

(defun %plain-in-a-peer-store-p (graph)
  "True when GRAPH, not a peer, is open on a store holding a peer's
node origins, as MIGRATE-GRAPH's result is; a killed one's can be in
their log alone (GH #10041).  It keyed every
:ORIGIN-scoped value under one origin of its own (%NODE-ORIGIN), so
the next peer open must rebuild its unique indexes (GH #583)."
  (and (null (node-origins graph))
       (some (lambda (name)
               (probe-file (merge-pathnames name
                                            (%directory-pathname
                                             (location graph)))))
             '("node-origins.dat" "node-origins.log"))))

(defun %save-unique-index-roots (graph)
  "Write GRAPH's unique index roots to their sidecar (SAVE-UNIQUE-INDEX-
ROOTS)."
  (let ((roots '()))
    (maphash (lambda (k uix)
               (declare (ignore k))
               (push (list (unique-index-owner-name uix)
                           (or (unique-index-slot-names uix)
                               (unique-index-slot-name uix))
                           (unique-index-spec uix) (unique-index-scope uix)
                           (view-index-address (unique-index-skip-list uix))
                           ;; backend tag -> reopen with the right opener
                           (view-index-backend-tag
                            (unique-index-skip-list uix)))
                     roots))
             (unique-indexes graph))
    (%atomic-cl-store roots (unique-index-root-file (location graph)))))

(defun restore-unique-index-roots (graph)
  "Reopen the on-disk unique indexes from the sidecar -- no node scan.  Returns T if a
sidecar was present (caller skips REBUILD-UNIQUE-INDEXES); NIL to fall back to rebuild
(a fresh graph, a crash before the roots were saved, or an unreadable sidecar).

An UNREADABLE sidecar falls back to rebuild rather than failing the open (GH #63),
mirroring RESTORE-SPATIAL-INDEX-ROOTS -- nodes remain authoritative, so
REBUILD-UNIQUE-INDEXES reconstructs the truth.  The guard spans the per-record
DESTRUCTURING-BIND loop, not just the RESTORE: a sidecar can deserialize
cleanly and still hold a record shape this build does not know, and an
unexpected shape must degrade to rebuild like any other unreadable sidecar,
not fail OPEN-GRAPH.  A graph with no unique indexes declared saves an empty
list, which still counts as a successfully-restored (if empty) sidecar and
must not trigger a spurious rebuild -- hence T from the empty loop, not NIL."
  (let ((file (unique-index-root-file (location graph))))
    (when (probe-file file)
      (handler-case
          (let ((records (cl-store:restore file))
                (reg (or (unique-indexes graph)
                         (setf (unique-indexes graph)
                               (%make-uix-registry-table)))))
            ;; The file drops a record before the loop below frees
            ;; its pages (GH #520).
            (%drop-retired-roots
             file records
             (lambda (r)
               (or (%unfolded-equalp-p (second r) (third r))
                   (not (%unique-spec-declared-p
                         (first r) (%normalize-slots (second r)) graph)))))
            (dolist (r records t)
              ;; BACKEND is absent in pre-B+-tree sidecars (5-tuples) -> defaults to
              ;; :skip-list, so an existing graph reopens exactly as before.
              ;; SLOT is a list for a multi-slot (DEF-UNIQUE) record, a bare
              ;; symbol for a single-slot (:UNIQUE) one -- SAVE-UNIQUE-INDEX-
              ;; ROOTS always writes that shape, so LISTP dispatch is
              ;; unambiguous (#107).
              (destructuring-bind (owner slot spec scope address
                                   &optional (backend :skip-list)) r
                ;; ⚠ RECONCILE AGAINST THE LIVE SCHEMA (GH #139, #140).
                ;; Enforcement is SPEC-driven and this restore is
                ;; SIDECAR-driven; those agreed only while a spec could never
                ;; be withdrawn.  Reopening a withdrawn constraint would keep
                ;; REJECTING WRITES the current schema permits -- the very
                ;; defect #139 reports, merely relocated from the registry to
                ;; the sidecar.
                (if (and (not (%unfolded-equalp-p slot spec))
                         (%unique-spec-declared-p
                          owner (%normalize-slots slot) graph))
                    (setf (gethash (cons owner slot) reg)
                          (%make-uix (list slot owner spec scope)
                                     :skip-list (%open-unique-skip-list
                                                 graph address backend)))
                    ;; Reclaim a withdrawn constraint's pages at the open
                    ;; that drops its record (GH #147), as the secondary
                    ;; index restore does; or one the install after this
                    ;; builds again (GH #653).
                    (handler-case
                        (delete-view-index
                         (%open-unique-skip-list graph address backend))
                      (error (e)
                        (warn "could not reclaim retired unique index ~
~A.~A: ~A" owner slot e)))))))
        (error (e)
          (warn "Unique index sidecar ~A is unreadable (~A); rebuilding ~
from live nodes, which are authoritative." file e)
          ;; Partially-restored indexes are left in place deliberately -- see
          ;; RESTORE-SECONDARY-INDEX-ROOTS (GH #107).
          nil)))))
