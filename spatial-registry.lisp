(in-package :graph-db)

;;;; The graph's per-(owner-class . slot) spatial index registry.
;;;;
;;;; The spatial index is the fourth member of the (owner . slot) index family --
;;;; alongside UNIQUE-INDEXES, VECTOR-SEGMENTS and SECONDARY-INDEXES -- and follows
;;;; the same shape: one index per DECLARING class per geometry slot, keyed by
;;;; (owner-name . slot-name), created lazily, persisted as a sidecar of roots.
;;;;
;;;; Loaded late so it can see both the MOP helpers and the graph; TRANSACTIONS.LISP,
;;;; GRAPH.LISP and SPATIAL-QUERY.LISP reach it through DECLAIM FTYPE forward
;;;; declarations, exactly as graph.lisp already does for the unique and secondary
;;;; index functions.

(defun class-spatial-index-keys (class graph)
  "The (OWNER-NAME . SLOT-NAME) keys covering CLASS's geometry.  Each :INDEX-marked
slot resolves to the most general node-class declaring it, so a slot on a mixin
yields ONE key shared by every subclass.  A class with an application-supplied
NODE-GEOMETRY method instead yields (METHOD-OWNER . NIL), resolved by the same
most-general rule -- the same key %NODE-SPATIAL-OWNER-NAME hands the write path, so
a scope on such a class finds exactly what the write path wrote.

GRAPH is accepted for symmetry with CLASS-SECONDARY-INDEX-DESCRIPTORS, whose
callers pass one; the spatial keys are derived entirely from the class."
  (declare (ignorable graph))
  (when (class-finalized-p class)
    (let ((slot-keys (loop for slot-name in (node-geometry-index-slots class)
                           collect (cons (%indexed-slot-owner-name class slot-name)
                                         slot-name)))
          (method-owner (%node-geometry-method-owner-name class)))
      (if method-owner
          (cons (cons method-owner nil) slot-keys)
          slot-keys))))

(defun spatial-index-for (graph owner-name slot-name)
  "GRAPH's spatial index for (OWNER-NAME . SLOT-NAME), or NIL if none has been
CREATED yet.  NB: an index is created lazily, on the first geometry-valued insert
that belongs in it, so NIL here does NOT mean the slot is unindexed -- and that is
true whether or not the slot declares a :SPATIAL-PRECISION.  Nothing creates an
index at open: INSTALL-SPATIAL-INDEXES only ever REBUILDS one the sidecar already
restored."
  (let ((reg (spatial-indexes graph)))
    (and reg (gethash (cons owner-name slot-name) reg))))

;;; ---------------------------------------------------------------------------
;;; Declaring a spatial index's grid precision
;;;
;;; ONE surface: the (slot :spatial-precision N) slot option.  Spatial joins
;;; :UNIQUE and :VECTOR-INDEX, which are slot options and nothing else; only
;;; :INDEX also has a macro, and DEF-INDEX earns it because secondary-index
;;; maintenance is DESCRIPTOR-driven (%IX-CLAIM walks the MOP-union-registry and
;;; reads the slot by name), so it really can index a slot not marked :INDEX.
;;; Spatial maintenance is NODE-GEOMETRY-driven, and NODE-GEOMETRY scans
;;; :INDEX-marked slots only -- a macro here could never reach an unmarked slot,
;;; so there is nothing for a second surface to say that the slot option cannot.
;;; ---------------------------------------------------------------------------

(defun %check-spatial-precision (precision owner-name slot-name)
  "Signal unless PRECISION is a geohash precision %MAKE-SPATIAL-INDEX will accept.
Checked here, at resolution, rather than left to the structure slot's (INTEGER 1 12)
type: this is the only point that still knows WHICH class and slot declared the bad
value, and the structure check is both unhelpful (a raw type error at the first
geometry-valued write) and, at low safety on ECL, possibly absent."
  (unless (typep precision '(integer 1 12))
    (error "Invalid :SPATIAL-PRECISION ~S declared on ~S.~S: expected an integer ~
            between 1 and 12."
           precision owner-name slot-name))
  precision)

(defun %declared-spatial-precision (owner-name slot-name)
  "The precision EXPLICITLY declared for (OWNER-NAME . SLOT-NAME) by the
:SPATIAL-PRECISION slot option, or NIL when the slot declares none.

Distinct from %SPATIAL-PRECISION-FOR, which falls back to the graph default, and
deliberately kept separate from it: the NIL here is what tells
INSTALL-SPATIAL-INDEXES that nothing has been DECLARED about this index, so its
persisted precision must be left alone.  Folding the default in would make
reopening a graph created with :SPATIAL-PRECISION 5 -- without repeating the
keyword -- silently re-grid every index in it at 7, contradicting OPEN-GRAPH."
  (let ((class (ignore-errors (find-class owner-name nil))))
    (when (and class (class-finalized-p class))
      (let* ((slot (find slot-name (class-slots class) :key #'slot-definition-name))
             (precision (and slot (spatial-precision-spec slot))))
        (when precision
          (%check-spatial-precision precision owner-name slot-name))))))

(defun %spatial-precision-for (graph owner-name slot-name)
  "The geohash precision (OWNER-NAME . SLOT-NAME)'s index is created with.
Precedence: the :SPATIAL-PRECISION slot option, then GRAPH's default, then 7."
  (or (%declared-spatial-precision owner-name slot-name)
      (graph-default-spatial-precision graph)
      7))

(defun %check-spatial-max-cells (max-cells owner-name slot-name)
  (unless (and (integerp max-cells) (>= max-cells 1))
    (error "Invalid :spatial-max-cells ~S declared for ~A . ~A: must be a positive integer"
           max-cells owner-name slot-name))
  max-cells)

(defun %declared-spatial-max-cells (owner-name slot-name)
  "The max-cells cap EXPLICITLY declared for (OWNER-NAME . SLOT-NAME) by the
:SPATIAL-MAX-CELLS slot option, or NIL when the slot declares none."
  (let ((class (ignore-errors (find-class owner-name nil))))
    (when (and class (class-finalized-p class))
      (let* ((slot (find slot-name (class-slots class) :key #'slot-definition-name))
             (max-cells (and slot (spatial-max-cells-spec slot))))
        (when max-cells
          (%check-spatial-max-cells max-cells owner-name slot-name))))))

(defun %spatial-max-cells-for (graph owner-name slot-name)
  "The max-cells cap (OWNER-NAME . SLOT-NAME)'s index is created with.
Precedence: the :SPATIAL-MAX-CELLS slot option, then GRAPH's default, then +spatial-insert-max-cells+ (16384)."

  (or (%declared-spatial-max-cells owner-name slot-name)
      (graph-default-spatial-max-cells graph)
      +spatial-insert-max-cells+))

(defgeneric make-graph-spatial-index (graph &key precision max-cells)
  (:documentation "Create ONE spatial index for GRAPH at PRECISION and MAX-CELLS.  A normal graph
gets a heap-backed ordered map in its INDEXES memory, following the graph's chosen
:INDEX-BACKEND; a memory-graph overrides this to return an in-RAM mem-skip-list
index.  The same seam MAKE-VIEW-SKIP-LIST provides for views -- it is what lets
%SPATIAL-INDEX-FOR be the ONE creation site for both backends.")
  (:method ((graph graph) &key (precision 7) (max-cells +spatial-insert-max-cells+))
    (make-spatial-index (indexes graph) :precision precision
                                        :max-cells max-cells
                                        ;; :SPATIAL-INDEX-BACKEND wins when set;
                                        ;; NIL (the default) follows the graph's
                                        ;; general :INDEX-BACKEND.  See GH #91 for
                                        ;; why a graph may want these to differ.
                                        :backend (or (graph-spatial-index-backend graph)
                                                     (graph-index-backend graph))))
  (:method ((graph memory-graph-mixin) &key (precision 7) (max-cells +spatial-insert-max-cells+))
    (make-mem-spatial-index :precision precision :max-cells max-cells)))

(defun %spatial-index-for (graph owner-name slot-name)
  "Get-or-create GRAPH's spatial index for (OWNER-NAME . SLOT-NAME).  This is the
ONE place an index is created, so every maintenance path and every rebuild agree on
its precision and cap.

A newly created index is NOT persisted here.  It used to be (an immediate sidecar
save so a crash before CLOSE-GRAPH still named it), but that put CL-STORE file I/O
on the hot commit path, under the transaction-manager lock, on the post-durability
side of the commit -- a convoy point and a failure-injection point after the
transaction is already durable.  Instead the sidecar is written only at CLOSE-GRAPH
(and by the rebuild/regenerate admin ops), and a crash -- which forces recovery --
has OPEN-GRAPH re-derive every spatial index from the recovered nodes after the WAL
replay.  So a crash never trusts a mid-session sidecar for spatial: it rebuilds
from authoritative node data, which also moots the old partial-sidecar hazard (the
sidecar naming fewer indexes than exist)."
  (let ((reg (spatial-indexes graph))
        (key (cons owner-name slot-name)))
    (or (gethash key reg)
        (let ((idx (make-graph-spatial-index
                    graph
                    :precision (%spatial-precision-for graph owner-name slot-name)
                    :max-cells (%spatial-max-cells-for graph owner-name slot-name))))
          (setf (gethash key reg) idx)
          idx))))


(defun all-spatial-indexes (graph)
  "Every spatial index GRAPH currently holds."
  (let ((result '()))
    (when (spatial-indexes graph)
      (maphash (lambda (k idx) (declare (ignore k)) (push idx result))
               (spatial-indexes graph)))
    result))

(defun node-spatial-index (graph node slot-name)
  "The index NODE's SLOT-NAME geometry belongs in, created if absent.  Resolves the
owner through %NODE-SPATIAL-OWNER-NAME, so a NIL SLOT-NAME (a custom NODE-GEOMETRY
method) lands in the method owner's index, not a per-subclass one."
  (%spatial-index-for graph
                      (%node-spatial-owner-name (class-of node) slot-name)
                      slot-name))

;;; Scope-resolution memo (GH #64).  Resolving a named scope walked
;;; GENERIC-FUNCTION-METHODS / SUBTYPEP per query -- and FIND-NEAREST-K
;;; re-walks per widening.  The memo covers exactly the class-derived
;;; half (CLASS-SPATIAL-INDEX-KEYS's docstring: "derived entirely from
;;; the class"); type TAGS stay per-query, because they depend on
;;; per-graph registrations and a stale tag set silently DROPS results.
;;; Invalidated whole on every %INSTALL-NODE-TYPE: a redefinition can
;;; move the most-general owner of OTHER classes, so per-name eviction
;;; would under-invalidate.
(defvar *spatial-scope-memo*
  #+sbcl (make-hash-table :test 'eq :synchronized t)
  #+ccl (make-hash-table :test 'eq :shared t)
  #+lispworks (make-hash-table :test 'eq :single-thread nil)
  #+ecl (make-hash-table :test 'eq
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t))

(defun %invalidate-spatial-scope-memo (name)
  (declare (ignore name))
  (clrhash *spatial-scope-memo*))
(pushnew '%invalidate-spatial-scope-memo *node-type-definition-hooks*)

(defun %spatial-scope-entry (class-name)
  "(DECLARED-P . KEYS) for CLASS-NAME, memoized (GH #64)."
  (or (gethash class-name *spatial-scope-memo*)
      (setf (gethash class-name *spatial-scope-memo*)
            (let ((class (ignore-errors (find-class class-name nil))))
              (if (and class (class-finalized-p class)
                       (or (node-geometry-index-slots class)
                           (%node-geometry-method-owner-name class)))
                  (cons t (class-spatial-index-keys class nil))
                  (cons nil nil))))))

(defvar *spatial-scope-keys-memo*
  #+sbcl (make-hash-table :test 'equal :synchronized t)
  #+ccl (make-hash-table :test 'equal :shared t)
  #+lispworks (make-hash-table :test 'equal :single-thread nil)
  #+ecl (make-hash-table :test 'equal
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t)
  "Memo of %SPATIAL-SCOPE-KEYS: (NAME :SLOT SLOT) or (NAME :UNNAMED POLICY) -> keys.
The policy is part of the unnamed key so a binding change is never answered
from a memo made under the other policy.  Cleared with *SPATIAL-SCOPE-MEMO*.")

(defun %invalidate-spatial-scope-keys-memo (name)
  (declare (ignore name))
  (clrhash *spatial-scope-keys-memo*))
(pushnew '%invalidate-spatial-scope-keys-memo *node-type-definition-hooks*)

(declaim (ftype (function () t) %forget-node-geometry-method-owners))
(defun %forget-spatial-class-memos ()
  "Drop every class-derived spatial memo: the NODE-GEOMETRY method-owner cache
 (transactions.lisp, compiled after this file) and both scope memos.  The
rebuilds call it, so a method swapped after a class was first written is
re-derived (#60)."
  (%forget-node-geometry-method-owners)
  (clrhash *spatial-scope-memo*)
  (clrhash *spatial-scope-keys-memo*))

(defun %class-and-subclasses (class)
  "CLASS and its transitive subclasses that are finalized NODE-CLASSes, CLASS
first.  MOP-based (CLASS-DIRECT-SUBCLASSES): the memo is keyed by name without
a graph, so the schema registry cannot be the source (#60, spec §5.3)."
  (let ((seen '()))
    (labels ((walk (c)
               (unless (member c seen)
                 (when (and (typep c 'node-class) (class-finalized-p c))
                   (push c seen))
                 (mapc #'walk (class-direct-subclasses c)))))
      (walk class))
    (nreverse seen)))

(defun %class-keys-for-slot (class slot)
  "The (OWNER . SLOT) keys for CLASS and every subclass declaring geometry slot
SLOT; empty when none does.  A class with an application NODE-GEOMETRY method
contributes its key when it declares SLOT (a two-value method may key nodes
there) and nothing otherwise (#60, spec §5.3)."
  (let ((keys '()))
    (dolist (c (%class-and-subclasses class) (nreverse keys))
      (when (member slot (node-geometry-index-slots c))
        (pushnew (cons (%indexed-slot-owner-name c slot) slot) keys
                 :test #'equalp)))))

(defun %class-unnamed-keys (class)
  "The keys an UNNAMED scope on CLASS covers: for CLASS and each subclass, a
custom-method class's own keys (CLASS-SPATIAL-INDEX-KEYS), else the key of its
unnamed resolution (%UNNAMED-SPATIAL-SLOT -- which applies the policy to a
multi-slot class, signalling under :ERROR) (#60, spec §5.3)."
  (let ((keys '()))
    (dolist (c (%class-and-subclasses class) (nreverse keys))
      (dolist (k (if (%node-geometry-method-owner-name c)
                     (class-spatial-index-keys c nil)
                     (when (node-geometry-index-slots c)
                       (let ((slot (%unnamed-spatial-slot c)))
                         (list (cons (%indexed-slot-owner-name c slot)
                                     slot))))))
        (pushnew k keys :test #'equalp)))))

(defun %class-geometry-slot-names (class)
  "Every geometry slot name CLASS or a subclass declares, for error text."
  (let ((names '()))
    (dolist (c (%class-and-subclasses class) (nreverse names))
      (dolist (n (node-geometry-index-slots c)) (pushnew n names)))))

;; Not %SCOPE-KEYS: rules/facts.lisp, also homed in GRAPH-DB, defines
;; one with that name, and the later load won in any image holding
;; both (#451, found by CI).
(defun %spatial-scope-keys (class-name slot &key (signal-missing t))
  "The (OWNER . SLOT) keys a scope naming CLASS-NAME covers, with SLOT (a slot
name) or unnamed (NIL), memoized.  With SIGNAL-MISSING, signals
QUERY-PRECONDITION-ERROR when SLOT names a geometry slot neither the class nor
a subclass declares; :ALL passes NIL, since a class without the slot simply
contributes nothing there (#60, spec §5.3)."
  (when (and slot (or (not (symbolp slot)) (keywordp slot)))
    (error 'query-precondition-error
           :reason (format nil "~S: :SLOT must be a slot name (a non-keyword ~
symbol), not ~S." class-name slot)))
  (let* ((memo-key (if slot
                       (list class-name :slot slot)
                       (list class-name :unnamed
                             *spatial-unnamed-slot-policy*)))
         (keys (multiple-value-bind (val present)
                   (gethash memo-key *spatial-scope-keys-memo*)
                 (if present
                     val
                     (let* ((class (find-class class-name))
                            (computed (if slot
                                          (%class-keys-for-slot class slot)
                                          (%class-unnamed-keys class))))
                       ;; A named slot nothing declares is never memoised:
                       ;; the error path must not grow the table.
                       (when (or (null slot) computed)
                         (setf (gethash memo-key *spatial-scope-keys-memo*)
                               computed))
                       computed)))))
    (when (and slot signal-missing (null keys))
      (error 'query-precondition-error
             :reason (format nil "~S declares no geometry slot named ~S ~
(its geometry slots: ~S)." class-name slot
                             (%class-geometry-slot-names
                              (find-class class-name)))))
    keys))

(defun %all-scope-classes (graph)
  "The finalized node classes of GRAPH's type registry, VERTEX and EDGE
excluded: what :ALL names (#60, spec §5.3)."
  (loop for name in (all-node-types graph)
        for class = (and (symbolp name) (find-class name nil))
        when (and class (typep class 'node-class) (class-finalized-p class)
                  (not (member name '(vertex edge))))
          collect name))

(defun %class-geometry-slots-declared-p (class-name)
  "True when CLASS-NAME is a scopeable spatial class: it declares at least one
:INDEX-marked slot, OR it carries an application-supplied NODE-GEOMETRY method.

Both are first-class ways to be spatially indexed, so both must be scopeable --
otherwise overriding NODE-GEOMETRY would leave a class reachable only through
:ALL, which is the unscoped query this API exists to forbid.  Distinguishes a
declared-but-empty index (a legitimate empty result) from a class that is not
spatially indexed at all (an error).  Direct mirror of %SLOT-INDEX-DECLARED-P."
  (car (%spatial-scope-entry class-name)))

(defun %scope-type-tags (names graph)
  "The set of index-entry type tags (%SPATIAL-TYPE-TAG) NAMES admits, as an EQL
hash table -- the pre-filter that lets a scoped query reject a candidate from
the index entry alone, before %NODE-BY-ID materialises it (GH #104).

RESOLVE-NODE-TYPE-IDS expands each name to its registered CLOS subclasses, which
is exactly what makes this agree with %SCOPE-ADMITS-P's TYPEP.  Both kinds are
resolved because an index owner need only be a NODE-CLASS, so a mixin inherited
by a vertex and an edge branch can share one index.

Returns NIL -- meaning DO NOT pre-filter -- when nothing resolved, rather than
an empty set meaning \"admit nothing\".  A class can be spatially declared (a
finalized CLOS class with a geometry slot) yet unregistered in THIS graph's
schema, and an empty set would silently turn that into zero results; falling
through to TYPEP leaves such a query as correct, and as slow, as it was."
  (let ((tags (make-hash-table :test 'eql)))
    (dolist (name names)
      (dolist (id (resolve-node-type-ids name :vertex :graph graph))
        (setf (gethash (%spatial-type-tag id nil) tags) t))
      (dolist (id (resolve-node-type-ids name :edge :graph graph))
        (setf (gethash (%spatial-type-tag id t) tags) t)))
    (when (plusp (hash-table-count tags)) tags)))

(defun %resolve-spatial-scope (scope graph &key slot)
  "Resolve SCOPE -- a class name, a list of class names, or :ALL -- to
 (values INDEXES TYPE-NAMES TAGS KEYS).  KEYS is every (OWNER . SLOT) the
scope covers, whether or not its index exists yet -- what the transaction
overlay matches an own node's keys against (GH #410) and what the refine picks
a candidate's geometry by (%SCOPE-GEOMETRY, #60).

SLOT names the geometry slot the query tests: a named class contributes the
keys of that slot on itself and its subclasses, :ALL every such key in the type
registry, and a class that declares no such slot anywhere signals.  Without
SLOT each class resolves to ONE slot (%CLASS-UNNAMED-KEYS): its only geometry
slot, a custom method's keys, or what *SPATIAL-UNNAMED-SLOT-POLICY* says for
several (#60, spec §5.3).

INDEXES is the set of live spatial indexes to scan; TYPE-NAMES is the class list
results must satisfy, or NIL for :ALL (no filtering); TAGS is the same filter
expressed as index-entry type tags, applied inside the scan (see
%SCOPE-TYPE-TAGS), or NIL when it cannot be resolved.  Indexes are deduped by
KEY, so two classes sharing an ancestor's index scan it once.

An index that does not exist yet contributes nothing: indexes are created
lazily on the first geometry-valued write, so a declared-but-empty index is a
legitimate empty result, not a fault.

Signals when a named class is not spatially indexed at all: that is a
programming error, and catching it is the reason the scope is required."
  (let* ((all-p (eq scope :all))
         (names (cond (all-p (%all-scope-classes graph))
                      ((listp scope) scope)
                      (t (list scope))))
         (keys (make-hash-table :test 'equalp))
         (indexes '()))
    (dolist (name names)
      (cond ((%class-geometry-slots-declared-p name)
             (dolist (key (%spatial-scope-keys name slot
                                               :signal-missing (not all-p)))
               (unless (gethash key keys)
                 (setf (gethash key keys) t)
                 (let ((idx (spatial-index-for graph (car key) (cdr key))))
                   (when idx (push idx indexes))))))
            (all-p nil)                 ; an aspatial class is not in :ALL
            (t
             ;; The caller's error, typed (GH #286).
             (error 'query-precondition-error
                    :reason (format nil "~S is not a spatially indexed class ~
in ~S: it declares no :INDEX-marked geometry slot and has no NODE-GEOMETRY ~
method." name (graph-name graph))))))
    (values indexes
            (if all-p nil names)
            (if all-p nil (%scope-type-tags names graph))
            (loop for k being the hash-keys of keys collect k))))

(defun %scope-admits-p (node type-names)
  "True when NODE satisfies the scope's type filter (always, for :ALL)."
  (or (null type-names)
      (some (lambda (n) (typep node n)) type-names)))

;;; ---------------------------------------------------------------------------
;;; Reconciling the declarations against what is actually on disk (called at open)
;;; ---------------------------------------------------------------------------

(defun install-spatial-indexes (graph)
  "Rebuild any of GRAPH's spatial indexes whose PERSISTED precision no longer
matches the one its slot option DECLARES, and build any declared index the
restore did not bring back whose owner has stored nodes: one declared since
the last close (GH #602).  The mirror of INSTALL-SECONDARY-INDEXES /
INSTALL-VIEWS, called at open right after the restore-or-rebuild.  For an
owner with no stored node it creates nothing: that index is still created
lazily, at the first geometry-valued write.

The rebuild is not optional and is not deferred to the user, unlike DEF-INDEX's
changed-canonicalizer contract: an index holding cells at two precisions
reintroduces the covering-precision miss the clamp exists to prevent, so leaving
it would be silently wrong.  It is bounded to the one owner's nodes.

Only an EXPLICIT declaration -- the :SPATIAL-PRECISION slot option -- triggers
that rebuild.  The graph default deliberately does not: it is the precision new
indexes are CREATED at, not a statement about the existing ones, and OPEN-GRAPH
documents that they reopen at their own persisted precision.  Were the default to
count, reopening a graph created with :SPATIAL-PRECISION 5 and merely forgetting
the keyword would silently re-grid every index in it."
  (dolist (s (%stale-spatial-indexes graph))
    (destructuring-bind (owner slot was now) s
      (log:info "Spatial index ~S.~S declares precision ~D but was written at ~
                 ~D; rebuilding that index." owner slot now was)
      (regenerate-spatial-index graph owner slot)))
  ;; A spatial index declared since the last close, over nodes already
  ;; stored, is built from them (GH #602).
  (let ((missing (%missing-spatial-indexes graph)))
    (dolist (key missing)
      (log:info "Spatial index ~S.~S is declared but not built; building it ~
                 from the stored nodes." (car key) (cdr key))
      (regenerate-spatial-index graph (car key) (cdr key)))
    (%create-missing-spatial-indexes graph missing))
  nil)

(defun %spatial-owner-has-nodes-p (graph owner-name)
  "True when OWNER-NAME's vertex or edge type index holds an entry,
subclasses included: a build's scan of OWNER-NAME could visit a node.
Reads the type index only, as %VECTOR-SEGMENT-OWNER-HAS-NODES-P does."
  (flet ((holds (kind index)
           (dolist (type-id (resolve-node-type-ids owner-name kind
                                                   :graph graph) nil)
             (let ((il (get-type-index-list index type-id)))
               (when il
                 (map-index-list (lambda (id)
                                   (declare (ignore id))
                                   (return-from %spatial-owner-has-nodes-p t))
                                 il))))))
    (or (holds :vertex (vertex-index graph))
        (holds :edge (edge-index graph)))))

(defun %missing-spatial-indexes (graph)
  "Each spatial index key, (OWNER . SLOT), that GRAPH's node types declare
and its registry lacks, whose owner has stored nodes: one declared since
the last close (GH #602).  An owner with no node costs a type-index
read, nothing more."
  (let ((keys '()))
    (dolist (name (all-node-types graph))
      (let ((class (ignore-errors (find-class name nil))))
        (when (and class (class-finalized-p class))
          (dolist (key (class-spatial-index-keys class graph))
            (pushnew key keys :test #'equal)))))
    (remove-if (lambda (key)
                 (or (gethash key (spatial-indexes graph))
                     (not (%spatial-owner-has-nodes-p graph (car key)))))
               (nreverse keys))))

(defun %create-missing-spatial-indexes (graph keys)
  "Create, empty, each of KEYS still missing after a build: its owner's
nodes hold no geometry yet.  Recorded in the sidecar, so the next open
does not scan the owner again (GH #602)."
  (let ((created nil))
    (dolist (key keys)
      (unless (gethash key (spatial-indexes graph))
        (%spatial-index-for graph (car key) (cdr key))
        (setf created t)))
    (when created (save-spatial-index-roots graph))))

(defun %stale-spatial-indexes (graph)
  "GRAPH's spatial indexes whose persisted precision differs from the one
their slot option declares, as (OWNER SLOT PERSISTED DECLARED) lists; the
shared half of INSTALL-SPATIAL-INDEXES and its memory-graph twin
(GH #66).  The registry is :SYNCHRONIZED, so its lock is held for the
whole MAPHASH: the keys are collected first and the declarations
resolved outside, so nothing that can signal (%CHECK-SPATIAL-PRECISION)
or re-enter runs under it, and a caller's REGENERATE, which remhashes
and re-adds its key, never mutates the table under MAPHASH."
  (let ((entries '()) (stale '()))
    (maphash (lambda (key idx)
               (push (cons key (spatial-index-precision idx)) entries))
             (spatial-indexes graph))
    (dolist (e entries (nreverse stale))
      (destructuring-bind (key . persisted) e
        (let ((declared (%declared-spatial-precision (car key) (cdr key))))
          (when (and declared (not (eql declared persisted)))
            (push (list (car key) (cdr key) persisted declared) stale)))))))
