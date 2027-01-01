(in-package :graph-db)

;;;; General ordered secondary index (:INDEX slot option / DEF-INDEX).
;;;; See docs/general-index-design.md for the full design.
;;;;
;;;; This is ":UNIQUE minus enforcement": a duplicate-free composite
;;;; (canonical-value . node-id) ordered map maintained on the commit APPLY path,
;;;; supporting EQUALITY lookup AND ascending RANGE scans.  It reuses the view
;;;; composite-key codec and rides the ordered-map seam (MAKE-VIEW-SKIP-LIST), so
;;;; it is backend-agnostic -- skip list or B+ tree per the graph's :INDEX-BACKEND,
;;;; and a MEM-SKIP-LIST on a memory-graph -- with NO hash-table special case
;;;; (unlike :UNIQUE, whose memory backend is an equality-only hash; an ordered
;;;; index needs order on every backend, for range).
;;;;
;;;; Unlike :UNIQUE there is:
;;;;   * no enforcement (no VALIDATE pass -- an ordered index never rejects),
;;;;   * no :ORIGIN/scope partitioning,
;;;;   * MANY ids per value (a non-unique slot): a value is one prefix in the map,
;;;;     retrieved by range-scanning [(value +null-key+) (value +max-key+)].

;;; ---------------------------------------------------------------------------
;;; Spec resolution: the :INDEX / DEF-INDEX spec -> a CANONICALIZER (type-as-hint)
;;; ---------------------------------------------------------------------------

(defun %resolve-index-canonicalizer (spec)
  "Resolve an index SPEC to a 1-arg CANONICALIZER applied to the slot value before
keying, or NIL for identity.  T (plain :INDEX t) -> NIL; a symbol / #'fn / lambda
form -> that function (case-fold etc.).  Mirrors :UNIQUE's resolver, minus the
hash-test (the ordered map keys by LESS-THAN, not a hash)."
  (cond
    ((or (null spec) (eq spec t))                 nil)
    ((functionp spec)                             spec)
    ((and (consp spec) (eq (car spec) 'function)) (fdefinition (cadr spec)))
    ((and (consp spec) (eq (car spec) 'lambda))   (coerce spec 'function))
    ((symbolp spec)                               (fdefinition spec))
    (t (error "Invalid :INDEX spec ~S" spec))))

(defun %resolve-index-canonicalizers (spec arity)
  "SPEC -> a list of ARITY canonicalizers (NIL = identity).  A POSITIONAL list
applies element I to component I, and must supply exactly ARITY entries --
signalled rather than silently truncated/padded, since a wrong count is
exactly the \"no error, wrong results\" class of bug this index chases
elsewhere (GH #107).  Anything else (T, NIL, a bare symbol, #'FN, or a
LAMBDA form) is a single spec applying to component 0 only, with every
other component defaulting to identity -- the single-slot / single-function
backward-compatible form every existing caller uses.

#'FN reads as (FUNCTION FN) and a LAMBDA form as (LAMBDA ...) -- both are
conses, so \"is it a cons?\" cannot distinguish a positional list from a
single function designator; excluding those two heads is what does."
  (if (and (consp spec) (not (member (car spec) '(function lambda))))
      (progn
        (unless (= (length spec) arity)
          (error ":CANONICALIZE list ~S has ~D entries, need exactly ~D ~
                   (one per indexed slot)" spec (length spec) arity))
        (loop for i from 0 below arity
              collect (%resolve-index-canonicalizer (nth i spec))))
      (cons (%resolve-index-canonicalizer spec)
            (make-list (max 0 (1- arity)) :initial-element nil))))

;;; ---------------------------------------------------------------------------
;;; Per-class descriptors (MOP introspection over the :INDEX slot option)
;;; ---------------------------------------------------------------------------

;; %INDEXED-SLOT-OWNER-NAME lives in node-class.lisp (it is shared with the
;; spatial maintenance path in transactions.lisp, which loads before this file).

(defun class-indexed-slots (class)
  "List of (SLOT-NAME OWNER-NAME SPEC) for CLASS's :INDEX effective slots; NIL for a
class with none (the common case).  SPEC is the raw :INDEX value (T or a
canonicalizer)."
  (when (class-finalized-p class)
    (loop for s in (class-slots class)
          for spec = (indexed-p s)
          when spec
          collect (list (slot-definition-name s)
                        (%indexed-slot-owner-name class (slot-definition-name s))
                        spec))))

;;; ---------------------------------------------------------------------------
;;; DEF-INDEX: declarative registry (mirror the #49 DEF-VIEW registry).  A DEF-INDEX
;;; adds an ordered index on (OWNER . SLOT) that need NOT be marked :INDEX on the
;;; slot; it is unioned with the MOP :INDEX slots in CLASS-SECONDARY-INDEX-DESCRIPTORS
;;; so apply / rebuild / restore all cover it.
;;; ---------------------------------------------------------------------------

(defvar *schema-index-metadata* (make-hash-table)
  "graph-name (symbol) -> list of INDEX-SPECs (newest first): the declarative
DEF-INDEX registry, reconciled at open by INSTALL-SECONDARY-INDEXES.")

(defun %normalize-slots (slot-or-list)
  "A slot designator as a list.  A bare symbol becomes a 1-list, so single-slot
and multi-slot share one code path (GH #107)."
  (if (listp slot-or-list) slot-or-list (list slot-or-list)))

(defstruct (index-spec (:constructor make-index-spec))
  owner-name slot-names graph-name canonicalize name)

(defun %spec-identity (owner-name slot-names name)
  "A declaration's identity: (OWNER . NAME) when named, (OWNER . SLOT-NAMES)
otherwise (GH #139, #140).

⚠ Naming exists for one reason: A MACRO THAT EMITS SPECS ON A CALLER'S BEHALF
CANNOT NAME WHAT A PREVIOUS VERSION OF ITSELF EMITTED.  Retraction keyed by
slot-names therefore cannot express \"this declaration changed shape\" for a
generated spec -- the old shape is exactly the history the new macro does not
carry.  A name is stable across that change, so re-declaring it REPLACES,
whatever the slots became.

Unnamed declarations keep slot-name identity, so everything written before this
change behaves as it did: two unnamed indexes on one owner with different slot
lists are two DIFFERENT indexes and both stay live, which is the legitimate
multi-index case.  A name is a symbol and SLOT-NAMES a list, so the two
identity spaces cannot collide under EQUAL."
  (cons owner-name (or name slot-names)))

(define-condition schema-withdrawal-matched-nothing (warning)
  ((kind       :initarg :kind       :reader swmn-kind)
   (owner      :initarg :owner      :reader swmn-owner)
   (graph-name :initarg :graph-name :reader swmn-graph-name)
   (name       :initarg :name       :reader swmn-name)
   (slots      :initarg :slots      :reader swmn-slots))
  (:report
   (lambda (c s)
     (format s "~(~A~) withdrawal~@[ on ~S~] in ~S matched nothing~
                ~@[ -- :NAME ~S~]~@[ -- slots ~S~].~:[~;  If the ~
                declaration was emitted by a macro, its name is interned ~
                in THAT package: write it package-qualified (GH #152).~]"
             (swmn-kind c) (swmn-owner c) (swmn-graph-name c)
             (swmn-name c) (swmn-slots c) (and (swmn-name c) t)))))

(defun %withdrawn-p (withdrawn kind owner graph-name name slots)
  "WITHDRAWN, after warning SCHEMA-WITHDRAWAL-MATCHED-NOTHING when it is
NIL.  The one exit of every UNDEF-* macro (GH #152): a withdrawal that
matched nothing used to be indistinguishable from one that succeeded,
and the commonest cause -- a :NAME read in another package than the one
the declaration was emitted in -- shows up as some later test looking
wrong.  The UNREGISTER-* functions stay silent and boolean for a caller
who wants idempotent withdrawal."
  (unless withdrawn
    (warn 'schema-withdrawal-matched-nothing
          :kind kind :owner owner :graph-name graph-name
          :name name :slots slots))
  withdrawn)

(defun index-spec-identity (spec)
  (%spec-identity (index-spec-owner-name spec) (index-spec-slot-names spec)
                  (index-spec-name spec)))

(defun register-index-spec (spec)
  "Phase 1: record SPEC, REPLACING any spec of the same identity in place.

Replacing rather than pushing is what stops the table growing one entry per
EVALUATION: a long-lived image that reloads schema paid for every reload
forever, and this table is scanned linearly (GH #139, #140)."
  (let* ((g (index-spec-graph-name spec))
         (id (index-spec-identity spec))
         (existing (gethash g *schema-index-metadata*))
         (hit (find id existing :key #'index-spec-identity :test #'equal)))
    (setf (gethash g *schema-index-metadata*)
          (if hit (substitute spec hit existing) (cons spec existing))))
  spec)

(defun unregister-index-spec (owner-name graph-name &key slot-names name)
  "Withdraw the DEF-INDEX declaration identified by (OWNER . NAME) or (OWNER .
SLOT-NAMES).  Returns T if one was withdrawn.

Withdrawing something never declared is a no-op, not an error: a macro that
clears before declaring must not have to know whether it ran before."
  (let* ((id (%spec-identity owner-name (%normalize-slots slot-names) name))
         (existing (gethash graph-name *schema-index-metadata*))
         (hit (find id existing :key #'index-spec-identity :test #'equal)))
    (when hit
      (setf (gethash graph-name *schema-index-metadata*) (remove hit existing))
      t)))

(defun %registered-index-specs (graph)
  "DEF-INDEX specs registered for GRAPH, de-duped by identity, newest-wins.

REGISTER-INDEX-SPEC now replaces in place, so the table is already unique; the
de-dupe stays so a table populated by an older build still resolves."
  (let ((seen (make-hash-table :test 'equal)) (result '()))
    (dolist (spec (gethash (graph-name graph) *schema-index-metadata*))
      (let ((k (index-spec-identity spec)))
        (unless (gethash k seen)
          (setf (gethash k seen) t)
          (push spec result))))
    (nreverse result)))

(defun %index-spec-declared-p (owner-name slot-names graph)
  "True when some LIVE declaration covers (OWNER-NAME . SLOT-NAMES) for GRAPH --
a registered DEF-INDEX spec, or the owner class's own MOP :INDEX slots.  The
sidecar is reconciled against this at open.

⚠ FAILS SAFE TOWARDS KEEPING.  When the owner class cannot be found or is not
yet finalized we answer T, because dropping an index that IS declared is a
regression while keeping one that is not is merely today's behaviour.  Positive
evidence is required to drop, never the absence of evidence to keep."
  (or (find-if (lambda (s)
                 (and (eq (index-spec-owner-name s) owner-name)
                      (equal (index-spec-slot-names s) slot-names)))
               (%registered-index-specs graph))
      (let ((class (find-class owner-name nil)))
        (cond ((or (null class) (not (class-finalized-p class))) t)
              (t (and (find slot-names (class-indexed-slots class)
                            :key (lambda (d) (%normalize-slots (first d)))
                            :test #'equal)
                      t))))))

(defun %slot-present-p (class slot-name)
  (and (find slot-name (class-slots class) :key #'slot-definition-name) t))

(defun %applicable-index-descriptors (class graph)
  "(slot-names owner spec) descriptors from the DEF-INDEX registry applying to
CLASS: owner is CLASS or an ancestor (subtype IS-A) and every slot in
SLOT-NAMES exists in CLASS.  SLOT-NAMES is the full list from the spec --
truncating it to its first element here (as Task 3 did) is the multi-slot
trap: a 3-slot DEF-INDEX would key on its first slot only (GH #107)."
  (when (class-finalized-p class)
    (loop for spec in (%registered-index-specs graph)
          for owner = (index-spec-owner-name spec)
          for slot-names = (index-spec-slot-names spec)
          when (and (subtypep (class-name class) owner)
                    (every (lambda (s) (%slot-present-p class s)) slot-names))
          collect (list slot-names owner (index-spec-canonicalize spec)))))

(defun class-secondary-index-descriptors (class graph)
  "All (slot-names owner spec) descriptors for CLASS: its MOP :INDEX effective
slots plus the DEF-INDEX definitions applicable to it, de-duped by
(owner . slot-names) (MOP first).  SLOT-NAMES is always a list here --
%NORMALIZE-SLOTS wraps a MOP slot's bare name -- so every downstream
consumer (write path, query path) sees one uniform shape regardless of
origin (GH #107).  This is the single input to maintenance (apply / rebuild)."
  (let ((seen (make-hash-table :test 'equal)) (result '()))
    (dolist (d (append (class-indexed-slots class)
                       (%applicable-index-descriptors class graph)))
      (let* ((slot-names (%normalize-slots (first d)))
             (k (cons (second d) slot-names)))
        (unless (gethash k seen)
          (setf (gethash k seen) t)
          (push (list slot-names (second d) (third d)) result))))
    (nreverse result)))

;;; ---------------------------------------------------------------------------
;;; The index + the graph's registry
;;; ---------------------------------------------------------------------------

(defstruct (slot-index (:constructor %make-slot-index))
  owner-name slot-names canonicalizers
  ;; The backing ordered map: a heap skip-list / B+ tree on an on-disk graph, a
  ;; MEM-SKIP-LIST on a memory-graph -- always ordered (needed for range).  Keyed
  ;; by the flat composite (v1 ... vn id) under %INDEX-COMP-LESSP, arity-aware
  ;; since Task 4 (GH #107).  NIL on the transient read-side index
  ;; %OVERLAY-ONLY-INDEX makes (GH #416): the walkers read it as empty.
  skip-list)

(defun %index-head-key (arity)
  "Lower sentinel key for an index of ARITY value components (GH #107)."
  (append (make-list arity :initial-element +min-sentinel+) (list +null-key+)))

(defun %index-tail-key (arity)
  "Upper sentinel key for an index of ARITY value components (GH #107)."
  (append (make-list arity :initial-element +max-sentinel+) (list +max-key+)))

;; MAKE-SECONDARY-SKIP-LIST does not go through MAKE-VIEW-SKIP-LIST: that
;; generic is shared with real views, which must stay on REDUCE-COMP-LESSP /
;; REDUCE-EQUAL (GH #107) -- moving it would silently change every view's
;; ordering too.  Dispatch here is its own generic, specializing the same way
;; (GRAPH default, MEMORY-GRAPH-MIXIN override) so an index skip-list gets
;; %INDEX-COMP-LESSP / %INDEX-EQUAL on both backends without touching the view
;; path.  Both methods live here (not in memory-graph.lisp, which loads before
;; this file) since they need %INDEX-COMP-LESSP et al., defined below.
(defgeneric make-secondary-skip-list (graph arity)
  (:documentation "The ordered map backing a secondary index of ARITY value
components -- a flat (v1 ... vn id) composite under %INDEX-COMP-LESSP /
%INDEX-EQUAL.  Follows *INDEX-BACKEND* on an on-disk graph and returns a
MEM-SKIP-LIST on a memory-graph.  At ARITY 1 this orders identically to the
pre-Task-4 REDUCE-COMP-LESSP map, so an existing single-slot index reopens
with no rebuild (GH #107).")
  (:method ((graph graph) arity)
    (make-heap-index (graph-index-backend graph) (indexes graph)
                     '%index-comp-lessp
                     :head-key (%index-head-key arity)
                     :tail-key (%index-tail-key arity)
                     :key-equal '%index-equal
                     :key-serializer '%index-key-serialize
                     :key-deserializer '%index-key-deserialize))
  (:method ((graph memory-graph-mixin) arity)
    (make-mem-skip-list
     :key-equal '%index-equal
     :key-comparison '%index-comp-lessp
     :value-equal 'equal
     :head-key (%index-head-key arity)
     :head-value nil
     :tail-key (%index-tail-key arity)
     :tail-value nil
     :duplicates-allowed-p nil)))

(defun %open-secondary-skip-list (graph address arity
                                  &optional (backend :skip-list))
  "Reopen an on-disk secondary index of ARITY value components at ADDRESS with
BACKEND's opener, on %INDEX-COMP-LESSP.  ARITY is accepted for signature
symmetry with MAKE-SECONDARY-SKIP-LIST; the persisted head/tail nodes already
carry their serialized keys, so reopening does not need to rebuild sentinels
from it (GH #107)."
  (declare (ignore arity))
  (open-heap-index backend :address address :heap (indexes graph)
                   :comparison '%index-comp-lessp
                   :key-equal '%index-equal
                   :key-serializer '%index-key-serialize
                   :key-deserializer '%index-key-deserialize))

;;; Ordering for a flat index key (v1 ... vn id): every component but the last
;;; compares with LESS-THAN, the trailing node id with KEY-VECTOR<.  At n=2 this
;;; is exactly REDUCE-COMP-LESSP, which is what lets an existing single-slot
;;; index reopen under it without a rebuild (GH #107).  Keys of unequal length
;;; are tolerated -- the shorter sorts first -- so a prefix bound works.

(defun %index-comp-lessp (key1 key2)
  "True when KEY1 sorts before KEY2.  See the comment above for the contract."
  (let ((n1 (length key1))
        (n2 (length key2)))
    (loop for a in key1
          for b in key2
          for i from 0
          do (if (and (= i (1- n1)) (= i (1- n2)))
                 (return (key-vector< a b))
                 (cond ((less-than a b) (return t))
                       ((key-equal a b))
                       (t (return nil))))
          finally (return (< n1 n2)))))

(defun %index-equal (key1 key2)
  "Key equality matching %INDEX-COMP-LESSP: components by EQUAL, trailing id by
EQUALP.  At n=2 this is exactly REDUCE-EQUAL."
  (let ((n1 (length key1))
        (n2 (length key2)))
    (and (= n1 n2)
         (loop for a in key1
               for b in key2
               for i from 0
               always (if (= i (1- n1)) (equalp a b) (key-equal a b))))))

(defun %index-value-lessp (a b)
  "Lexicographic order for two VALUE-only component lists (no trailing id), by
LESS-THAN per component; a strict prefix sorts before its extension.  The
count index's key order (count-index.lisp), where there is no id to anchor
the %INDEX-COMP-LESSP last-position special case (GH #107).  Not a range
bound's order: there a prefix stands for its extensions (IX-MAP, GH #413)."
  (loop for x in a
        for y in b
        do (cond ((less-than x y) (return t))
                 ((key-equal x y))
                 (t (return nil)))
        finally (return (< (length a) (length b)))))

;;; ---------------------------------------------------------------------------
;;; Index key codec (GH #107)
;;; ---------------------------------------------------------------------------
;;; VIEW-KEY-SERIALIZE / VIEW-KEY-DESERIALIZE (views.lisp) hard-code a
;;; 2-element (value id) key -- SECOND is spliced in raw as the id, so a 3+
;;; element flat index key (v1 ... vn id) signals a TYPE-ERROR.  Views and
;;; :UNIQUE stay on that pair, byte-for-byte, untouched; this is the index's
;;; own pair.  At arity 1 it delegates outright (byte-identical output, no
;;; rebuild for an existing on-disk single-slot index).  At arity >= 2 the
;;; value tuple (v1 ... vn) is SERIALIZEd as one list behind +INDEX-TUPLE+, a
;;; marker the deserializer checks first -- without it, a serialized list is
;;; ambiguous between "the tuple's values" and "the arity-1 value happens to
;;; be a list" (the case VIEW-KEY-DESERIALIZE already handles via its general,
;;; non-+STRING+ branch).
;;;
;;; VIEW-KEY-SERIALIZE's CONCATENATE builds an unspecialized (VECTOR T), which
;;; DESERIALIZE / VIEW-KEY-DESERIALIZE's own (ARRAY (UNSIGNED-BYTE 8))
;;; parameter declarations reject outside of safety-0 code -- invisible in
;;; production because a serialized key is always written to and re-read from
;;; the mmap heap before it is next deserialized, never round-tripped in
;;; memory.  A codec test round-trips in memory with no heap in between, so
;;; %INDEX-KEY-SERIALIZE always returns a genuinely (UNSIGNED-BYTE 8)-typed
;;; array (COERCE / CONCATENATE with that result type), which satisfies the
;;; declaration either way and costs nothing on the disk path.

(defun %index-key-serialize (key)
  "Serialize flat index KEY, (v1 ... vn id), to a byte vector.  N=1 delegates
to VIEW-KEY-SERIALIZE outright (byte-identical, including its +STRING+ fast
path).  N>=2 is ID ++ +INDEX-TUPLE+ ++ SERIALIZE of (v1 ... vn) as one list."
  (let ((vals (butlast key)))
    (if (= (length vals) 1)
        (coerce (view-key-serialize key) '(simple-array (unsigned-byte 8) (*)))
        (let ((id (car (last key))))
          (concatenate '(simple-array (unsigned-byte 8) (*))
                       id (list +index-tuple+) (serialize vals))))))

(defun %index-key-deserialize (array)
  "Inverse of %INDEX-KEY-SERIALIZE.  Returns (VALUES key length).  +INDEX-TUPLE+
right after the 16-byte id means an N>=2 value tuple follows; anything else
(including the +STRING+ fast path) is VIEW-KEY-DESERIALIZE's arity-1 shape,
so a list-valued single component still comes back as one component, not a
tuple."
  (declare (type (array (unsigned-byte 8)) array))
  (if (and (> (length array) 16) (= (aref array 16) +index-tuple+))
      (let ((id (make-array 16 :element-type '(unsigned-byte 8))))
        (dotimes (i 16) (setf (aref id i) (aref array i)))
        (multiple-value-bind (vals length) (deserialize (subseq array 17))
          (values (append vals (list id)) (+ 17 length))))
      (view-key-deserialize array)))

(defun %index-key (six value)
  "The canonical component list for query VALUE against SIX: per-position
canonicalizer applied, +NULL-COMPONENT+ substituted for a null component.  At
arity 1, VALUE is SIX's one component as-is (even list-valued -- e.g. a
list-valued single slot); at arity > 1, VALUE is a list of up to SIX's arity
components, left-to-right.  NIL only when the given components are all null
AND they cover the FULL arity -- nothing is stored under an all-null tuple.
A SHORTER all-null prefix is a real query: the write side stores a null
component as +NULL-COMPONENT+, so rows do sit under it.  Gating on the given
components alone conflated the two and lost those rows (the query-side mirror
of %INDEX-TUPLE-KEY, GH #107)."
  (let* ((arity (length (slot-index-slot-names six)))
         (vals (if (= arity 1) (list value) value)))
    (multiple-value-bind (key any)
        (%canonical-components vals (slot-index-canonicalizers six))
      (when (or any (< (length vals) arity)) key))))

(defun %canonical-components (vals cans)
  "VALS as index components: +NULL-COMPONENT+ for a NIL, else the value
through its position's canonicalizer in CANS, a list with NIL where
none applies.  Second value true when any component was non-null.  The
one loop behind %INDEX-TUPLE-KEY, %INDEX-KEY, %COUNT-TUPLE and
%COUNT-QUERY-KEY (GH #363)."
  (let ((any nil))
    (values (loop for v in vals
                  for i from 0
                  collect (cond ((null v) +null-component+)
                                (t (setf any t)
                                   (let ((c (nth i cans)))
                                     (if c (funcall c v) v)))))
            any)))

(defun %index-tuple-key (six node)
  "The value components of NODE's key for SIX: per-position canonicalizer
applied, +NULL-COMPONENT+ substituted for a null component so the row stays
findable by a prefix scan of its populated parts.  NIL only when EVERY
component is null -- nothing to index (the write-side mirror of
%INDEX-KEY, GH #107)."
  (multiple-value-bind (key any)
      (%canonical-components
       (mapcar (lambda (s) (slot-value node s)) (slot-index-slot-names six))
       (slot-index-canonicalizers six))
    (when any key)))

(defun %tuple-indexable-p (node slot-names)
  "True unless some component of NODE's SLOT-NAMES tuple is a real geometry
value -- geometry is the spatial index's domain, not this one's.  Unlike
%INDEXABLE-VALUE-P, a null component does NOT fail this gate: a tuple with a
null component is still indexed, via +NULL-COMPONENT+ in %INDEX-TUPLE-KEY
(GH #107)."
  (notany (lambda (s) (geometryp (slot-value node s))) slot-names))

;;; Backend-agnostic ops over the ordered map (VALUE = the canonical key).

(defun %index-bounds (six value prefix)
  "Low/high range-cursor bounds (as VALUES) for VALUE -- a canonical
component list from %INDEX-KEY, or a bare scalar at arity 1 -- against SIX.

Full arity: [VALUE+NULL-KEY, VALUE+MAX-KEY], an exact-tuple window (the
pre-Task-7 hardcoded pair).  Fewer components with PREFIX T:
[VALUE, VALUE padded with +MAX-SENTINEL+ per missing slot, +MAX-KEY+],
matching every stored tuple with VALUE as a leading prefix -- the low bound
needs no padding, since a shorter key already sorts below any longer key
sharing it (%INDEX-COMP-LESSP).  Fewer components with PREFIX NIL, or MORE
than the arity regardless of PREFIX, signals: a wrong-length value is
otherwise indistinguishable from an intended prefix and would silently
return a superset -- silent-wrong-answer is this project's dominant defect
class (GH #107)."
  (let* ((vals (if (listp value) value (list value)))
         (arity (length (slot-index-slot-names six)))
         (n (length vals)))
    (cond ((= n arity)
           (values (append vals (list +null-key+))
                   (append vals (list +max-key+))))
          ((and prefix (< n arity))
           (values vals
                   (append vals
                           (make-list (- arity n)
                                      :initial-element +max-sentinel+)
                           (list +max-key+))))
          (t (error 'query-precondition-error
                    :reason (format nil "Index on ~S has arity ~D; got ~D ~
value(s)~:[~; -- pass :PREFIX T for a prefix scan~]"
                                    (slot-index-slot-names six) arity n
                                    (< n arity)))))))

(defun ix-lookup (six key &key prefix)
  "List of node-ids whose indexed tuple matches KEY, the canonical component
list from %INDEX-KEY: an exact match when KEY supplies SIX's full arity, or --
with PREFIX T -- a range scan when KEY supplies fewer, matching every stored
tuple that starts with KEY.  NIL if none.  Bounds via %INDEX-BOUNDS (GH #107)."
  (let ((sl (slot-index-skip-list six)))
    (when sl                      ; no map: a transient index (GH #416)
      (multiple-value-bind (lo hi) (%index-bounds six key prefix)
        (let ((cur (make-range-cursor sl lo hi))
              (ids '()))
          (loop for node = (cursor-next cur :eoc) until (eql node :eoc)
                do (push (car (last (%sn-key node))) ids))
          (nreverse ids))))))

(defun ix-put (six key id)
  "Enter node ID under canonical tuple KEY (SIX's full-arity component list).
The composite skip-list key is (v1 ... vn id) -- id last, read back by
IX-LOOKUP / IX-MAP via (CAR (LAST ...)); the skip-node VALUE is unused --
store NIL, not the raw id byte array (which SERIALIZE cannot round-trip)."
  (add-to-skip-list (slot-index-skip-list six) (append key (list id)) nil))

(defun ix-remove (six key id)
  "Remove node ID's entry under canonical tuple KEY (that composite key only)."
  (remove-from-skip-list (slot-index-skip-list six) (append key (list id))))

(defun ix-map (six fn &key start end)
  "Call FN with (KEY ID) for every entry with START <= key <= END, in
ascending order; KEY is the component list, id excluded.  Open-ended when
START/END is NIL.  START/END are tuples -- full arity, or fewer components
(a range endpoint may always be a prefix, no :PREFIX flag needed, unlike an
equality IX-LOOKUP) -- but never MORE than the arity, which signals.

A short tuple is a prefix bound on EITHER end, whether or not the other
bound is given: START stands for its first extension and END for its
last, so :END '(\"d\") takes every (\"d\" ...) row.  One range cursor
on every path makes that so by construction: the bounds come from
%INDEX-BOUNDS with PREFIX T (START's low bound, END's high bound, padded
with the max sentinels), and a missing bound is the index's own head or
tail sentinel key.  Before GH #413 a single bound filtered a full scan
with %INDEX-VALUE-LESSP, under which a strict prefix sorts BEFORE its
extensions, so the two paths disagreed on a short END (GH #107, #413)."
  (let* ((sl (slot-index-skip-list six))
         (arity (length (slot-index-slot-names six)))
         (lo (if start
                 (%index-bounds six start t)
                 (%index-head-key arity)))
         (hi (if end
                 (nth-value 1 (%index-bounds six end t))
                 (%index-tail-key arity)))
         ;; No map: a transient index (GH #416).
         (cur (and sl (make-range-cursor sl lo hi))))
    (when cur
      (loop for node = (cursor-next cur :eoc) until (eql node :eoc)
            do (funcall fn (butlast (%sn-key node))
                        (car (last (%sn-key node))))))))

(defun %own-index-candidates (ov six key)
  "The transaction's own live nodes whose tuple in SIX starts with KEY,
the caller to check each.  Filed under SIX's definition: a transient SIX
is a new one at each read (GH #416, #658)."
  (let ((owner (slot-index-owner-name six))
        (slots (slot-index-slot-names six))
        (depth (length key)))
    (remove-if
     #'deleted-p
     (%own-filed ov (list* :index owner depth
                           (slot-index-canonicalizers six) slots)
                 (key-hash-form key)
                 (lambda () (make-hash-table :test 'equal))
                 (lambda (n)
                   (when (and (typep n owner) (%tuple-indexable-p n slots))
                     (let ((k (%index-tuple-key six n)))
                       (when (<= depth (length k))
                         (key-hash-form (subseq k 0 depth))))))))))

(defun overlay-index-members (ov six &key key prefix start end)
  "The open transaction's own live nodes that SIX indexes, as
\(COMPOSITE . NODE) pairs -- COMPOSITE the (v1 ... vn id) key the index
would hold for NODE -- restricted to those whose tuple equals KEY (or
starts with it, with PREFIX) or lies in [START, END], in the index's
own order (GH #408, spec §4.3).  OV is a TX-OVERLAY (tx-overlay.lisp).
The range is IX-MAP's: the composite against the padded cursor bounds
each given bound would set, so a short END takes its extensions here
too, with one bound or both (GH #413).  Trap: a range walks the write
set; only KEY is filed (GH #658)."
  (let* ((owner (slot-index-owner-name six))
         (slots (slot-index-slot-names six))
         (lo (and start (%index-bounds six start t)))
         (hi (and end (nth-value 1 (%index-bounds six end t))))
         (out '()))
    (flet ((in-range-p (c)
             (and (or (null lo) (not (%index-comp-lessp c lo)))
                  (or (null hi) (not (%index-comp-lessp hi c))))))
      (dolist (n (if key
                     (%own-index-candidates ov six key)
                     (overlay-live-nodes ov)))
        (when (and (typep n owner) (%tuple-indexable-p n slots))
          (let* ((k (%index-tuple-key six n))
                 (c (and k (append k (list (id n))))))
            (when (and k
                       (if key
                           (if prefix
                               (and (<= (length key) (length k))
                                    (key-equal key
                                               (subseq k 0 (length key))))
                               (key-equal key k))
                           (in-range-p c)))
              (push (cons c n) out))))))
    (sort out #'%index-comp-lessp :key #'car)))

(defun ix-count (six)
  "Number of live entries in SIX."
  (let ((cur (make-cursor (slot-index-skip-list six))) (n 0))
    (loop for node = (cursor-next cur :eoc) until (eql node :eoc) do (incf n))
    n))

(defun %ix-step (function six key id)
  "IX-PUT or IX-REMOVE, FUNCTION, now or in the plan that is being made,
which refuses a key that SIX cannot hold."
  (when (planning-p)
    (let ((place (list :index (slot-index-owner-name six)
                       (slot-index-slot-names six))))
      (if (eq function 'ix-put)
          (check-index-entry (slot-index-skip-list six)
                             (append key (list id)) nil place)
          (check-entry-order key place))))
  (plan-or-do function six key id))

(defun %slot-index-for (graph descriptor)
  "Get-or-create the (empty) SLOT-INDEX for DESCRIPTOR = (slot owner spec),
keyed by (owner . slot-names) in GRAPH's registry.  Resolves SPEC to one
canonicalizer per slot (positional list, or a single spec applying to
component 0 -- see %RESOLVE-INDEX-CANONICALIZERS) on creation and builds
the ordered map on the graph's backend."
  (destructuring-bind (slot-name owner-name spec) descriptor
    (let* ((reg (or (secondary-indexes graph)
                    (setf (secondary-indexes graph)
                          (make-hash-table :test 'equal
                                           #+sbcl :synchronized #+sbcl t
                                           #+ccl :shared #+ccl t
                                           #+graph-db-ecl-sync-hash :synchronized
                                           #+graph-db-ecl-sync-hash t))))
           (slot-names (%normalize-slots slot-name))
           (key (cons owner-name slot-names))
           (canonicalizers (%resolve-index-canonicalizers
                             spec (length slot-names))))
      (or (gethash key reg)
          (let ((six (%make-slot-index
                      :owner-name owner-name :slot-names slot-names
                      :canonicalizers canonicalizers)))
            (setf (slot-index-skip-list six)
                  (make-secondary-skip-list graph (length slot-names)))
            (values (setf (gethash key reg) six) t))))))

(defun %slot-index-for-write (graph descriptor)
  "%SLOT-INDEX-FOR on the commit path.  An index a first write creates
is whole from its first entry, so the root sidecar names it at once:
named only at the close, it is missing from the file an unclean close
leaves (GH #520).  Trap: a build by scan uses %SLOT-INDEX-FOR and
writes the file when it is done, never before."
  (multiple-value-bind (six created-p) (%slot-index-for graph descriptor)
    (when created-p (save-secondary-index-roots graph))
    six))

;;; ---------------------------------------------------------------------------
;;; Maintenance (APPLY, post-durability, journal-replayable -- no enforcement)
;;; ---------------------------------------------------------------------------

(defun %ix-claim (node graph)
  "Index NODE's indexed slot values (create / new value of an update)."
  (dolist (d (class-secondary-index-descriptors (class-of node) graph))
    (let ((slot-names (first d)))
      ;; Gate BEFORE %SLOT-INDEX-FOR so a geometry component never creates an
      ;; ordered index (it is the spatial index's; %TUPLE-INDEXABLE-P skips
      ;; it).  A null component does NOT gate here -- %INDEX-TUPLE-KEY still
      ;; indexes the row, under +NULL-COMPONENT+ (GH #107).
      (when (%tuple-indexable-p node slot-names)
        (let* ((six (%slot-index-for-write graph d))
               (key (%index-tuple-key six node)))
          (when key (%ix-step 'ix-put six key (id node))))))))

(defun %ix-release (node graph)
  "Remove NODE's indexed slot values (delete / old value of an update)."
  (dolist (d (class-secondary-index-descriptors (class-of node) graph))
    (let ((slot-names (first d)))
      (when (%tuple-indexable-p node slot-names)
        (let* ((six (%slot-index-for-write graph d))
               (key (%index-tuple-key six node)))
          (when key (%ix-step 'ix-remove six key (id node))))))))

(defgeneric apply-tx-write-to-secondary-indexes (write graph)
  (:method (write graph) (declare (ignore write graph)) nil))

(defmethod apply-tx-write-to-secondary-indexes ((write tx-create) graph)
  (%ix-claim (node write) graph))

(defmethod apply-tx-write-to-secondary-indexes ((write tx-update) graph)
  (%ix-release (old-node write) graph)
  (unless (deleted-p (node write))
    (%ix-claim (node write) graph)))

;; tx-delete is a tx-update subclass; the node is marked deleted -> release only.
(defmethod apply-tx-write-to-secondary-indexes ((write tx-delete) graph)
  (%ix-release (old-node write) graph)
  (%ix-release (node write) graph))

(defun apply-tx-writes-to-secondary-indexes (writes graph)
  (dolist (write writes) (apply-tx-write-to-secondary-indexes write graph)))

;;; ---------------------------------------------------------------------------
;;; Rebuild on open (fallback when there is no sidecar to reopen from)
;;; ---------------------------------------------------------------------------

(defun %graph-has-indexed-slots-p (graph)
  "Cheap guard so a graph with no :INDEX slots and no DEF-INDEX declarations
pays nothing at open.  The DEF-INDEX arm is not optional: there is no MOP
surface for a tuple, so EVERY multi-slot index is DEF-INDEX-only and a
MOP-only guard silently makes REBUILD/REGENERATE a no-op for it.  Mirrors
%GRAPH-HAS-UNIQUE-SLOTS-P (unique-constraint.lisp) (GH #107)."
  (or (dolist (nt (all-node-types graph) nil)
        (let* ((name (if (node-type-p nt) (node-type-name nt) nt))
               (c (and name (ignore-errors (find-class name nil)))))
          (when (and c (class-finalized-p c) (class-indexed-slots c))
            (return t))))
      (and (%registered-index-specs graph) t)))

(defun rebuild-secondary-indexes (graph)
  "(Re)populate the secondary indexes by scanning live nodes once, off the commit
path (at open).  The fallback when there is no sidecar to reopen from (fresh graph,
or a crash before the roots were saved).  Past GRAPH's gate: it takes no
lock of its own (GH #10119)."
  (with-store-gate (graph)
    (%rebuild-secondary-indexes graph)))

(defun %rebuild-secondary-indexes (graph)
  (when (%graph-has-indexed-slots-p graph)
    (let ((*graph* graph))
      (flet ((index-node (node)
               (unless (deleted-p node)
                 (dolist (d (class-secondary-index-descriptors (class-of node) graph))
                   (let ((slot-names (first d)))
                     (when (%tuple-indexable-p node slot-names)
                       (let* ((six (%slot-index-for graph d))
                              (key (%index-tuple-key six node)))
                         (when key (ix-put six key (id node))))))))))
        (map-vertices #'index-node graph)
        ;; Past the liveness test, as commit maintenance is (GH #630).
        (map-edges #'index-node graph :include-deleted-p t)))))

;;; ---------------------------------------------------------------------------
;;; Durable persistence -- ON-DISK backend (each index is a persistent heap ordered
;;; map; save its root address in a sidecar at CLOSE, reopen at OPEN -- no node scan.
;;; Mirrors the unique-index sidecar.  Memory-backend image dump/load is a follow-up.
;;; ---------------------------------------------------------------------------

(defun secondary-index-root-file (location)
  (format nil "~A/secondary-indexes.dat" location))

(defun save-secondary-index-roots (graph)
  "Persist the on-disk secondary indexes' roots (owner slot-names address
backend-tag).  No-op with no heap (memory) or no indexes.  Called at
CLOSE-GRAPH.  The canonicalizer is NOT stored (a function is not
serializable); it is re-resolved from the owner class's live :INDEX spec on
reopen -- only the address+backend are needed to reopen the ordered map."
  (when (and (indexes graph) (secondary-indexes graph))
    (let ((roots '()))
      (maphash (lambda (k six)
                 (declare (ignore k))
                 (when (and (slot-index-skip-list six)
                            (view-index-p (slot-index-skip-list six)))
                   (push (list (slot-index-owner-name six)
                               (slot-index-slot-names six)
                               (view-index-address (slot-index-skip-list six))
                               (view-index-backend-tag (slot-index-skip-list six)))
                         roots)))
               (secondary-indexes graph))
      (%atomic-cl-store roots (secondary-index-root-file (location graph))))))

(defun %owner-slot-canonicalizer (owner-name slot-names graph)
  "Resolve the ARITY (LENGTH SLOT-NAMES) canonicalizers for (OWNER-NAME .
SLOT-NAMES) from the owner class's live :INDEX spec, or from a matching
DEF-INDEX spec registered for GRAPH; a list of ARITY NILs if neither is
found.  Used on reopen to re-associate a persisted index with its live spec
(a canonicalizer is a function, not serializable, so it is re-resolved, not
stored).

The MOP :INDEX branch only fires when SLOT-NAMES is genuinely single-slot
(arity 1) -- a slot's :INDEX option is inherently single-slot, so at arity >
1, matching just (FIRST SLOT-NAMES) with no arity check would find an
UNRELATED single-slot :INDEX declaration that merely shares its first slot's
name, and return THAT slot's canonicalizer instead of the composite's.  The
SIX was originally built (at write time, not reopen) with the composite's own
canonicalizer(s) via %RESOLVE-INDEX-CANONICALIZERS, so that mismatch would
silently reopen the index keying with different canonicalizers than the ones
that wrote the entries on disk -- missed matches, no error (GH #107).  The
MOP branch is wrapped in LIST (not left as a bare function-or-NIL) so a found
D short-circuits the OR even when its canonicalizer is identity -- otherwise
an identity match and a genuine non-match would be indistinguishable to OR."
  (let ((arity (length slot-names)))
    (or (when (= arity 1)
          (let ((c (ignore-errors (find-class owner-name nil))))
            (when (and c (class-finalized-p c))
              (let ((d (find (first slot-names) (class-indexed-slots c)
                             :key #'first)))
                (when d (list (%resolve-index-canonicalizer (third d))))))))
        (let* ((matchp (lambda (s)
                         (and (eq (index-spec-owner-name s) owner-name)
                              (equal (index-spec-slot-names s) slot-names))))
               (spec (find-if matchp (%registered-index-specs graph))))
          (when spec
            (%resolve-index-canonicalizers
             (index-spec-canonicalize spec) arity)))
        (make-list arity :initial-element nil))))

(defun restore-secondary-index-roots (graph)
  "Reopen the on-disk secondary indexes from the sidecar -- no node scan.  Returns T
if a sidecar was present (caller skips REBUILD-SECONDARY-INDEXES); NIL to fall back
to rebuild (a fresh graph, or an unreadable sidecar).  The canonicalizer is
re-resolved from the owner class's live :INDEX spec.

An unreadable sidecar falls back to rebuild rather than failing the open
(GH #63), mirroring RESTORE-SPATIAL-INDEX-ROOTS -- nodes remain
authoritative, so REBUILD-SECONDARY-INDEXES reconstructs the truth.
Returns T on a successful restore, including the empty case: a graph with
no secondary indexes declared saves an empty list, which must still count
as restored rather than trigger a spurious rebuild.

The guard spans the per-record DESTRUCTURING-BIND loop, not just the RESTORE:
a sidecar can deserialize cleanly and still hold a record shape this build does
not know (the record grew a slot-names list on #107), and an unexpected shape
must degrade to rebuild like any other unreadable sidecar, not fail OPEN-GRAPH."
  (let ((file (secondary-index-root-file (location graph))))
    (when (probe-file file)
      (let ((ok (handler-case
                    (let ((records (cl-store:restore file))
                          (reg (or (secondary-indexes graph)
                                   (setf (secondary-indexes graph)
                                         (make-hash-table
                                          :test 'equal
                                          #+sbcl :synchronized #+sbcl t
                                          #+ccl :shared #+ccl t
                                          #+graph-db-ecl-sync-hash :synchronized
                                          #+graph-db-ecl-sync-hash t)))))
                      ;; The file drops a record before the loop
                      ;; below frees its pages (GH #520).
                      (%drop-retired-roots
                       file records
                       (lambda (r)
                         (not (%index-spec-declared-p
                               (first r) (%normalize-slots (second r))
                               graph))))
                      (dolist (r records t)
                        (destructuring-bind (owner stored-slot address
                                             &optional (backend :skip-list)) r
                          ;; STORED-SLOT is a bare symbol in a sidecar written
                          ;; before #107 (multi-slot lists did not exist yet);
                          ;; normalise so both eras share this one path.
                          (let ((slot-names (%normalize-slots stored-slot)))
                            ;; ⚠ RECONCILE AGAINST THE LIVE SCHEMA (GH #139,
                            ;; #140).  Maintenance is SPEC-driven
                            ;; (CLASS-SECONDARY-INDEX-DESCRIPTORS, "the single
                            ;; input to maintenance") while this restore is
                            ;; SIDECAR-driven.  Those agreed only while specs
                            ;; could never go away.  Reopening a withdrawn
                            ;; index would leave one that is no longer
                            ;; maintained, is re-saved at close, and can still
                            ;; be READ -- INDEX-LOOKUP takes its slot names
                            ;; from the caller.  A stale index that answers
                            ;; queries is worse than the useless-but-correct
                            ;; one retraction was meant to remove.
                            (if (%index-spec-declared-p owner slot-names
                                                        graph)
                                (setf (gethash (cons owner slot-names) reg)
                                      (%make-slot-index
                                       :owner-name owner
                                       :slot-names slot-names
                                       :canonicalizers
                                       (%owner-slot-canonicalizer
                                        owner slot-names graph)
                                       :skip-list
                                       (%open-secondary-skip-list
                                        graph address
                                        (length slot-names)
                                        backend)))
                                ;; Withdrawn/re-shaped: this open is the
                                ;; safe moment -- nothing can be mid-read
                                ;; -- so reclaim the orphaned pages
                                ;; instead of stranding them (GH #147).
                                (handler-case
                                    (let ((stale (%open-secondary-skip-list
                                                  graph address
                                                  (length slot-names)
                                                  backend)))
                                      (delete-view-index stale)
                                      (log:info "reclaimed retired index ~
~A.~A (GH #147)" owner slot-names))
                                  (error (e)
                                    (warn "could not reclaim retired ~
index ~A.~A: ~A" owner slot-names e))))))))
                  (error (e)
                    (warn "Secondary index sidecar ~A is unreadable (~A); ~
rebuilding from live nodes, which are authoritative."
                          file e)
                    nil))))
        ;; A partial restore leaves part of the registry populated.  Left in
        ;; place on purpose: those indexes were reopened from valid addresses,
        ;; and the caller's REBUILD repopulates them idempotently (IX-PUT keys
        ;; by the whole composite) while creating the rest -- clearing them
        ;; would strand their heap pages.
        ok))))

(defun regenerate-secondary-indexes (graph)
  "Drop every on-disk secondary index and rebuild it on GRAPH's CURRENT
:INDEX-BACKEND, persisting the new backend tags.  The parallel of REGENERATE-
ALL-VIEWS / REGENERATE-UNIQUE-INDEXES / REBUILD-SPATIAL-INDEX for an in-place
backend switch.  REBUILD then INSTALL, the same pair OPEN-GRAPH runs:
REBUILD repopulates from the nodes, INSTALL recreates a DEF-INDEX whose
owner has no live node.  Without INSTALL a declared-but-empty index would
be dropped outright, and %REQUIRE-INDEX reads that as \"declared, empty\"
-- empty results, no error (GH #107).  Commits to GRAPH wait meanwhile."
  (with-commits-held-off (graph)
    (when (secondary-indexes graph)
      (maphash (lambda (k six)
                 (declare (ignore k))
                 (let ((sl (slot-index-skip-list six)))
                   (when (and sl (view-index-p sl)) (delete-view-index sl))))
               (secondary-indexes graph))
      (clrhash (secondary-indexes graph)))
    (rebuild-secondary-indexes graph)
    (install-secondary-indexes graph)
    (save-secondary-index-roots graph)
    ;; The count maps move to the new backend with them and their roots
    ;; are re-saved; the maps they replace retire to CLOSE-GRAPH (#361).
    (rebuild-count-indexes graph)
    (save-count-index-roots graph))
  graph)

;;; ---------------------------------------------------------------------------
;;; DEF-INDEX build + open-time install (Phase 2, mirror INSTALL-VIEWS)
;;; ---------------------------------------------------------------------------

;; NOTINLINE: a test counts the builds by swapping it (CLAUDE.md traps).
(declaim (notinline %build-index-for-spec))
(defun %build-index-for-spec (graph spec)
  "Create and fully populate the ordered index for a DEF-INDEX SPEC by scanning
OWNER's nodes (and subclasses).  SLOT-NAMES is passed through whole --
unwrapping it to (FIRST ...) here was the multi-slot trap: %SLOT-INDEX-FOR
would re-wrap a bare symbol into a 1-list and silently key a 3-slot spec on
its first slot only (GH #107).  The geometry gate and key build are wrapped
in one IGNORE-ERRORS, matching this function's pre-existing tolerance for a
legacy node whose slot(s) predate the DEF-INDEX (the scan path only; the
live commit-apply path in %IX-CLAIM does not need this)."
  (let* ((owner (index-spec-owner-name spec))
         (slot-names (index-spec-slot-names spec))
         (six (%slot-index-for
               graph (list slot-names owner (index-spec-canonicalize spec))))
         (*graph* graph))
    (flet ((index-node (node)
             (unless (deleted-p node)
               (let ((key (ignore-errors
                           (and (%tuple-indexable-p node slot-names)
                                (%index-tuple-key six node)))))
                 (when key (ix-put six key (id node)))))))
      ;; OWNER may be a mix-in over both kinds (GH #631).
      (map-nodes-inheriting #'index-node graph owner))
    six))

(defun %ensure-index-built (graph spec)
  "Build SPEC's index unless it already exists in GRAPH's registry
(idempotent).  A build writes the root sidecar then, not at the close:
after an unclean close the index's root is still known (GH #520)."
  (let ((key (cons (index-spec-owner-name spec) (index-spec-slot-names spec))))
    (unless (and (secondary-indexes graph) (gethash key (secondary-indexes graph)))
      (prog1 (%build-index-for-spec graph spec)
        (save-secondary-index-roots graph)))))

(defun %indexed-slot-specs (graph)
  "An INDEX-SPEC for each ordered :INDEX slot of GRAPH's node types; a
geometry slot's index is the spatial one (GH #600)."
  (loop for name in (all-node-types graph)
        for class = (ignore-errors (find-class name nil))
        when (and class (class-finalized-p class))
          append (loop with geometry = (node-geometry-index-slots class)
                       for (slot owner spec) in (class-indexed-slots class)
                       unless (member slot geometry)
                         collect (make-index-spec :owner-name owner
                                                  :slot-names (list slot)
                                                  :canonicalize spec))))

(defun install-secondary-indexes (graph)
  "Phase 2 (mirror INSTALL-VIEWS): build any DEF-INDEX registered for GRAPH that is
missing from its registry -- one defined before the graph opened, or added since the
last close -- and any :INDEX slot missing so, one made an index since the
last close (GH #600).  Scans only for the missing, so a normal reopen (sidecar
restored all) does no work.  Called at open right after the restore-or-rebuild."
  (dolist (spec (%indexed-slot-specs graph))
    (%ensure-index-built graph spec))
  (dolist (spec (%registered-index-specs graph))
    (%ensure-index-built graph spec)))

(defmacro def-index (owner-class slot graph-name &key canonicalize name)
  "Declare an ordered secondary index on OWNER-CLASS.SLOT in GRAPH-NAME (spanning
OWNER-CLASS's subclasses).  Declarative and idempotent like DEF-VIEW: it registers
the index and, if the graph is already open, builds it now; otherwise INSTALL-
SECONDARY-INDEXES builds it at open (an index may thus be declared before its graph
exists).  :CANONICALIZE is an optional 1-arg function (symbol / #'fn / lambda form)
applied to the value before keying -- e.g. STRING-DOWNCASE for a case-insensitive
index.  Query with INDEX-LOOKUP / INDEX-RANGE / MAP-INDEX.

Unlike the (slot :index t) slot option, DEF-INDEX need not touch the class
definition.  SLOT may also be a list of slot names for a composite /
multi-slot (tuple) index, keyed left to right (GH #107).  Re-evaluating
an unchanged DEF-INDEX is a no-op; to adopt a changed :CANONICALIZE, force a rebuild
with REGENERATE-SECONDARY-INDEXES."
  `(ensure-index ',owner-class ',slot ',graph-name
                 :canonicalize ,(when canonicalize `',canonicalize)
                 :name ',name))

(defun ensure-index (owner-class slots graph-name &key canonicalize name)
  "Runtime twin of DEF-INDEX (GH #378): declare an ordered secondary
index on OWNER-CLASS's SLOTS (a slot name or a list) in GRAPH-NAME from
data, building it now if the graph is open: commits to it wait meanwhile.
Idempotent; returns the INDEX-SPEC.  The macro expands to this."
  (let ((spec (make-index-spec :owner-name owner-class
                               :slot-names (%normalize-slots slots)
                               :graph-name graph-name
                               :name name
                               :canonicalize canonicalize)))
    ;; Both, or a commit between makes the index, empty, and no build
    ;; follows (GH #10061).
    (let ((g (lookup-graph graph-name)))
      (with-commits-held-off (g)
        (register-index-spec spec)
        (when g (%ensure-index-built g spec))))
    spec))

(defmacro undef-index (owner-class graph-name &key slots name)
  "Withdraw a DEF-INDEX declaration, by :NAME or by :SLOTS:

  (undef-index owner :my-graph :name idx-key)
  (undef-index owner :my-graph :slots (a b))

Both are keywords rather than mirroring DEF-INDEX's positional SLOT, because a
graph name IS a keyword here -- a positional form could not tell a slot list
from a graph without guessing, and guessing wrong is silent.

Warns SCHEMA-WITHDRAWAL-MATCHED-NOTHING when nothing matches (GH #152).
This withdraws the DECLARATION; the index structure it built is dropped at
the next open, when the sidecar is reconciled against the live schema
(RESTORE-SECONDARY-INDEX-ROOTS), and its heap pages are reclaimed at that
same open (GH #147) -- deliberately deferred, never freed mid-image."
  `(%withdrawn-p (unregister-index-spec ',owner-class ',graph-name
                                        :slot-names ',slots :name ',name)
                 :index ',owner-class ',graph-name ',name ',slots))

;;; ---------------------------------------------------------------------------
;;; Query API -- all resolve node ids in the PASSED graph (wrong-graph discipline).
;;; ---------------------------------------------------------------------------

(defun %secondary-index-lookup (graph class-name slot-name)
  "The SLOT-INDEX covering CLASS-NAME.SLOT-NAME, or NIL if none has been CREATED yet.
An index rooted at an ancestor of CLASS-NAME covers it (subtype IS-A).  NB: a
declared index's SIX may not exist yet (e.g. every tuple seen so far was
all-null, or the class simply has no live nodes), so NIL here does NOT mean
the slot is unindexed -- see %SLOT-INDEX-DECLARED-P.  SLOT-NAME may be a bare
symbol or an already-normalized list -- both resolve (GH #107)."
  (let ((reg (secondary-indexes graph))
        (slot-names (%normalize-slots slot-name)))
    (when reg
      (or (gethash (cons class-name slot-names) reg)
          (let ((class (ignore-errors (find-class class-name nil))))
            (when class
              (loop for c in (%finalized-precedence-list class)
                    for k = (cons (class-name c) slot-names)
                    for hit = (and (typep c 'node-class) (gethash k reg))
                    when hit return hit)))))))

(defun %slot-index-declared-p (class-name slot-name)
  "True if CLASS-NAME declares SLOT-NAME as an :INDEX slot (effective, so inherited
:INDEX from an ancestor counts).  Distinguishes a declared-but-empty index (no
struct created yet) from a genuinely unindexed slot.  SLOT-NAME may be a bare
symbol or an already-normalized list.  Only matches at arity 1 -- a slot's
:INDEX option is inherently single-slot, so an undeclared multi-slot
combination that merely shares its first element with an unrelated :INDEX
slot must not be misreported as declared here (GH #107)."
  (let ((class (ignore-errors (find-class class-name nil)))
        (slot-names (%normalize-slots slot-name)))
    (and class (class-finalized-p class)
         (= (length slot-names) 1)
         (find (first slot-names) (class-indexed-slots class) :key #'first)
         t)))

(defun %def-index-declared-p (graph class-name slot-name)
  "True if a DEF-INDEX registered for GRAPH covers CLASS-NAME.SLOT-NAME (owner is
CLASS-NAME or an ancestor).  SLOT-NAME may be a bare symbol or an already-
normalized list (GH #107)."
  (let ((slot-names (%normalize-slots slot-name)))
    (and (ignore-errors (find-class class-name nil))
         (some (lambda (spec)
                 (and (equal (index-spec-slot-names spec) slot-names)
                      (subtypep class-name (index-spec-owner-name spec))))
               (%registered-index-specs graph)))))

(defun %require-index (graph class-name slot-name)
  "The SLOT-INDEX for CLASS-NAME.SLOT-NAME.  Returns NIL when the slot is a declared
index (via :INDEX or DEF-INDEX) but no entries exist yet (a legitimately empty
result); signals only when the slot is not indexed at all (a programming error)."
  (let* ((slot-names (%normalize-slots slot-name))
         (six (%secondary-index-lookup graph class-name slot-names)))
    (cond (six six)
          ((or (%slot-index-declared-p class-name slot-names)
               (%def-index-declared-p graph class-name slot-names))
           nil)                                             ; declared, empty
          ;; A caller's error, typed so a server can tell it from a
          ;; defect (GH #286).
          (t (error 'query-precondition-error
                    :reason (format nil "No secondary index on ~S.~S in ~S"
                                    class-name slot-name
                                    (graph-name graph)))))))

(defun %overlay-only-index (graph class-name slot-name)
  "A SLOT-INDEX for the declared index on CLASS-NAME.SLOT-NAME with no
backing map: owner, slots and canonicalizers from the class's descriptor,
which is all OVERLAY-INDEX-MEMBERS needs; the IX- walkers read it as
empty.  NIL when no descriptor matches (GH #416)."
  (let ((class (ignore-errors (find-class class-name nil)))
        (slot-names (%normalize-slots slot-name)))
    (when class
      (let ((d (find slot-names
                     (class-secondary-index-descriptors class graph)
                     :key #'first :test #'equal)))
        (when d
          (%make-slot-index
           :owner-name (second d) :slot-names (first d)
           :canonicalizers (%resolve-index-canonicalizers
                            (third d) (length (first d)))))))))

(defun %index-for-read (graph class-name slot-name)
  "The SLOT-INDEX a read of CLASS-NAME.SLOT-NAME walks: %REQUIRE-INDEX's,
or -- when that is NIL (declared, nothing committed yet) and the open
transaction has writes to show -- a transient one with no backing map,
so the overlay half of the read still runs (GH #416).  NIL when there
is nothing to read on either side; signals as %REQUIRE-INDEX does."
  (or (%require-index graph class-name slot-name)
      (and (current-overlay graph)
           (%overlay-only-index graph class-name slot-name))))

(defun %index-hit-p (six node key &optional prefix)
  "True when NODE, as resolved -- at a read snapshot, possibly an older
version -- still carries KEY in SIX: the whole tuple, or its first
components under PREFIX.  Membership is released when a write is applied,
not when the version it indexed is reaped, so an entry can name a node
whose version at the snapshot held another value (GH #345)."
  (let ((k (%index-tuple-key six node)))
    (and k
         (if prefix
             (and (>= (length k) (length key))
                  (key-equal (subseq k 0 (length key)) key))
             (key-equal k key)))))

(defun %subclass-only (six class-name)
  "CLASS-NAME when it is a strict subclass of SIX's owner, whose index
also holds the owner's other subclasses' nodes; else NIL (GH #585)."
  (unless (eq class-name (slot-index-owner-name six))
    class-name))

(defun %refuse-an-ancestors-index (class-name owners what slot-names)
  "Signal QUERY-PRECONDITION-ERROR unless CLASS-NAME is among OWNERS,
the classes owning a WHAT on SLOT-NAMES that covers it.  A read of
entries or counts carries no type to keep to CLASS-NAME (GH #585)."
  (when (and owners (not (member class-name owners)))
    (let ((owner (loop for c in (%finalized-precedence-list
                                 (find-class class-name))
                       when (member (class-name c) owners)
                         return (class-name c))))
      (error 'query-precondition-error
             :reason (format nil "~S reads ~S's ~A on ~S, whose entries ~
carry no type; read it through ~S, or declare one on ~S"
                             class-name owner what slot-names owner
                             class-name)))))

(defun %require-own-index (graph class-name slot-name)
  "Refuse CLASS-NAME when the index on CLASS-NAME.SLOT-NAME is an
ancestor's, declared and built or not (GH #585)."
  (let ((class (ignore-errors (find-class class-name nil)))
        (slot-names (%normalize-slots slot-name)))
    (when (and class (class-finalized-p class))
      (%refuse-an-ancestors-index
       class-name
       (loop for d in (class-secondary-index-descriptors class graph)
             when (equal (first d) slot-names) collect (second d))
       "index" slot-names))))

(defun index-lookup (graph class-name slot-name value
                     &key (collect-p t) prefix)
  "Nodes of CLASS-NAME (and subclasses) whose indexed slot(s) equal VALUE, via
the secondary index.  VALUE is a scalar for a single-slot index; for a
multi-slot index it is a list of component values, one per SLOT-NAME
position, left-to-right -- the full arity for an exact match, or fewer
components with PREFIX T for a scan of every tuple that starts with them (a
tuple with a null component is still findable this way -- see
%INDEX-TUPLE-KEY).  Signals if no index covers CLASS-NAME.SLOT-NAME.  Resolves
ids in GRAPH.  With COLLECT-P NIL, returns T as soon as one match is found
(GH #107).  Trap: through a subclass of the index's owner, the walk reads
every match of the owner's index and drops the other subclasses' (GH #585)."
  (let* ((*graph* graph)
         (six (%index-for-read graph class-name slot-name)))
    (when six                            ; NIL => declared but empty => no matches
      (let ((key (%index-key six value))
            (only (%subclass-only six class-name))
            (result '())
            ;; GH #408: the walk skips the open transaction's own ids;
            ;; its own matching nodes follow (spec §4.3).
            (ov (current-overlay graph)))
        (when key
          (dolist (id (ix-lookup six key :prefix prefix))
            (unless (and ov (overlay-effective-write ov id))
              (let ((node (%node-by-id id graph)))
                (when (and node (not (deleted-p node))
                           (or (null only) (typep node only))
                           (%index-hit-p six node key prefix))
                  (if collect-p
                      (push node result)
                      (return-from index-lookup t))))))
          (when ov
            (dolist (m (overlay-index-members ov six :key key
                                                     :prefix prefix))
              (when (or (null only) (typep (cdr m) only))
                (if collect-p
                    (push (cdr m) result)
                    (return-from index-lookup t))))))
        (when collect-p (nreverse result))))))

(defun map-index (fn graph class-name slot-name &key start end)
  "Call FN on each live node of CLASS-NAME (and subclasses) whose SLOT-NAME is in
[START,END] (inclusive; open-ended when NIL), in ascending value order.  START/
END are scalars for a single-slot index; for a multi-slot index each is a
tuple (list of component values) -- full arity, or fewer components, which
bound only on the components given: a short START begins at its first
extension and a short END ends after its last, so :END '(\"d\") includes
every (\"d\" ...) row, with or without a START (GH #107, #413).  Resolves
ids in GRAPH.  Trap: through a subclass of the index's owner, the walk
reads the owner's whole range and drops the other subclasses' (GH #585)."
  (let* ((*graph* graph)
         (six (%index-for-read graph class-name slot-name)))
    (when six                            ; NIL => declared but empty => nothing to map
      (let* ((skey (and start (%index-key six start)))
             (ekey (and end   (%index-key six end)))
             (only (%subclass-only six class-name))
             ;; GH #408: own ids are skipped in the walk and the
             ;; transaction's own members merged in at their keys, so
             ;; the ascending order holds (spec §4.3).
             (ov (current-overlay graph))
             (pending (and ov (remove-if-not
                               (lambda (m)
                                 (or (null only) (typep (cdr m) only)))
                               (overlay-index-members ov six :start skey
                                                             :end ekey)))))
        (flet ((emit-own-before (composite)
                 ;; Every pending own member sorting before COMPOSITE;
                 ;; all of them when COMPOSITE is NIL.
                 (loop while (and pending
                                  (or (null composite)
                                      (%index-comp-lessp
                                       (car (first pending)) composite)))
                       do (funcall fn (cdr (pop pending))))))
          (ix-map six
                  (lambda (key id)
                    (unless (and ov (overlay-effective-write ov id))
                      (let ((node (%node-by-id id graph)))
                        (when (and node (not (deleted-p node))
                                   (or (null only) (typep node only))
                                   (%index-hit-p six node key))
                          (emit-own-before (append key (list id)))
                          (funcall fn node)))))
                  :start skey :end ekey)
          (emit-own-before nil))))))

(defun index-range (graph class-name slot-name &key start end)
  "Nodes of CLASS-NAME (and subclasses) whose SLOT-NAME is in [START,END], ascending.
START/END are tuples for a multi-slot index -- see MAP-INDEX.  Resolves ids in
GRAPH."
  (let ((result '()))
    (map-index (lambda (node) (push node result)) graph class-name slot-name
               :start start :end end)
    (nreverse result)))

;;; ---------------------------------------------------------------------------
;;; Distinct-prefix walk and counts (GH #350).
;;;
;;; MAP-INDEX-PREFIXES reports each distinct leading prefix once by
;;; seek-and-skip: one range cursor per prefix, opened at the previous
;;; prefix's high bound (%INDEX-BOUNDS with PREFIX T), which sorts past
;;; every tuple sharing it.  Never IX-MAP's open-ended path (a full
;;; scan).  No lock of its own -- MAKE-RANGE-CURSOR / CURSOR-NEXT own
;;; locking per backend and nesting deadlocks on ECL (skip-list.lisp) --
;;; so a walk is not an atomic snapshot.  Spec: docs/superpowers/specs/
;;; 2026-09-07-claim-vocabulary-design.md §2.

(defun %ix-first (six lo hi &optional ov)
  "The first entry of SIX with LO <= key <= HI whose id has no effective
write under OV (any entry when OV is NIL), as (COMPONENTS . ID), or NIL.
One seek, and one step per own id skipped (GH #409)."
  (let ((cur (and (slot-index-skip-list six)   ; no map: GH #416
                  (make-range-cursor (slot-index-skip-list six) lo hi))))
    (when cur
      (loop for node = (cursor-next cur :eoc)
            until (eql node :eoc)
            do (let ((key (%sn-key node)))
                 (unless (and ov (overlay-effective-write
                                  ov (car (last key))))
                   (return (cons (butlast key) (car (last key))))))))))

(defun %ix-prefix-out (components arity)
  "The first ARITY of COMPONENTS, +NULL-COMPONENT+ read back as NIL."
  (loop for v in components
        repeat arity
        collect (if (eq v +null-component+) nil v)))

(defun %ix-check-prefix-walk (slot-name arity start)
  "The preconditions of a prefix walk, from the slot designator alone so
a declared index with no entries refuses a bad call as a full one does
(GH #359): ARITY within 1..N, START of at most ARITY components.
Returns N."
  (let ((n (length (%normalize-slots slot-name))))
    (unless (<= 1 arity n)
      (error 'query-precondition-error
             :reason (format nil "Index on ~S has arity ~D; cannot ~
walk prefixes of ~D" (%normalize-slots slot-name) n arity)))
    (let ((vals (if (listp start) start (list start))))
      (when (> (length vals) arity)
        (error 'query-precondition-error
               :reason (format nil "A :START of ~D component(s) for ~
a prefix walk at arity ~D" (length vals) arity))))
    n))

(defun %ix-start-key (six start arity)
  "START as the canonical key a walk at ARITY begins from; the head key
when START is NIL.  A NIL START and a NIL component are different
things: the first means the head, the second maps to +NULL-COMPONENT+.
A list START is always a component tuple, so on an arity-1 index whose
slot holds lists a list is not one value.  Canonicalizers apply
(%INDEX-KEY), so START is compared as the stored keys are.
%IX-CHECK-PREFIX-WALK has refused more than ARITY components."
  (let ((n (length (slot-index-slot-names six))))
    (if (null start)
        (%index-head-key n)
        (let ((vals (if (listp start) start (list start))))
          (or (%index-key six (if (= n 1) (first vals) vals))
              ;; Full arity, every component null: still a real prefix
              ;; here, unlike an equality lookup (GH #107).
              (make-list (length vals)
                         :initial-element +null-component+))))))

(defun map-index-prefixes (fn graph class-name slot-name
                           &key (arity 1) start)
  "Call FN with each distinct leading prefix of ARITY components held by
the index on CLASS-NAME.SLOT-NAME -- a list, NIL for a null component --
in index order, once each.  The prefixes are the STORED components: on
an index declared with :CANONICALIZE they are the canonical values, and
START is canonicalized the same way before the walk begins.  START (a
value, or a tuple of at most ARITY components) begins at the first
prefix at or after it.  K distinct prefixes cost K+1 seeks, the last
the terminating one, never a scan (GH #350).  A bad ARITY or START
signals QUERY-PRECONDITION-ERROR on an empty index too (GH #359).
Inside an open transaction the prefixes are those it will commit: the
walk skips its own ids and its own nodes' prefixes are merged in, each
once (GH #409).  CLASS-NAME must own the index: an entry carries no
type, so a subclass of its owner signals QUERY-PRECONDITION-ERROR
(GH #585).  Trap: membership is live and a walk is not an atomic
snapshot; resolve a prefix's nodes when a snapshot or a deletion
matters."
  (%ix-check-prefix-walk slot-name arity start)
  (%require-own-index graph class-name slot-name)
  (let* ((*graph* graph)
         (six (%index-for-read graph class-name slot-name)))
    (when six                   ; NIL => declared but empty => no prefixes
      (let ((n (length (slot-index-slot-names six))))
        (let* ((hi (%index-tail-key n))
               (lo (%ix-start-key six start arity))
               ;; GH #409: the own members at or past LO, in composite
               ;; order, merged in before each committed entry they
               ;; precede; EMITTED collapses a prefix seen from both.
               (ov (current-overlay graph))
               (pending (and ov (remove-if
                                 (lambda (m) (%index-comp-lessp (car m) lo))
                                 (overlay-index-members ov six))))
               (emitted nil))
          (labels ((emit (prefix)
                     (unless (key-equal prefix emitted)
                       (setf emitted prefix)
                       (funcall fn (%ix-prefix-out prefix arity))))
                   (emit-own-before (composite)
                     (loop while (and pending
                                      (or (null composite)
                                          (%index-comp-lessp
                                           (car (first pending)) composite)))
                           do (emit (subseq (car (pop pending)) 0 arity)))))
            (loop
              (let ((entry (%ix-first six lo hi ov)))
                (when (null entry) (return))
                (let ((prefix (subseq (car entry) 0 arity)))
                  (emit-own-before (append (car entry) (list (cdr entry))))
                  (emit prefix)
                  ;; Hop: PREFIX's high bound sorts past every tuple
                  ;; sharing it, so the next seek lands on the next
                  ;; prefix.
                  (setf lo (nth-value 1 (%index-bounds six prefix t))))))
            (emit-own-before nil)))))))

(defun index-count (graph class-name slot-name value &key prefix)
  "Number of entries in the index on CLASS-NAME.SLOT-NAME whose tuple
equals VALUE, or with PREFIX T starts with it; 0 when none.  Same VALUE
and PREFIX rules as INDEX-LOOKUP.  Entries, not live nodes; inside an
open transaction, the entries it will commit: its own ids are skipped
in the walk and its own matching nodes added (GH #350, #409).
CLASS-NAME must own the index, as in MAP-INDEX-PREFIXES (GH #585).
Trap: it is O(range size) -- a count of a large prefix walks every
entry under it."
  (%require-own-index graph class-name slot-name)
  (let* ((*graph* graph)
         (six (%index-for-read graph class-name slot-name)))
    (if (null six)
        0
        (let ((key (%index-key six value)))
          (if (null key)
              0                 ; an all-null full tuple matches nothing
              (multiple-value-bind (lo hi) (%index-bounds six key prefix)
                (let ((cur (and (slot-index-skip-list six) ; GH #416
                                (make-range-cursor
                                 (slot-index-skip-list six) lo hi)))
                      (ov (current-overlay graph))
                      (n 0))
                  (when cur
                    (loop for node = (cursor-next cur :eoc)
                          until (eql node :eoc)
                          unless (and ov (overlay-effective-write
                                          ov (car (last (%sn-key node)))))
                            do (incf n)))
                  (when ov
                    (incf n (length (overlay-index-members
                                     ov six :key key :prefix prefix))))
                  n)))))))

;;; ---------------------------------------------------------------------------
;;; Prolog surface -- index-backed GENERATOR predicates (GH #102).
;;;
;;; The index accelerated Lisp callers and was invisible to the query language,
;;; which is the surface most users reach for.  NODE-SLOT-VALUE/3 is a FILTER:
;;; it reads a slot off a node it has already been handed, so a query over an
;;; indexed slot had to generate candidates with IS-A/2 -- every instance of the
;;; class -- and test them one at a time, O(instances) against an O(log n) index
;;; that was already being maintained on every commit.
;;;
;;; ⚠ These GENERATE: they call CONT once per hit.  GEO-WITHIN/3 is the obvious
;;; template and the wrong one -- it filters bound arguments and calls CONT at
;;; most once.  FIND-WITHIN/3 (spatial-query.lisp) is the right model, and its
;;; trail discipline is copied verbatim: save the fill pointer, unify, call,
;;; undo, so a failure downstream backtracks cleanly into the next hit.
;;;
;;; ?NODE comes FIRST, matching every other generating predicate, rather than
;;; last as GH #102's sketch had it -- consistency inside the query language
;;; matters more than the sketch.
;;;
;;; An unindexed slot SIGNALS, inherited from %REQUIRE-INDEX rather than
;;; re-decided here: silence would make "no index" indistinguishable from "no
;;; matching rows", and a scan fallback would make the predicate's cost
;;; unpredictable.  A DECLARED but not-yet-built index is different and yields
;;; nothing, which is correct -- it genuinely has no rows.
;;; ---------------------------------------------------------------------------

(defun %prolog-index-bound (x)
  "A Prolog range bound: NIL for an unbound variable or an explicit NIL, else
the value.  MAP-INDEX already treats NIL as open-ended, so this surfaces that
convention rather than inventing a second one -- and it means a caller need not
know NIL is the sentinel: leaving the argument unbound says the same thing.
Without it an unbound ?START would deref to a variable struct and be handed to
the index as a key."
  (let ((v (var-deref x)))
    (if (var-p v) nil v)))

(def-global-prolog-functor find-by-slot/4 (?node ?class ?slot ?value cont)
  "Yield each node of ?CLASS (and its subclasses) whose indexed ?SLOT equals
?VALUE, via the secondary index.  ?CLASS may name a subclass of the class the
index is declared on -- it resolves to the owning index and yields ?CLASS's
nodes only (GH #585).  Signals if no index covers ?CLASS.?SLOT."
  (let ((node-var (var-deref ?node))
        (class (var-deref ?class))
        (slot (var-deref ?slot))
        (value (var-deref ?value)))
    (dolist (node (index-lookup *graph* class slot value))
      (let ((old-trail (fill-pointer *trail*)))
        (when (unify node-var node)
          (funcall cont))
        (undo-bindings old-trail)))))

(def-global-prolog-functor find-by-unique/4 (?node ?class ?slot ?value cont)
  "Yield the node of ?CLASS (or a subclass) holding ?VALUE under the
unique constraint on ?CLASS.?SLOT -- at most once -- via UNIQUE-LOOKUP.
?SLOT is a slot name or a DEF-UNIQUE slot list, ?VALUE then its
components.  Signals if nothing declares the constraint (GH #415)."
  (let ((node-var (var-deref ?node))
        (node (unique-lookup *graph* (var-deref ?class) (var-deref ?slot)
                             (var-deref ?value))))
    (when node
      (let ((old-trail (fill-pointer *trail*)))
        (when (unify node-var node)
          (funcall cont))
        (undo-bindings old-trail)))))

(def-global-prolog-functor find-slot-range/5 (?node ?class ?slot ?start ?end cont)
  "Yield each node of ?CLASS (and its subclasses) whose indexed ?SLOT lies in
[?START, ?END], inclusive, in ascending value order.  Either bound may be NIL
or left unbound for an open-ended range.  Signals if no index covers
?CLASS.?SLOT.

Streams through MAP-INDEX rather than INDEX-RANGE so a query that cuts early
does not materialise the whole range first."
  (let ((node-var (var-deref ?node))
        (class (var-deref ?class))
        (slot (var-deref ?slot))
        (start (%prolog-index-bound ?start))
        (end (%prolog-index-bound ?end)))
    (map-index (lambda (node)
                 (let ((old-trail (fill-pointer *trail*)))
                   (when (unify node-var node)
                     (funcall cont))
                   (undo-bindings old-trail)))
               *graph* class slot :start start :end end)))

;;; What EXPLAIN-GOALS says of the index predicates (design D3, GH
;;; #124): the index a literal class and slot name, or that the call
;;; signals, or that the choice waits for a value.
(flet ((index-declared-p (graph class slot)
         (handler-case (progn (%require-index graph class slot) t)
           (error () nil)))
       (unique-declared-p (graph class slot)
         (handler-case
             (progn (%unique-index-for-read graph class
                                            (%normalize-slots slot))
                    t)
           (error () nil))))
  (flet ((ordered (bound args graph)
           (declare (ignore bound))
           (destructuring-bind (node class slot &rest more) args
             (declare (ignore node more))
             (cond ((or (variable-p class) (variable-p slot))
                    "ordered index: class and slot by value at run time")
                   ((index-declared-p graph class slot)
                    (format nil "ordered index on ~A.~A" class slot))
                   (t (format nil "no index on ~A.~A: the call signals"
                              class slot)))))
         (unique (bound args graph)
           (declare (ignore bound))
           (destructuring-bind (node class slot &rest more) args
             (declare (ignore node more))
             (cond ((or (variable-p class) (variable-p slot))
                    "unique constraint: class and slot by value at run time")
                   ((unique-declared-p graph class slot)
                    (format nil "unique constraint on ~A.~A" class slot))
                   (t (format nil "no unique constraint on ~A.~A: the ~
call signals" class slot))))))
    (register-access-path 'find-by-slot/4 #'ordered)
    (register-access-path 'find-slot-range/5 #'ordered)
    (register-access-path 'find-by-unique/4 #'unique)))
