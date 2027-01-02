(in-package :graph-db)

;;; ===========================================================================
;;; Peer replication transport (WP-4 / WP-6 / WP-8).
;;;
;;; The network half of peer replication: a hub serves authority-scoped pulls to
;;; many devices; a device pulls its closed disclosable subgraph and applies it
;;; read-only.  Built ALONGSIDE -- never on top of -- the master/slave transport
;;; in transaction-streaming.lisp, which is left byte-for-byte as it is (design
;;; §1.3).  Reuses that file's framed-packet primitives verbatim
;;; (read-packet/write-packet, the 8-byte size framing, read/write-plist-packet,
;;; deserialize-tx-header-vector / deserialize-tx-write-vector).
;;;
;;; The full design record (v2) and the Branch A implementation plan live
;;; in the downstream application's repository.  PT-n tags point at the
;;; design's §12 pressure-test invariants.
;;;
;;; WIRE (peer-protocol v1).  Every entry is a self-size-framed packet; the type
;;; byte at offset 9 discriminates:
;;;   - peer-meta (#\M, 51 bytes, from transactions.lisp WP-0): origin-id, op-id,
;;;     lamport, op-class.  For op-class authored(0)/state-create(1) it is
;;;     followed by the ordinary tx packets ([tx-header][tx-write...]); the inner
;;;     tx machinery is reused unchanged.
;;;   - purge (#\U, below): a state-sync scope-exit -- a count then N*16-byte
;;;     node UUIDs (design §4/§7).
;;;   - plist (#\p): handshake, the :pull-end control marker, and the ack.
;;;
;;; OP CLASSES (design §4).  Branch A's pull ships only STATE-SYNC ops -- they
;;; assert current scope membership, are keyed by node UUID, are idempotent, are
;;; never deduped by op-id and never propagate back:
;;;   - state-create: a node currently in scope, shipped as a full create
;;;     (idempotent upsert by UUID -- so a re-pull simply refreshes it);
;;;   - purge: a node that LEFT scope, removed from the device (it still lives on
;;;     the hub).
;;; AUTHORED ops (op-id-deduped, cursor-advancing) are handled on the device
;;; apply side for forward-compat, but the cursor-resumed authored-op STREAM that
;;; emits them from the hub feed is a later increment (see PEER-PULL-PHASE);
;;; ongoing changes still converge here via membership reconciliation on each
;;; connection.
;;; ===========================================================================

(defvar *peer-protocol-version* 2
  "Peer wire protocol version, independent of *REPLICATION-PROTOCOL-VERSION*.

The wire-v2 contract, stated once: protocol 2 = v3 node heads +
package-qualified type-table names + store-scoped table +
:PEER-PROTOCOL-VERSION required in the device auth plist.  (GH #206)")

;;; ---------------------------------------------------------------------------
;;; Small encodings: ids on the plist channel, and the purge packet.
;;; ---------------------------------------------------------------------------

(defun peer-id->hex (id)
  "A 16-byte node/origin id as a 32-char lowercase hex string (plist-safe)."
  (peer-bytes->hex id))

(defun peer-hex->id (hex)
  "Inverse of PEER-ID->HEX: a 32-char hex string back to a 16-byte id vector."
  (let ((v (make-byte-vector 16)))
    (dotimes (i 16 v)
      (setf (aref v i)
            (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun peer-ids->string (ids)
  "Encode a list of 16-byte ids as one 32-chars-per-id hex string.  The plist
control channel only carries scalars (a list value trips PLIST-TOO-FANCY-ERROR),
so id lists ride as a single concatenated string."
  (apply #'concatenate 'string (mapcar #'peer-id->hex ids)))

(defun peer-string->ids (string)
  "Inverse of PEER-IDS->STRING: split a concatenated 32-hex-per-id STRING into a
list of 16-byte ids."
  (loop for start from 0 below (length string) by 32
        collect (peer-hex->id (subseq string start (+ start 32)))))

;;; ---------------------------------------------------------------------------
;;; The type table: (kind, id, name, supers), for non-Lisp peers.  A FROZEN EXTERNAL
;;; CONTRACT -- see PEER-TYPE-TABLE-STRING for the format and the strict parse rules.
;;;
;;; A TYPE-ID is an opaque uint16 on the wire and NO type NAME ever crosses it --
;;; a receiver resolves the raw id against its OWN schema (vertex.lisp).  A Lisp
;;; device gets away with that only because it evaluates the same schema.lisp; a
;;; Kotlin/SQLite peer cannot.  So the hub ships the mapping in the auth-ok plist.
;;; ---------------------------------------------------------------------------

(defun %peer-split (char string)
  "Split STRING on CHAR.  Empty fields are preserved, so a trailing separator
yields a trailing empty string (which the type-table format relies on: an empty
SUPERS field means \"roots directly at VERTEX/EDGE\")."
  (loop with start = 0
        for pos = (position char string :start start)
        collect (subseq string start (or pos (length string)))
        while pos
        do (setf start (1+ pos))))

(defparameter *peer-type-name-reserved-chars*
  '(#\, #\; #\Space #\" #\\ #\Newline #\Tab)
  "Characters a type-table NAME may not contain.  #\\, and #\\; are the field and record
separators; #\\Space separates the supers within their field; the rest are excluded
because they are what a non-Lisp consumer's tokenizer, string literal or line reader is
most likely to choke on.  A CL symbol name may contain ANY character (|escaped syntax|)
and DEF-VERTEX constrains nothing, so this is checked at ENCODE time -- see
PEER-TYPE-TABLE-STRING.")

(defun %peer-qualified-wire-name (symbol)
  "SYMBOL's wire name: downcased \"<package-name>:<symbol-name>\" (GH #201).
Package-qualifying is what lets two same-named types from different
packages share one wire table without colliding -- STRING-DOWNCASE is not
injective on the bare name alone, but the package is almost never the same
accident twice.  #\\: is not in *PEER-TYPE-NAME-RESERVED-CHARS*, so this
cannot itself introduce a delimiter collision (PEER-PARSE-TYPE-TABLE never
treats #\\: specially either)."
  (format nil "~(~A:~A~)"
          (package-name (symbol-package symbol))
          (symbol-name symbol)))

(defun %peer-type-direct-supers (name registered)
  "Downcased package-qualified names of NAME's nearest REGISTERED
superclasses.  LIST of strings, NIL when NAME roots directly at VERTEX/EDGE.
REGISTERED is an EQ hash-set of the registry's type symbols -- built by the
caller from the SAME REGISTRY-ENTRIES its rows come from, so SUPERS can never
name a type with no row (GH #216).

A LIST, not a single name: DEF-NODE-TYPE's docstring claims single
inheritance but does NOT enforce it -- it splices PARENT-TYPES straight into
DEFCLASS -- so (DEF-VERTEX M-SCANNER (M-SENSOR M-ASSET) ...) really does
define a type that IS an M-ASSET on the hub.  Emitting only the first parent
would drop M-SCANNER from a device's \"all m-assets\" closure while the hub
kept it:
silent, per-peer divergent wrong answers.

An UNREGISTERED direct superclass -- a plain CLOS mixin DEF-VERTEX/DEF-EDGE
never saw -- carries no wire meaning and is SPLICED OUT, replaced by ITS
nearest registered ancestors: a node type may inherit THROUGH a mixin from
a registered type, and dropping the mixin outright would break that chain
on the wire while %PEER-VALIDATE-TYPE-TABLE-ROWS stays strict (GH #216).

This CANNOT come from NODE-TYPE-PARENT-TYPE: that slot holds :VERTEX or
:EDGE -- the KIND, not the superclass (DEF-NODE-TYPE sets it from
(LAST1 PARENT-TYPES)).  The inheritance graph lives only in CLOS, never in
the persisted schema.  FIND-GRAPH-PARENT-CLASSES is also wrong here: it
returns TRANSITIVE ancestors, and we want the nearest parents so the
consumer can rebuild the closure itself."
  (let ((class (find-class name nil))
        (out '()))
    (when class
      (labels ((walk (c)
                 (dolist (super (class-direct-superclasses c))
                   (let ((sname (class-name super)))
                     (cond ((member sname '(vertex edge primitive-node node
                                            standard-object t)))
                           ((gethash sname registered)
                            (pushnew (%peer-qualified-wire-name sname) out
                                     :test #'string=))
                           ;; Unregistered mixin: splice in its own
                           ;; registered ancestors (GH #216).
                           (t (walk super)))))))
        (walk class))
      (nreverse out))))

(defun %peer-check-classes-loaded (rows graph)
  "Signal PEER-TYPE-CLASS-NOT-LOADED-ERROR unless every row's TYPE has a class
in this image; returns ROWS.  SUPERS comes from CLOS, so a registered type
with no loaded class emits an EMPTY field -- on the wire identical to a type
that roots at VERTEX/EDGE, which a device resolves the wrong way (GH #200).
The grammar cannot say \"unknown\" (a frozen contract, GH #199), so the
encoder refuses instead -- on the SCOPED path only: with GRAPH the rows are
that store's own schema and its supers-closure, so an unloaded class there
is that store's deployment fault, and the blast radius is its sessions.  An
unscoped, whole-image table stays tolerant, as before."
  (dolist (row rows rows)
    (let ((type (fifth row)))
      (unless (find-class type nil)
        (error 'peer-type-class-not-loaded-error
               :type type :graph-name (graph-name graph))))))

(defun %peer-type-label (type)
  "TYPE printed package-qualified, for an error an operator has to act on.  ~S
alone omits the package whenever the symbol is accessible in the ambient
*PACKAGE*, and under the image-level registry the types named in one of these
errors routinely come from different packages and different stores -- the
package is the whole discriminator (GH #186)."
  (let ((*package* (%registry-print-package)))
    (format nil "~S" type)))

(defun %peer-check-wire-name (name type what)
  "Signal unless NAME -- a name about to be emitted into the type table -- is
representable on the peer wire.  TYPE is the node-type SYMBOL whose row it came from and
WHAT names the field, so the error points at the schema element to fix.

The encoder is the ONLY possible defense.  A #\\, in a name splits it into two FIELDS
(the parser then throws); a #\\; splits it into two RECORDS, the first of which parses
SILENTLY as a bogus type.  Either way the table reaching a Kotlin/SQLite device is
corrupt and unrecoverable there, so a loud error on the hub is strictly better."
  (when (zerop (length name))
    (error "Node type ~A is UNREPRESENTABLE on the peer wire: its ~A is the ~
empty string.  The peer type table cannot encode it; rename the type."
           (%peer-type-label type) what))
  (let ((bad (find-if (lambda (c) (member c *peer-type-name-reserved-chars*)) name)))
    (when bad
      (error "Node type ~A is UNREPRESENTABLE on the peer wire: its ~A ~S ~
contains the reserved character ~S.  The peer type table is a delimited ~
external contract (see PEER-TYPE-TABLE-STRING); a name may not contain a ~
comma, a semicolon, a space, a double quote, a backslash, a newline or a ~
tab.  Rename the type."
             (%peer-type-label type) what name bad))))

(defun %peer-check-wire-id (id type)
  "Signal unless ID fits the type table's ID field.  The registry assigns
(UNSIGNED-BYTE 32) type-ids; the wire's ID field is (UNSIGNED-BYTE 16) and its
grammar is frozen (PEER-TYPE-TABLE-STRING), so this is the one place a
type-id is still narrowed.  The ENCODER must refuse -- emitting a row the
reference parser cannot read puts the failure on the device rather than on
the hub that produced it.  Widening the field is GH #199."
  (unless (typep id '(unsigned-byte 16))
    (error "Node type ~A is UNREPRESENTABLE on the peer wire: its type-id ~D ~
is outside 0..65535.  The peer type table's ID field is a frozen external ~
contract (see PEER-TYPE-TABLE-STRING) while the image registry assigns ~
32-bit ids, so a system with more than 65536 types of one parent kind cannot ~
replicate until the field is widened (GH #199)."
           (%peer-type-label type) id)))

(defun %peer-type-table-rows (registry)
  "REGISTRY's types as a list of (KIND-STRING ID NAME SUPERS TYPE): vertex
types then edge types, each sorted by type-id.  NAME and every SUPERS entry
are downcased PACKAGE-QUALIFIED names (%PEER-QUALIFIED-WIRE-NAME, GH #201);
TYPE is the node-type symbol, carried only so a validation error can name the
type the developer actually wrote (the emitted NAME is downcased and may be
the very thing at fault).

The rows are the IMAGE's type registry, not one graph's schema (D14, GH #186).
A type-id means one thing across every store in the system, so the ids are
globally meaningful and a device can resolve any id it may ever be sent.
Callers that hold a graph narrow the rows to that store's schema
(%PEER-GRAPH-SCOPED-ROWS -- the auth-ok path does, GH #206), so an
unrepresentable type name elsewhere in the image fails only unscoped
callers -- see %PEER-VALIDATE-TYPE-TABLE-ROWS.

SUPERS comes from CLOS, so a registered symbol whose class this image has not
loaded would emit an EMPTY supers field -- indistinguishable on the wire from
a type that really does root at VERTEX/EDGE.  The scoped (auth-ok) path
therefore REFUSES such a row (%PEER-CHECK-CLASSES-LOADED, GH #200); only an
unscoped whole-image table still emits it.  GH #195 is the same absence one
level down.  An UNREGISTERED CLOS mixin in the chain is spliced out of
SUPERS, its registered ancestors kept (GH #216)."
  ;; REGISTERED mirrors the rows' own source, so the SUPERS filter in
  ;; %PEER-TYPE-DIRECT-SUPERS can never disagree with the row set (GH #216).
  (let ((registered (make-hash-table :test 'eq)))
    (dolist (e (registry-entries registry))
      (setf (gethash (first e) registered) t))
    (flet ((rows-for (parent kind-string)
             ;; LOOP COLLECT, not REMOVE-IF-NOT: the latter may return the
             ;; registry's own list, which SORT would then destroy.
             (let ((entries (loop for e in (registry-entries registry)
                                  when (eq parent (second e)) collect e)))
               (loop for (type nil id) in (sort entries #'< :key #'third)
                     collect (list kind-string
                                   id
                                   (%peer-qualified-wire-name type)
                                   (%peer-type-direct-supers type registered)
                                   type)))))
      (append (rows-for :vertex "v") (rows-for :edge "e")))))

(defun %peer-graph-scoped-rows (rows graph)
  "ROWS (%PEER-TYPE-TABLE-ROWS output) filtered to the types actually
registered in GRAPH's own schema, PLUS the transitive SUPERS-closure of that
set: a row is DIRECT iff LOOKUP-NODE-TYPE-BY-NAME finds its TYPE symbol under
its KIND (:VERTEX/:EDGE) in GRAPH; a row is kept if it is direct or its NAME
is referenced (directly or transitively) by some kept row's SUPERS.  The
row's TYPE is already the type's real (non-keyword) symbol, so DIRECT-ness is
the identity lookup, never bare-name resolution (GH #190).

DEF-NODE-TYPE never requires a type's CLOS parent to be registered under the
same graph-name, so a child registered in graph B whose parent lives only in
graph A would otherwise survive scoping while the parent's row is dropped --
a dangling SUPERS reference the device's closure walk cannot resolve (GH
#206).  Closure completion fixes that.  It adds no meaningful disclosure: a
kept child's SUPERS already names its parents' qualified names, so shipping
the parent rows too tells a device nothing it could not already see."
  (let ((keep (make-hash-table :test 'equal)))
    (dolist (row rows)
      (destructuring-bind (kind id name supers type) row
        (declare (ignore id name supers))
        (when (lookup-node-type-by-name
               type (if (string= kind "v") :vertex :edge) :graph graph)
          (setf (gethash (third row) keep) t))))
    (loop for added = nil
          do (dolist (row rows)
               (when (gethash (third row) keep)
                 (dolist (super (fourth row))
                   (unless (gethash super keep)
                     (setf (gethash super keep) t)
                     (setf added t)))))
          while added)
    (remove-if-not (lambda (row) (gethash (third row) keep)) rows)))

(defun %peer-validate-type-table-rows (rows)
  "Signal if ROWS cannot be encoded unambiguously: an id outside the wire's
range, a name carrying a reserved character or empty, or two types emitting
the SAME name.  Returns ROWS.

Called on the SCOPED rows on the hub's auth-ok path (PEER-TYPE-TABLE-STRING
with a GRAPH argument): an unrepresentable type living in a store unrelated
to the session's graph no longer fails this connection at all, since it is
filtered out before this check ever sees it -- narrowing the blast radius
from every peer session in the image (GH #186) to sessions on stores that
actually hold the offending type.

STRING-DOWNCASE is NOT injective -- P-PERSON and |P-Person| are distinct
classes that would emit one name if only the symbol-name were on the wire.
Since #201 NAME is package-qualified (%PEER-QUALIFIED-WIRE-NAME), so two
same-named types in DIFFERENT packages now encode fine -- the pooled
image-level registry (GH #186) makes that the ordinary case, not the
exotic one.  A collision now fires only on RESIDUAL ambiguity: the full
qualified string still downcases alike, e.g. same package + P-PERSON /
|P-Person|, or two packages whose own names downcase alike.  A device would
then resolve one type-id's name to the other type's row.  Hence
%PEER-TYPE-LABEL: the error has to print the package or an operator cannot
tell the two apart, let alone find them.

Also signals if any row's SUPERS entry names no row in ROWS: a dangling
reference the device's closure walk cannot resolve.  After
%PEER-GRAPH-SCOPED-ROWS closure-completes (GH #206) this cannot fire from
scoping alone -- it is defense in depth against registry corruption (a
super pointing at a type this image never registered)."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (row rows)
      (destructuring-bind (kind id name supers type) row
        (declare (ignore kind))
        (%peer-check-wire-id id type)
        (%peer-check-wire-name name type "name")
        (dolist (super supers)
          (%peer-check-wire-name super type "superclass name"))
        (let ((other (gethash name seen)))
          (when other
            (error "Node types ~A and ~A are UNREPRESENTABLE together on the ~
peer wire: both emit the name ~S (STRING-DOWNCASE is not injective).  The peer ~
type table maps type-id -> name and a device cannot tell them apart.  The ~
table is the IMAGE's registry (GH #186), so these two need not share a schema ~
or even a store -- the packages above are what tells them apart.  Retire or ~
rename one; for a type with nodes on disk that is a store migration, not an ~
edit."
                   (%peer-type-label other) (%peer-type-label type) name))
          (setf (gethash name seen) type))))
    (dolist (row rows rows)
      (destructuring-bind (kind id name supers type) row
        (declare (ignore kind id))
        (dolist (super supers)
          (unless (gethash super seen)
            (error "Node type ~A's SUPERS entry ~S names no row in this ~
type table: a dangling reference the device's closure walk cannot resolve.  ~
Row ~S is the referencing type; ~S is the missing parent.  This should be ~
unreachable after %PEER-GRAPH-SCOPED-ROWS closure-completion (GH #206) -- ~
it signals only on registry corruption."
                   (%peer-type-label type) super name super)))))))

(defun peer-type-table-string (&optional (registry (ensure-type-registry))
                                graph)
  "Encode this IMAGE's type registry as ONE delimited string, for the plist
control channel.  A nested list would trip PLIST-TOO-FANCY-ERROR, so the table
rides as a single string -- the same dodge as PEER-IDS->STRING.

REGISTRY, not a graph (D14, GH #186): type-ids are image-level, so the table
names every type this system has assigned, not the subset one store happens to
instantiate.  Signals SYSTEM-DIRECTORY-REQUIRED when *SYSTEM-DIRECTORY* is
NIL, which no graph-owning image can be -- MAKE-GRAPH and OPEN-GRAPH both
refuse without one.

Optional GRAPH scopes the table to the types actually registered in that
GRAPH's own schema, PLUS the transitive SUPERS-closure of that set
(%PEER-GRAPH-SCOPED-ROWS) -- a type's CLOS parent need not be registered
under the same graph-name, so the closure keeps the table resolvable even
when a kept child's parent lives only in a different store.  Omitted, the
table stays whole-image (every existing direct caller keeps its prior
behaviour); the hub's auth-ok call site passes the session's graph so an
unrelated store's type -- including one that is unrepresentable on the wire
-- no longer affects this session at all (GH #206).

*** THIS FORMAT IS A FROZEN EXTERNAL CONTRACT. *** It is parsed by non-Lisp peers (the
Kotlin/SQLite device).  PEER-PARSE-TYPE-TABLE is the reference implementation and its
strictness is part of the spec: match it, do not out-tolerate it.

Format: records separated by #\\; , fields by #\\, :

    kind,id,name,supers

KIND is \"v\" or \"e\"; ID is the decimal type-id; NAME is the downcased,
PACKAGE-QUALIFIED type name (\"<package>:<symbol>\", %PEER-QUALIFIED-WIRE-NAME,
GH #201) -- since two same-named symbols from different packages are ordinary
under the image-level registry (GH #186) and must not collide on the wire;
SUPERS is a SPACE-separated list of the downcased, package-qualified DIRECT
graph superclass names, EMPTY when the type roots directly at VERTEX/EDGE.
Example:

    v,1,graph-db:depot,;v,2,graph-db:box,graph-db:crate;e,1,graph-db:stores,

SUPERS is a LIST because multiple inheritance WORKS: DEF-NODE-TYPE does not enforce the
single inheritance its docstring claims (see %PEER-TYPE-DIRECT-SUPERS).  A consumer
rebuilds the transitive closure itself from the direct edges.  #\\: is not
reserved (see *PEER-TYPE-NAME-RESERVED-CHARS*) and PEER-PARSE-TYPE-TABLE never
special-cases it -- NAME and each SUPERS entry are opaque strings to the
parser either way.

*** CONSUMERS MUST TWO-PASS. ***  Read ALL rows first, THEN resolve superclass names.
Type-ids are STABLE across schema evolution, so this table is sorted by ID and is NOT
topologically sorted: inserting a superclass ABOVE an existing type produces a FORWARD
reference, e.g.

    v,1,t-b,t-a;v,2,t-a,

where T-B (id 1) names T-A (id 2), which has not been read yet.  A single-pass consumer
that resolves supers as it reads works fine until the first hierarchy refactor and then
breaks in the field.

STRICT PARSE RULES (the contract; PEER-PARSE-TYPE-TABLE enforces all of them):
  - every record has EXACTLY 4 fields -- neither 3 nor 5 is tolerated;
  - KIND is exactly \"v\" or \"e\" -- nothing else, and it is case-sensitive;
  - ID is decimal digits only, in 0..65535 (type-ids are (UNSIGNED-BYTE 16) on the wire);
  - NAME is non-empty and contains none of *PEER-TYPE-NAME-RESERVED-CHARS* (this encoder
    signals rather than emit one);
  - no record is empty -- no leading, trailing or doubled #\\; -- and no super is empty;
  - the WHOLE table may be empty (\"\", or the key absent): an old hub sends no table.

Both KIND and ID are required: the registry's vertex and edge counters are
separate and BOTH start at 1 (type-registry.lisp; before GH #186, schema.lisp's
per-graph pair), so a vertex type and an edge type routinely share a numeric
id.  A consumer must key on (KIND . ID), never ID alone.

Signals an error if the registry cannot be represented -- see
%PEER-VALIDATE-TYPE-TABLE-ROWS.  That is deliberate: a corrupt table is
undebuggable on the device, so the failure belongs at the hub.  Note WHERE it
lands: this runs on the auth-ok path, so an unrepresentable type fails the
device CONNECTION, not the offending DEF-VERTEX.  With GRAPH the blast radius
is that store's sessions only (the auth-ok path passes it, GH #206); only
unscoped calls still expose the whole image's registry.  Loud and hub-side
either way, but the traceback points at a session, not at the schema form
that caused it."
  (let* ((rows (%peer-type-table-rows registry))
         (rows (if graph (%peer-graph-scoped-rows rows graph) rows))
         (rows (if graph (%peer-check-classes-loaded rows graph) rows))
         (rows (%peer-validate-type-table-rows rows)))
    (with-output-to-string (s)
      (loop for row in rows
            for firstp = t then nil
            do (destructuring-bind (kind id name supers type) row
                 (declare (ignore type))
                 (unless firstp (write-char #\; s))
                 (format s "~A,~D,~A,~{~A~^ ~}" kind id name supers))))))

(defun %peer-parse-type-id (field record)
  "The ID field of a type-table RECORD as an integer: decimal digits only, 0..65535.
Type-ids are (UNSIGNED-BYTE 16) on the wire, so no sign, no whitespace and no bignum --
a consumer holding ids in a 16-bit integer must be able to read every id we emit."
  (let ((id (and (plusp (length field))
                 (every #'digit-char-p field)
                 (parse-integer field))))
    (unless (typep id '(unsigned-byte 16))
      (error "Malformed peer type table record ~S: id ~S is not a decimal integer in ~
0..65535 (type-ids are (UNSIGNED-BYTE 16))."
             record field))
    id))

(defun %peer-parse-type-supers (field record)
  "The SUPERS field of a type-table RECORD as a list of names.  Empty field -> NIL (the
type roots directly at VERTEX/EDGE)."
  (unless (string= field "")
    (let ((supers (%peer-split #\Space field)))
      (when (member "" supers :test #'string=)
        (error "Malformed peer type table record ~S: the supers field ~S has an empty ~
name (a leading, trailing or doubled space)."
               record field))
      supers)))

(defun %peer-parse-type-record (record)
  "One RECORD of a type table as (KIND ID NAME SUPERS).  Strict by design: this parser is
the SPEC the non-Lisp implementations are written against, so every laxness here is a
place a Kotlin parser will silently diverge from the hub."
  (when (string= record "")
    (error "Malformed peer type table: empty record (a leading, trailing or doubled #\\;)."))
  (let ((fields (%peer-split #\, record)))
    (unless (= 4 (length fields))
      (error "Malformed peer type table record ~S: expected exactly 4 comma-separated ~
fields (kind,id,name,supers), got ~D."
             record (length fields)))
    (destructuring-bind (kind id name supers) fields
      (let ((kind-key (cond ((string= kind "v") :vertex)
                            ((string= kind "e") :edge)
                            (t
                             ;; NOT a fallback to :EDGE.  Silently treating an unknown
                             ;; kind as an edge is exactly how a mangled record becomes a
                             ;; wrong answer instead of an error.
                             (error "Malformed peer type table record ~S: kind must be ~
\"v\" or \"e\", not ~S."
                                    record kind)))))
        (when (string= name "")
          (error "Malformed peer type table record ~S: the name field is empty." record))
        (list kind-key
              (%peer-parse-type-id id record)
              name
              (%peer-parse-type-supers supers record))))))

(defun peer-parse-type-table (string)
  "Inverse of PEER-TYPE-TABLE-STRING, and the REFERENCE PARSER for the frozen peer wire
format -- see that function's docstring for the format and the strict rules enforced
here.  Returns a list of (KIND ID NAME SUPERS), where KIND is :VERTEX or :EDGE, ID an
integer in 0..65535, NAME a string, and SUPERS a LIST of strings (NIL when the type roots
directly at VERTEX/EDGE).

Signals an error on any malformed record.  NIL or \"\" -- an old hub that sends no table
-- parses to NIL: that is the device's back-compat path, and the one laxness kept.

Order-independent: consumers MUST two-pass (read all rows, then resolve superclass
names), because the table is sorted by id and may carry forward references."
  (unless (or (null string) (string= string ""))
    (loop for record in (%peer-split #\; string)
          collect (%peer-parse-type-record record))))

;;; ---------------------------------------------------------------------------
;;; D15: the handshake refuses a peer whose type registry disagrees.
;;;
;;; An image with no hub is its own authority -- the common case, since peer
;;; replication is off by default -- so two images can independently give one
;;; symbol two ids, or one id two symbols.  Reconciling here would mean a data
;;; migration triggered by a network handshake, on stores that may hold millions
;;; of nodes stamped with the losing id.  Refuse instead, and NAME the symbols:
;;; a disagreement between two populated stores is an operator event
;;; (spec §3.4).
;;; ---------------------------------------------------------------------------

(define-condition peer-type-class-not-loaded-error (error)
  ((type :initarg :type :reader peer-type-class-not-loaded-type)
   (graph-name :initarg :graph-name :reader peer-type-class-not-loaded-graph))
  (:report
   (lambda (c s)
     (format s "Type ~A is registered in ~S's schema but this image has not ~
loaded its class, so its superclasses cannot be put on the peer type table: ~
an empty SUPERS field would place it at the root and drop it from its ~
parent's closure on every device (GH #200).  Load the schema before ~
starting replication."
             (%peer-type-label (peer-type-class-not-loaded-type c))
             (peer-type-class-not-loaded-graph c)))))

(define-condition peer-type-registry-conflict-error (error)
  ((conflicts :initarg :conflicts :reader peer-type-registry-conflicts))
  (:report
   (lambda (c s)
     (let ((conflicts (peer-type-registry-conflicts c)))
       (format s "The hub's type registry disagrees with this image's, so a ~
type-id on the wire would materialise the WRONG class here.  Refusing the ~
session (D15, GH #186) -- reconcile the registries out of band; a handshake ~
may not do it, because the losing id is already written into every node of ~
its type.  ~D conflict~:P:~{~%  ~A~}"
               (length conflicts)
               (mapcar #'%peer-conflict-description conflicts))))))

(defun %peer-conflict-description (conflict)
  "One line naming CONFLICT's two sides, package-qualified."
  (destructuring-bind (reason parent key hub local symbol) conflict
    (ecase reason
      (:same-name-two-ids
       (format nil "~(~A~) ~A (~S): hub says id ~D, this image says ~D"
               parent (%peer-type-label symbol) key hub local))
      (:same-id-two-names
       (format nil "~(~A~) id ~D: hub says ~S, this image says ~S (~A)"
               parent key hub local (%peer-type-label symbol))))))

(defun %peer-registry-conflicts (hub-rows registry)
  "Every disagreement between HUB-ROWS (PEER-PARSE-TYPE-TABLE output) and
REGISTRY, as a list of conflict descriptors
(REASON PARENT KEY HUB-SIDE LOCAL-SIDE LOCAL-SYMBOL).

Compared by DOWNCASED NAME -- since #201 that name is package-qualified, on
both sides: HUB-ROWS came off the wire from a hub's %PEER-TYPE-TABLE-ROWS and
LOCAL below is this call's OWN %PEER-TYPE-TABLE-ROWS, so the two are directly
comparable strings.  That is all the wire carries, which is exactly why
%PEER-VALIDATE-TYPE-TABLE-ROWS must go on refusing two types that
downcase alike.  It is applied to the LOCAL rows here too: if this image's own
registry is ambiguous the comparison below is unsound, so that has to signal
rather than silently check one of the two.

BOTH directions are reported and neither subsumes the other.  One name at two
ids is the case where a node arrives under an id this image reads as some
other type.  One id at two names is the case where the hub's type is unknown
here and its id already means a local type -- the same corruption, with no
shared name to key on."
  (let ((conflicts nil)
        (local (%peer-validate-type-table-rows
                (%peer-type-table-rows registry))))
    (dolist (parent '(:vertex :edge) (nreverse conflicts))
      (let ((kind-string (ecase parent (:vertex "v") (:edge "e")))
            (by-name (make-hash-table :test 'equal))
            (by-id (make-hash-table :test 'eql)))
        (dolist (row local)
          (destructuring-bind (kind id name supers type) row
            (declare (ignore supers))
            (when (string= kind kind-string)
              (setf (gethash name by-name) (cons id type))
              (setf (gethash id by-id) (cons name type)))))
        (dolist (row hub-rows)
          (destructuring-bind (hub-parent hub-id hub-name hub-supers) row
            (declare (ignore hub-supers))
            (when (eq hub-parent parent)
              (let ((named (gethash hub-name by-name))
                    (numbered (gethash hub-id by-id)))
                (when (and named (/= hub-id (car named)))
                  (push (list :same-name-two-ids parent hub-name
                              hub-id (car named) (cdr named))
                        conflicts))
                (when (and numbered (not (string= hub-name (car numbered))))
                  (push (list :same-id-two-names parent hub-id
                              hub-name (car numbered) (cdr numbered))
                        conflicts))))))))))

(defun peer-check-type-registry-agreement (table &optional
                                                 (registry
                                                  (ensure-type-registry)))
  "Signal PEER-TYPE-REGISTRY-CONFLICT-ERROR unless the hub's TABLE -- the
auth-ok :TYPE-TABLE string -- agrees with REGISTRY about every type-id the two
share.  Returns the parsed table (PEER-PARSE-TYPE-TABLE).

NIL or \"\" checks nothing and returns NIL.  That is the back-compat path for a
hub too old to ship a table, and it is the one hole in this guard: such a hub
cannot be compared at all, so it is trusted."
  (let ((rows (peer-parse-type-table table)))
    (when rows
      (let ((conflicts (%peer-registry-conflicts rows registry)))
        (when conflicts
          (error 'peer-type-registry-conflict-error :conflicts conflicts))))
    rows))

(defun peer-device-accept-auth-ok (ctrl &optional
                                        (registry (ensure-type-registry)))
  "The device's half of the auth-ok step: refuse a rejection, then refuse a hub
whose type registry disagrees with this image's (D15).  Returns the parsed hub
type table.

Factored out of PEER-SYNC so the refusal is reachable without a socket; the
socket plumbing around this call is NOT covered by the tests that drive it
directly."
  (unless (eq (getf ctrl :peer-control) :auth-ok)
    (error "peer auth rejected by hub: ~S" ctrl))
  (peer-check-type-registry-agreement (getf ctrl :type-table) registry))

(defun peer-portable-string (value)
  "Coerce a STRING VALUE to a general (CHARACTER) string; pass non-strings through.
The plist control channel serializes with *PRINT-READABLY* T (via
WITH-STANDARD-IO-SYNTAX), under which SBCL prints a BASE-STRING -- e.g.
(SYMBOL-NAME (GRAPH-NAME g)) -- as a specialized-array literal
#A((n) BASE-CHAR . \"...\"), which ECL's reader cannot parse (it CARs the
contents).  A (SIMPLE-ARRAY CHARACTER (*)) prints as a plain \"...\" on both, so
coercing makes the handshake/auth/ack plists cross SBCL<->ECL."
  (if (stringp value)
      (coerce value '(simple-array character (*)))
      value))

(defun peer-write-plist (plist socket)
  "WRITE-PLIST-PACKET with every string value coerced portable (PEER-PORTABLE-STRING),
so peer handshake/auth/ack plists survive a cross-implementation hop.  Keys are
keywords and pass through untouched."
  (write-plist-packet
   (loop for (k v) on plist by #'cddr collect k collect (peer-portable-string v))
   socket))

(alexandria:define-constant +peer-purge-type-code+ (char-code #\U))

(defun serialize-purge-packet (ids)
  "Build a self-framed purge packet for IDS (a list of 16-byte node UUIDs):
size(8) flags(1) type(1=#\\U) count(8) then count*16 raw uuid bytes."
  (let* ((n (length ids))
         (size (+ 8 1 1 8 (* 16 n)))
         (v (make-byte-vector size))
         (i 0))
    (serialize-uint64 v size i) (incf i 8)
    (setf (aref v i) 0) (incf i)                      ; flags (unused)
    (setf (aref v i) +peer-purge-type-code+) (incf i) ; type
    (serialize-uint64 v n i) (incf i 8)
    (dolist (id ids v)
      (replace v id :start1 i :end2 16)
      (incf i 16))))

(defun deserialize-purge-packet (packet)
  "Parse a purge packet, returning the list of 16-byte node UUIDs."
  (assert (= (aref packet 9) +peer-purge-type-code+))
  (let ((n (deserialize-uint64 packet 10))
        (i 18)
        (ids '()))
    (dotimes (k n (nreverse ids))
      (push (subseq packet i (+ i 16)) ids)
      (incf i 16))))

;;; ---------------------------------------------------------------------------
;;; Schema-version compatibility (WP-6 / PT-6 / design §14).
;;; The gate is SAME-MAJOR, not digest-equality: an additive (minor) drift still
;;; syncs degraded-safe; only a major mismatch rejects the pull.  schema-digest
;;; is still exchanged as a within-major integrity signal.
;;; ---------------------------------------------------------------------------

(define-condition peer-schema-incompatible-error (error)
  ((hub-version    :initarg :hub-version    :reader peer-schema-hub-version)
   (device-version :initarg :device-version :reader peer-schema-device-version))
  (:report (lambda (c s)
             (format s "Peer schema majors differ: hub ~S, device ~S"
                     (peer-schema-hub-version c) (peer-schema-device-version c)))))

(defun peer-schema-major (version) (first version))

(defun peer-schema-compatible-p (a b)
  "True iff schema versions A and B share a MAJOR (additive minor drift is fine)."
  (eql (peer-schema-major a) (peer-schema-major b)))

;;; ---------------------------------------------------------------------------
;;; Device registry (hub side).  Engine-side, app-populated entry holding the
;;; per-device clearance scope + cursors + manifest.  The app owns the policy
;;; (who maps to what scope); the engine only reads these to drive a pull.
;;; ---------------------------------------------------------------------------

(defstruct (peer-device (:constructor %make-peer-device))
  (origin-id nil)              ; 16-byte device origin UUID (registry key)
  (roots '())                  ; scope roots: list of vertices/ids for SCOPE-NODE-SET
  (scope nil)                  ; opaque device-scope handed to DISCLOSABLE-P
  (edge-types nil)             ; optional edge-type bound for the closure walk
  (key nil)                    ; per-device replication key (string); NIL = fall back to the hub's shared key
  (manifest '())               ; node-ids the device is KNOWN to hold (PT-4)
  (pull-cursor 0)              ; highest hub authored-feed seq the device applied
  (push-ack 0)                 ; highest device-seq the hub acknowledged (Branch B)
  (apply-cursor 0)             ; highest device-seq the hub applied (Branch B)
  (last-pushed-schema-version nil) ; drain-and-update barrier signal (§14)
  (lock (make-recursive-lock "peer-device")))

(defun ensure-device-registry (hub)
  "Return HUB's device registry, creating an equalp hash-table if unset."
  (or (device-registry hub)
      (setf (device-registry hub) (make-hash-table :test 'equalp))))

(defun find-peer-device (hub origin-id)
  "The PEER-DEVICE registered under ORIGIN-ID (a 16-byte id), or NIL."
  (let ((reg (device-registry hub)))
    (and reg (gethash origin-id reg))))

(defun register-peer-device (hub &key origin-id roots scope edge-types key
                                   (manifest '()))
  "Register (or replace) a device in HUB's registry.  The app calls this to grant
ORIGIN-ID a clearance SCOPE rooted at ROOTS; the engine consumes it on pull.  KEY is the
device's own replication key (per-device provisioning); NIL falls back to the hub's shared
REPLICATION-KEY at authentication.  Returns the PEER-DEVICE.

The next pull ships the whole scope, less the nodes in MANIFEST, and purges what
the device was sent before and is not in the scope, whoever registered it then
(GH #569)."
  (let ((reg (ensure-device-registry hub))
        (dev (%make-peer-device :origin-id origin-id :roots roots :scope scope
                                :edge-types edge-types :key key :manifest manifest)))
    (when manifest
      (disclose-nodes hub origin-id manifest))
    (setf (gethash origin-id reg) dev)
    dev))

(defun unregister-peer-device (hub origin-id)
  "Remove ORIGIN-ID from HUB's device registry (revocation): it can no longer authenticate or
pull.  Targeted -- leaves every other device's manifest/cursors intact.  Returns T if present."
  (let ((reg (device-registry hub)))
    (and reg (remhash origin-id reg))))

;;; ---------------------------------------------------------------------------
;;; Hub: send a node as a state-sync create, and send a purge op.
;;; ---------------------------------------------------------------------------

(defun write-node-as-create (socket graph node)
  "Ship NODE to a device as a state-sync membership-create: a peer-meta packet
(op-class=state-create, op-id=node-UUID since state-sync is UUID-keyed, lamport
the hub's clock) followed by a single-write create tx.  The node's data is
materialized + serialized so the wire copy is self-contained.

The clock is past every stamp of the node, also those a killed hub has lost.  A
device moves its own there, so that its edit of a value it was shipped is past
the value.  Up to 5.2.1 the slot had the node's commit epoch, which no device
read (GH #565)."
  (maybe-init-node-data node :graph graph)
  (setf (bytes node) (serialize (data node)))
  (let* ((origin (or (origin-id graph) +peer-null-origin+))
         (epoch (or (commit-epoch node) 0))
         (write (make-instance 'tx-create :node node))
         (txh (make-instance 'tx-header :transaction-id epoch
                                        :writes (list write) :graph graph)))
    (write-packet (serialize-peer-meta origin (id node)
                                       (lamport-counter graph)
                                       +peer-op-state-create+)
                  socket)
    (write-packet (tx-header-vector txh epoch) socket)
    (write-packet (tx-write-vector write) socket)))

(defun write-purge-op (socket graph ids)
  "Ship a state-sync PURGE for IDS as a single self-describing purge packet (#\\U).
A purge needs no peer-meta envelope: it is node-UUID-keyed state-sync (design §4)
-- no origin/op-id/lamport applies -- and the distinct packet type already routes
it on the device side."
  (declare (ignore graph))
  (write-packet (serialize-purge-packet ids) socket))

;;; ---------------------------------------------------------------------------
;;; Hub: the cursor-resumed authored-op stream (WP-4.3, delta mode).
;;;
;;; Membership reconciliation (below) ships ENTERED nodes as state-creates and
;;; PURGES departed ones, but does NOT re-ship a node the device already holds.
;;; The edits to those HELD nodes flow here instead: the hub re-reads its own
;;; replication feed (replication-*.log; a peer-graph journals every commit as
;;; [peer-meta][tx-header][writes], WP-0/WP-2) from the device's pull-cursor and
;;; forwards the in-scope authored writes.  This is the volume path -- it carries
;;; O(changes-since-cursor), not O(working-set), on every reconnect.
;;;
;;; WRITE-LEVEL disclosure filter (design §7): an authored transaction may touch
;;; several nodes; we forward only the writes whose node is HELD (in scope AND
;;; already on the device).  That is the export-side analog of the slave's
;;; RECONCILE-SLAVE-WRITES, keyed on scope membership.  Newly-entered nodes are
;;; NOT streamed (a membership-create ships their current state, so replaying
;;; their pre-entry history -- with stale MVCC epochs -- is avoided); departed
;;; nodes are NOT streamed (a purge removes them).
;;; ---------------------------------------------------------------------------

(defun peer-tx-write-node-id (wpkt)
  "The 16-byte node id of a serialized tx-write packet, read WITHOUT deserializing:
the (new) node begins at offset 11 (tx-write header) and its uuid at +10."
  (subseq wpkt 21 37))

(defun patch-tx-header-vector (txh-vec write-count write-size)
  "A copy of the tx-header packet TXH-VEC with WRITE-COUNT (offset 18) and
WRITE-SIZE (offset 26) rewritten -- used to re-frame a header after the
write-level disclosure filter drops some of its writes.  TX-ID (offset 10) and
the packet size are unchanged."
  (let ((v (copy-seq txh-vec)))
    (serialize-uint64 v write-count 18)
    (serialize-uint64 v write-size 26)
    v))

;;; A peer's feed: the ops of its commit log, and before them what an
;;; older engine left in replication logs.  A store without a commit log,
;;; a memory peer until GH #10079, feeds from its replication logs alone
;;; (GH #10078; the spec's section 7).

(defun %map-replication-log-ops (function graph above upto)
  "MAP-PEER-OPS over GRAPH's replication logs; UPTO is an id or NIL.  A
log may be growing: part of an op at its end is left."
  (flet ((next-packet (in)
           (handler-case (read-stream-packet in) (error () nil))))
    (dolist (log (applicable-replication-logs (1+ above) graph))
      (with-open-file (in log :element-type '(unsigned-byte 8))
        (loop
          (let* ((meta (next-packet in))
                 (header (and meta (next-packet in))))
            (unless header (return))
            (let* ((txh (deserialize-tx-header-vector header))
                   (id (transaction-id txh))
                   (writes (loop repeat (write-count txh)
                                 for w = (next-packet in)
                                 while w collect w)))
              (when (and upto (> id upto))
                (return-from %map-replication-log-ops))
              (when (and (> id above)
                         (= (length writes) (write-count txh)))
                (funcall function meta header writes)))))))))

(defun %record-write-packets (body end)
  "The write packets of BODY, a record's, up to END."
  (loop with offset = +tx-header-size+
        while (< offset end)
        collect (let ((size (deserialize-uint64 body offset)))
                  (prog1 (subseq body offset (+ offset size))
                    (incf offset size)))))

(defun map-peer-ops (function graph &key (above 0) upto)
  "Call FUNCTION with the identity packet, the header packet with its id
in it, and the list of write packets of each op of GRAPH's feed with
ABOVE < id <= UPTO, in order.  UPTO NIL is the commit log's flushed id:
what may leave the process; :APPENDED is all that is appended."
  (let* ((log (commit-log graph))
         (bound (cond ((integerp upto) upto)
                      ((null log) nil)
                      ((eq upto :appended) (commit-log-appended-id log))
                      (t (commit-log-flushed-id log)))))
    ;; An older engine's logs are below the commit log, whose flushed
    ;; id says nothing of them.
    (%map-replication-log-ops function graph above
                              (if log (and (integerp upto) upto) bound))
    (when log
      (map-commit-log
       (lambda (id kind body)
         (when (= kind +log-peer-op+)
           (let ((end (record-packets-end body))
                 (header (subseq body 0 +tx-header-size+)))
             (serialize-uint64 header id +tx-header-id-offset+)
             (funcall function
                      (subseq body end (+ end +peer-meta-packet-size+))
                      header
                      (%record-write-packets body end)))))
       log
       :above above
       :upto (min bound (commit-log-appended-id log))))))

(defun flush-feed (graph)
  "Flush GRAPH's commit log to all that is appended, when it has one:
before a hub answers a pull or acknowledges a push, and before a device
pushes, at every level.  Nothing leaves the process before it is on the
disk (GH #10078; docs/tla/Commit.tla, \"NotSent\").  Signals
COMMIT-NOT-DURABLE when the flush fails."
  (let ((log (commit-log graph)))
    (when log
      (commit-log-flush log))))

(defun stream-peer-authored-ops (socket graph held min-tx-id max-tx-id)
  "Forward the hub's in-scope authored ops with tx-id in [MIN-TX-ID, MAX-TX-ID]
to SOCKET.  HELD is an id-table of the node-ids the device holds AND still has in
scope; only writes touching those are forwarded (write-level disclosure filter).
Each surviving op is re-framed (peer-meta + patched tx-header + kept writes).
Ops with no in-scope write are skipped.

The ops are read by MAP-PEER-OPS, from the commit log while the hub
appends to it: those up to MAX-TX-ID were appended whole before the
pull's snapshot."
  (unless (zerop (hash-table-count held)) ; nothing held: nothing to send
    (map-peer-ops
     (lambda (meta header writes)
       (multiple-value-bind (origin op-id lamport op-class)
           (deserialize-peer-meta meta)
         (declare (ignore origin op-id lamport))
         (when (= op-class +peer-op-authored+)
           (let ((keep (remove-if-not
                        (lambda (w) (gethash (peer-tx-write-node-id w) held))
                        writes)))
             (when keep
               (write-packet meta socket)
               (write-packet (patch-tx-header-vector
                              header (length keep)
                              (reduce #'+ keep :key #'length))
                             socket)
               (dolist (w keep) (write-packet w socket)))))))
     graph :above (1- min-tx-id) :upto max-tx-id)))

;;; ---------------------------------------------------------------------------
;;; Hub: handshake + authority-scoped pull.
;;; ---------------------------------------------------------------------------

(defun %peer-registry (graph)
  "GRAPH's captured type registry, or this image's.  A hub session runs on a
thread START-REPLICATION spawned, and a new thread does NOT inherit dynamic
bindings, so ENSURE-TYPE-REGISTRY there reads the GLOBAL *SYSTEM-DIRECTORY* --
NIL, or another system's.  START-REPLICATION captures it on the caller's
thread; the fallback covers a graph made before that (GH #186)."
  (or (and (typep graph 'peer-graph) (peer-type-registry graph))
      (ensure-type-registry)))

(defun peer-hub-handshake-plist (graph)
  "What the hub announces on a new connection (schema-version split into plist-
safe integers; schema-digest carried as a within-major integrity signal)."
  (list :peer-protocol-version *peer-protocol-version*
        :name (symbol-name (graph-name graph))
        :schema-major (first (peer-schema-version graph))
        :schema-minor (second (peer-schema-version graph))
        :schema-digest (schema-digest (schema graph))))

;; Deliberately internal, like sibling PEER-SCHEMA-INCOMPATIBLE-ERROR above --
;; no peer symbol is exported (review ruling, GH #206 fix round 1).
(define-condition peer-protocol-mismatch-error (error)
  ((hub-version    :initarg :hub-version
                   :reader peer-protocol-mismatch-hub)
   (device-version :initarg :device-version
                   :reader peer-protocol-mismatch-device))
  (:report (lambda (c s)
             (format s "Peer protocol version mismatch: hub ~S, device ~S ~
(absent means a v1 device -- refused, not misparsed; GH #206)"
                     (peer-protocol-mismatch-hub c)
                     (peer-protocol-mismatch-device c)))))

(defun peer-authenticate-device (graph auth)
  "Validate a device AUTH plist against GRAPH (the hub): the protocol gate FIRST
(:PEER-PROTOCOL-VERSION absent or /= *PEER-PROTOCOL-VERSION* signals
PEER-PROTOCOL-MISMATCH-ERROR -- absent means a v1 device, refused rather than
misparsed, GH #206), then the same-major schema gate (WP-6/PT-6), a known origin
in the device registry, and the replication key.  The key checked is the
device's OWN key when it has one (per-device provisioning), else the hub's
shared REPLICATION-KEY (back-compat for un-keyed devices).  The device is looked up FIRST
so its key is known before the key check.  Returns the PEER-DEVICE, or signals.  Records the
device's last-pushed schema version for the drain-and-update barrier signal (§14)."
  (let ((dev-protocol (getf auth :peer-protocol-version)))
    (unless (eql dev-protocol *peer-protocol-version*)
      (error 'peer-protocol-mismatch-error
             :hub-version *peer-protocol-version*
             :device-version dev-protocol)))
  (let ((hub-version (peer-schema-version graph))
        (dev-version (list (getf auth :schema-major) (getf auth :schema-minor))))
    (unless (peer-schema-compatible-p hub-version dev-version)
      (error 'peer-schema-incompatible-error
             :hub-version hub-version :device-version dev-version))
    (let* ((origin (peer-hex->id (getf auth :origin-id)))
           (device (find-peer-device graph origin)))
      (unless device
        (error 'invalid-auth-data-error))
      (let ((expected (or (peer-device-key device) (replication-key graph))))
        (unless (and expected (equal (getf auth :replication-key) expected))
          (error 'invalid-auth-data-error)))
      (setf (peer-device-last-pushed-schema-version device) dev-version)
      device)))

(defun peer-pull-phase (graph socket device &key full-resync-p (min-cursor 0))
  "Serve DEVICE one authority-scoped pull over SOCKET, in DELTA mode.  Under one
read snapshot, partition the device's closed disclosable subgraph (SCOPE-NODE-SET,
WP-5) against the stored manifest:
  - ENTERED (scope \\ manifest) -> ship as a state-create (vertices BEFORE edges,
    the closed rule) with current state;
  - HELD (scope ∩ manifest) -> NOT re-shipped; its edits since MIN-CURSOR stream
    via STREAM-PEER-AUTHORED-OPS (the cursor-resumed authored-op feed);
  - LEFT (disclosed \\ scope) -> purge: what the device was ever sent and has
    not said it purged, on the manifest or not (peer-disclosure.lisp, GH #569).
The pull frontier T (the snapshot's highest visible tx-id) rides on the pull-end
so the device can advance its pull-cursor to T even when no authored op touched a
held node.  FULL-RESYNC-P treats the manifest as empty (everything ENTERED -> a
full re-ship), the seed/recovery path.

Manifest advances ONLY on the device ack (PT-4), and INCREMENTALLY: manifest :=
(manifest ∪ acked-created) \\ acked-purged, without ACKED-CREATED when the device
has begun another pull meanwhile.  A dropped create isn't acked -> stays
ENTERED -> re-emitted; a dropped purge isn't acked -> stays -> re-purged
(fail-closed disclosure), and a create is on the disclosed list before it is
sent.  MVCC-epoch safety: a newly-ENTERED node ships current
state and is never streamed, so its pre-entry history (with stale epochs) is never
replayed onto the device."
  (let* ((origin (peer-device-origin-id device))
         (pull (begin-pull graph origin)))
    (unwind-protect
         ;; A reader of the log at its cursor until it is acknowledged:
         ;; no segment above that goes meanwhile (GH #10080).
         (call-as-log-reader
          graph (lambda () min-cursor)
          (lambda (starts-above)
            ;; The ops between its cursor and the log's start are
            ;; gone: it is sent its whole scope, by itself (the spec's
            ;; section 17).
            (let ((whole-p (< min-cursor starts-above)))
              (when whole-p
                (log:info "A device at ~D is sent its whole scope: the ~
log of ~A starts above ~D"
                          min-cursor (graph-name graph) starts-above))
              (serve-pull graph socket device pull
                          (or full-resync-p whole-p) min-cursor
                          whole-p))))
      (end-pull graph origin pull))))

(defun serve-pull (graph socket device pull full-resync-p min-cursor
                   &optional whole-p)
  "PEER-PULL-PHASE, between the two ends of PULL.  With WHOLE-P, a full
resync that the device did not ask for, the manifest is what this pull's
acknowledgement names and no more: that device moves its cursor on, so a
node whose create it put off must come again (GH #10080)."
  ;; A store that has stopped holds part of a commit: nothing of it is
  ;; shipped (GH #10078; the rest of a stop is GH #10045's).
  (check-store-not-stopped graph)
  (let ((frontier 0)
        (origin (peer-device-origin-id device)))
    (with-read-snapshot (graph)
      ;; A reader with start-tx-id S sees commits with commit-epoch < S; so the
      ;; snapshot's frontier -- the highest tx-id it reflects -- is S-1.  The
      ;; snapshot lives in *READ-SNAPSHOTS*, not *TRANSACTION* (GH #53).
      (setf frontier (1- (start-tx-id (read-transaction graph))))
      ;; The pull ships the store's state up to FRONTIER: every commit
      ;; up to it is in the log by now, and on the disk after this.
      (flush-feed graph)
      (multiple-value-bind (vset eset)
          (scope-node-set graph (peer-device-roots device) (peer-device-scope device)
                          :edge-types (peer-device-edge-types device))
        (let ((scope-ids (make-id-table))
              (manifest (make-id-table))
              (held (make-id-table)))
          (flet ((mark (id node) (declare (ignore node)) (setf (gethash id scope-ids) t)))
            (maphash #'mark vset)
            (maphash #'mark eset))
          (unless full-resync-p
            (dolist (id (peer-device-manifest device)) (setf (gethash id manifest) t)))
          (maphash (lambda (id v) (declare (ignore v))
                     (when (gethash id manifest) (setf (gethash id held) t)))
                   scope-ids)
          (disclose-nodes graph origin
                          (loop for id being the hash-keys of scope-ids
                                unless (gethash id manifest)
                                  collect id)
                          pull)
          ;; ENTERED -> membership-create, vertices before edges.
          (maphash (lambda (id node)
                     (unless (gethash id manifest) (write-node-as-create socket graph node)))
                   vset)
          (maphash (lambda (id node)
                     (unless (gethash id manifest) (write-node-as-create socket graph node)))
                   eset)
          ;; HELD nodes' edits since the cursor.
          (stream-peer-authored-ops socket graph held (1+ min-cursor) frontier)
          ;; LEFT -> purge.
          (let ((purges (disclosed-outside graph origin scope-ids)))
            (when purges (write-purge-op socket graph purges))))))
    (peer-write-plist (list :peer-control :pull-end :cursor frontier) socket)
    ;; Incremental manifest advance + pull-cursor, from the ack only (PT-4).
    (let* ((ack (read-plist-packet socket))
           (purged (peer-string->ids (or (getf ack :purged) ""))))
      (retract-nodes graph origin purged pull)
      (with-recursive-lock-held ((peer-device-lock device))
        (let ((mset (make-id-table))
              (latest-p (latest-pull-p graph origin pull)))
          (unless (and whole-p latest-p)
            (dolist (id (peer-device-manifest device))
              (setf (gethash id mset) t)))
          (when latest-p
            (dolist (id (peer-string->ids (or (getf ack :created) "")))
              (setf (gethash id mset) t)))
          (dolist (id purged) (remhash id mset))
          (setf (peer-device-manifest device)
                (loop for id being the hash-keys of mset collect id)))
        (when (getf ack :pull-cursor)
          (setf (peer-device-pull-cursor device) (getf ack :pull-cursor))))
      ack)))

(defun make-peer-session-handler (graph socket)
  "Return a thunk handling one device connection on SOCKET (hub side): announce,
authenticate, ship the schema type table, serve one pull, then RECEIVE the device's
push and re-home it, close.  Models MAKE-SLAVE-SESSION-HANDLER but stays distinct
from it.

The auth-ok plist carries :TYPE-TABLE (PEER-TYPE-TABLE-STRING, scoped to
GRAPH) so a non-Lisp peer can resolve a raw type-id to a type NAME.  It is
not otherwise recoverable: ids come from DEF-VERTEX/DEF-EDGE evaluation order
and no name crosses the wire.  Scoping to GRAPH's own schema (GH #206) means
a type registered only in some unrelated store never appears in this
session's table -- and, since %PEER-VALIDATE-TYPE-TABLE-ROWS runs on the
scoped rows, an unrepresentable name in that unrelated store no longer fails
this connection either."
  (lambda ()
    (let ((*graph* graph))
      (handler-case
          (unwind-protect
               (progn
                 (peer-write-plist (peer-hub-handshake-plist graph) socket)
                 (let* ((auth (read-plist-packet socket))
                        (device (peer-authenticate-device graph auth)))
                   ;; The type table rides on auth-ok, not on the hello: this is
                   ;; POST-authentication, so an unauthenticated peer never sees the
                   ;; schema.  Additive and back-compatible -- every peer-path plist
                   ;; read on both sides is a bare GETF, so an old device simply never
                   ;; asks for this key, and a new device against an old hub gets NIL.
                   (peer-write-plist
                    (list :peer-control :auth-ok
                          :type-table (peer-type-table-string
                                       (%peer-registry graph) graph))
                    socket)
                   (peer-pull-phase graph socket device
                                    :full-resync-p (and (getf auth :full-resync) t)
                                    :min-cursor (or (getf auth :pull-cursor) 0))
                   ;; B2d-2b: then receive the device's pushed authored ops and
                   ;; re-home each (§5), acking the highest device feed-seq applied.
                   (peer-receive-push graph socket device)))
            (ignore-errors (usocket:socket-close socket)))
        (error (c)
          (log:error "peer hub session error: ~A" c))))))

(defun peer-server-accept-loop (graph)
  "The hub GRAPH's: a session for each device that connects."
  (accept-connections graph 'make-peer-session-handler "peer hub session"))

;;; ---------------------------------------------------------------------------
;;; Device: the single-writer apply funnel (WP-8 / PT-5).
;;;
;;; The connection thread DECODES + ENQUEUES received ops; one writer thread
;;; drains the mailbox and performs every graph mutation.  A single writer means
;;; the device never contends on OCC (correct by construction on ECL, PT-5).
;;; ---------------------------------------------------------------------------

(defstruct peer-pull
  "One pull.  REFUSED is the DISK-ROOM-LOW-ERROR that ended it, or NIL: the
writer's alone to set (GH #10011)."
  (refused nil))

(defstruct (peer-op (:constructor make-peer-op))
  kind        ; :state-create :authored :purge :barrier :shutdown :local-write
  op-id origin lamport tx-id
  writes      ; list of tx-write (state-create / authored)
  (size 0)    ; octets of what it writes, as sent (GH #10011)
  pull        ; the PEER-PULL that brought it; NIL: room is not asked for
  ids         ; list of node-ids (purge)
  full-p      ; the barrier of a full resync
  purge-rest-p ; and that is to purge what it did not ship
  thunk       ; a 0-arg fn to run on the writer thread (:local-write) -- funnels a
              ; user/app write through the SAME single writer as replication apply
  reply)      ; reply mailbox (barrier / local-write)

;;; ---------------------------------------------------------------------------
;;; Branch B: apply an authored op THROUGH the merge resolver (B2d).
;;;
;;; When an incoming authored update touches a node this replica already holds,
;;; resolve the divergence field-by-field (peer-merge.lisp) instead of
;;; overwriting.  This runs on the DEVICE pull-apply here and on the hub push
;;; re-home -- conflicts are symmetric.  With no MERGE-POLICY each field goes by
;;; its later edit (GH #566).
;;; ---------------------------------------------------------------------------

(defun peer-local-node (id graph)
  "The replica's live local vertex or edge with ID, its DATA loaded, or NIL.
DATA does not load itself, and a merge into a node nobody had read kept
none of its fields (GH #560)."
  (let ((node (or (lookup-vertex id :graph graph)
                  (lookup-edge id :graph graph))))
    (when node
      (maybe-init-node-data node :graph graph))
    node))

;;; RECORD-PEER-CONFLICT / GET-PEER-CONFLICTS + the enumeration/resolution API now
;;; live in peer-merge.lisp (the durable, idempotent B3 conflict store).

(defun peer-merge-write (graph write lamport origin)
  "Resolve one incoming authored WRITE against the locally-held node.  Returns
(values FINAL-WRITE STAMP-UPDATES CONFLICTS): FINAL-WRITE is the tx-write to apply
(the incoming write, or -- for an update of a held node -- one to the merged
state, which takes the place of the incoming one in the write's own node);
STAMP-UPDATES a list of (node-id slot lamport origin); CONFLICTS a list of
PEER-CONFLICT.  A create, a delete, or an update of a node that is not here
applies verbatim and stamps every field with the incoming (lamport, origin)."
  (let* ((new (node write))
         (nid (id new))
         (local (and (typep write 'tx-update) (not (typep write 'tx-delete))
                     (peer-local-node nid graph))))
    (if (null local)
        (values write
                (loop for (slot . nil) in (data new) collect (list nid slot lamport origin))
                nil)
        (multiple-value-bind (merged stamps conflicts)
            (merge-authored-fields (merge-policy-for new graph)
                                   (type-of new) nid
                                   (node-fields local) (node-fields new)
                                   (node-fields (old-node write))
                                   lamport origin (node-field-stamps graph nid))
          (values (make-instance 'tx-update
                                 :node (set-node-fields new merged)
                                 :old-node local)
                  (loop for (slot . stamp) in stamps
                        collect (list nid slot (car stamp) (cdr stamp)))
                  conflicts)))))

(defun shipped-node-write (write graph)
  "WRITE, the create of a node a hub ships, or the update it is of a live copy
here.  Applied as a create, it left that copy's values in the views and the
indexes, and was counted twice in a view's totals (GH #564)."
  (let ((new (node write))
        (local (peer-local-node (id write) graph)))
    (cond ((or (null local) (deleted-p local) (eq local new))
           write)
          (t
           ;; What a create does and an update does not, for a copy that a
           ;; killed device has in its table and not in every index.
           (add-node-to-indexes new graph :unless-present t)
           (setf (written-p new) t)
           (make-instance 'tx-update :node new :old-node local)))))

(defmacro with-pulled-writes ((graph) &body body)
  "BODY, which applies pulled writes to the device GRAPH, with the
pull-pending marker down.  If BODY does not finish, the marker stays down
until an open has repaired GRAPH (GH #573)."
  (let ((g (gensym "GRAPH")) (done (gensym "DONE")))
    `(let ((,g ,graph)
           (,done nil))
       (note-peer-pull-pending ,g)
       (unwind-protect
            (multiple-value-prog1 (progn ,@body)
              (setf ,done t))
         (unless ,done
           (setf (pull-damaged-p ,g) t))))))

(defmacro with-pull-lock ((graph) &body body)
  "BODY, which applies what GRAPH is sent, past its gate and under its
manager lock.  Its warnings come once the lock is released, and the
pull is whole by then (GH #10029)."
  `(with-warnings-after
     (%with-gate-and-manager-lock (,graph)
       ;; Not over a commit that is in the log and was not applied
       ;; whole (GH #10078).
       (check-store-not-stopped ,graph)
       (settle-unmarked-files (transaction-manager ,graph))
       ,@body)))

(defun apply-pulled-writes (writes graph epoch)
  "Put WRITES, pulled at the hub's EPOCH, in the heap of the device GRAPH, whose
manager lock the caller holds.  The versions they replace are freed when
nothing is being read, and else with the next update of the node: EPOCH can be
below theirs, and REAP-OLD-VERSIONS goes by epochs (GH #564)."
  ;; First: an open that repairs a cut pull keys its nodes by their
  ;; origins (GH #10041).
  (dolist (w writes)
    (unless (typep w 'tx-delete)
      (note-node-origin (node w) graph)))
  (apply-tx-writes writes graph)
  ;; Keep the device's tx-id-counter above it, so that a later LOCAL edit can
  ;; see the nodes (B2d-2b).
  (peer-observe-epoch graph epoch)
  (unless (reap-safe-floor (transaction-manager graph))
    (reap-old-versions writes graph)))

(defun apply-pulled-write-to-vector-segments (write graph)
  "Bring GRAPH's vector segments up to WRITE.  As a commit does, but nothing has
checked the length of a pulled vector.  One of another length than the segment
holds says that the hub has changed to it, so the segment is built again at that
length.  Nodes still of the old one are left out until their edit comes, and so
is a vector of this device's own that the merge has kept (GH #567)."
  (let ((node (node write)))
    (dolist (slot (node-vector-index-slots (class-of node)))
      (let* ((key (%segment-key node slot))
             (segment (gethash key (vector-segments graph)))
             (vector (and (not (deleted-p node))
                          (%node-segment-value node slot)))
             (fits-p (or (null vector) (null segment)
                         (= (length vector) (segment-dimension segment)))))
        (cond ((null vector)
               (when segment (segment-remove segment (id node))))
              (fits-p
               (segment-put (%ensure-segment graph (car key) slot
                                             (length vector))
                            (id node) vector))
              ((not (and (typep write 'tx-update)
                         (equalp vector (%node-segment-value (old-node write)
                                                             slot))))
               ;; NODE is on the heap, so it is among those found.
               (rebuild-vector-segment graph (car key) slot
                                       :dimension (length vector))))))))

(declaim (notinline apply-pulled-writes-to-indexes)) ; a test swaps it
(defun apply-pulled-writes-to-indexes (writes graph)
  "Bring GRAPH's views and indexes up to WRITES, which are on the heap.  The
caller holds the manager lock."
  (apply-tx-writes-to-views writes graph)
  (apply-tx-writes-to-spatial-index writes graph)
  (dolist (w writes)
    (apply-pulled-write-to-vector-segments w graph))
  (apply-tx-writes-to-unique-indexes writes graph)    ; #6
  (apply-tx-writes-to-secondary-indexes writes graph)
  (apply-tx-writes-to-count-indexes writes graph))    ; GH #361

(defun apply-peer-create-writes (graph tx-id writes
                                 &optional origin
                                   (unpushed-p (constantly nil)))
  "Apply state-sync create WRITES on the device with no cursor advance (state-sync
is out of the authored-feed band -- it must not move the pull cursor).  Idempotent
upsert by node UUID: *ADD-TO-INDEXES-UNLESS-PRESENT-P* makes a refresh re-pull
safe.  TX-ID is the shipped node's hub commit epoch, used as the MVCC stamp.
ORIGIN is the shipped node's origin, recorded for any :ORIGIN-scoped unique
partition (#6).

Returns the ids of the nodes the hub is to ship again: those UNPUSHED-P says the
device has an edit of to push.  The hub has yet to merge that edit, and will
not send it back to its author, so the node here stays as it is.  One that is
not here is applied even then: it hides nothing, and an edge may need it
(GH #564)."
  (let ((*commit-epoch* tx-id)
        (*add-to-indexes-unless-present-p* t)
        (*peer-apply-origin* origin)
        (again '())
        (final '()))
    ;; No commit between the question and the write: it would be lost.  Nor
    ;; between the write and the indexes, which would keep an entry of the
    ;; shipped value (GH #564, #568).
    (with-pull-lock (graph)
      (dolist (w writes)
        (let ((edited-p (funcall unpushed-p (id w))))
          (when edited-p
            (push (id w) again))
          (unless (and edited-p (peer-local-node (id w) graph))
            (push (shipped-node-write w graph) final))))
      (setf final (nreverse final))
      (when final
        (with-id-file (graph)
          (holding-off-interrupts
            (with-pulled-writes (graph)
              (apply-pulled-writes final graph tx-id)
              ;; The stamps here are of values that are gone.  One could be
              ;; past the hub's next edit of its field (GH #565).
              (apply-stamp-changes
               graph (mapcar (lambda (w) (list (id w))) final))
              ;; For a restart: the cursor moves only at the end of the pull.
              (persist-highest-transaction-id tx-id graph)
              (apply-pulled-writes-to-indexes final graph))))))
    again))

(defun apply-peer-authored-op (graph op)
  "Apply an AUTHORED op on the device: dedup by op-id (PT-1), record the
conflicts of its merge, apply, advance the pull cursor, then record the op-id.
Returns T if applied, NIL if a duplicate.

NB (PT-3): full crash-atomicity of the op-id-index update with the apply lands
with the durable authored-op .txn path in the cursor-resumed-stream increment;
here state-sync (the only thing Branch A's pull emits) is UUID-idempotent and
needs no op-id dedup, so this path is exercised only once the hub emits authored
ops."
  (if (op-applied-p graph (peer-op-op-id op))
      nil
      (let ((*commit-epoch* (peer-op-tx-id op))
            (*add-to-indexes-unless-present-p* t)
            (*peer-apply-origin* (peer-op-origin op))   ; #6 :ORIGIN partition
            (lamport (peer-op-lamport op))
            (origin (peer-op-origin op))
            (final-writes '())
            (stamp-updates '())
            (conflicts '()))
        ;; No commit until all of it is done, as in APPLY-PEER-CREATE-WRITES.
        ;; One before the stamps and the clock would be stamped below the
        ;; value it replaces (GH #564, #568).
        (with-pull-lock (graph)
          ;; B2d: resolve each write through the merge policy (a no-op
          ;; overwrite when no policy is set or the node isn't held / not a
          ;; vertex update).
          (dolist (w (peer-op-writes op))
            (multiple-value-bind (fw stamps confs)
                (peer-merge-write graph w lamport origin)
              (push fw final-writes)
              (setf stamp-updates (nconc stamp-updates stamps))
              (setf conflicts (nconc conflicts confs))))
          (setf final-writes (nreverse final-writes))
          ;; Before the writes: once a value the merge took is applied, a
          ;; merge of the op again has nothing to surface (GH #558).
          (dolist (c conflicts)
            (setf (peer-conflict-op-id c) (peer-op-op-id op)))
          (record-peer-conflicts graph conflicts)
          (holding-off-interrupts
            (with-pulled-writes (graph)
              (apply-pulled-writes final-writes graph (peer-op-tx-id op))
              (apply-pulled-writes-to-indexes final-writes graph))
            ;; Stamp the fields that took a new value.
            (apply-stamp-changes graph (stamp-changes stamp-updates))
            (persist-peer-pull-cursor (peer-op-tx-id op) graph)
            (record-applied-op graph (peer-op-op-id op) lamport)
            ;; B1/PT-8: advance our Lamport clock past the stamp we just
            ;; applied.
            (peer-observe-lamport graph lamport)))
        t)))

;;; ---------------------------------------------------------------------------
;;; Branch B: HUB re-home of a device-pushed authored op (B2d-2).
;;;
;;; The device pull-apply above (APPLY-PEER-AUTHORED-OP) runs on the single-writer
;;; funnel and does NOT re-journal -- a device never re-journals ops (design §5).
;;; The hub is the system of record: when it applies a device push it must RE-JOURNAL
;;; the result under a fresh hub-seq so every OTHER device pulls it, while preserving
;;; the ORIGINAL op-id/origin/lamport (so the author dedups its own bounce-back).  So
;;; re-home goes through a normal journaling WITH-TRANSACTION -- and, because the hub
;;; is multi-writer, the merge must run read-merge-write INSIDE the transaction body
;;; so an OCC retry re-reads the local node and re-merges (design §13).
;;; ---------------------------------------------------------------------------

(defun edge-multiplicity-conflicts (graph policy edge origin lamport)
  "B3-2b: if EDGE is in bucket :safety-surface-edge and its SOURCE already
holds a live edge of the same type -- a concurrent replacement -- surface ONE
multiplicity conflict (keyed on the source vertex; both edges are kept, since
edges union).  Returns a list of 0 or 1 peer-conflict.  Runs at re-home only
(the hub is where the replacements converge); a device just pulls both edges
via the union, no per-device surface."
  (when (and policy (typep edge 'edge)
             (eq :safety-surface-edge (merge-policy-edge-bucket policy (type-of edge))))
    (let* ((src (lookup-vertex (from edge) :graph graph))
           (siblings (and src (outgoing-edges src :graph graph :edge-type (type-of edge)
                                              :include-subclasses-p nil))))
      (setf siblings (remove-if (lambda (e) (equalp (id e) (id edge))) siblings))
      (when siblings
        (list (make-peer-conflict
               :node-id (from edge) :slot :find-of-type :bucket :safety-surface-edge
               :kept-value (to (first siblings)) :kept-origin nil
               :loser-value (to edge) :loser-origin origin :loser-lamport lamport))))))

(defun rehome-one-write (graph policy write lamport origin)
  "Apply one re-homed WRITE inside the CURRENT hub transaction, returning (values
STAMP-UPDATES CONFLICTS).  An update of a held node is merged field-by-field
 (off the live local node, read here so an OCC retry re-merges); a create, a
delete or an update of an unheld node applies verbatim.  POLICY, the application's or NIL,
is for the removal and the multiplicity of edges.  STAMP-UPDATES is for
TX-STAMPS.  A third value is true when a field of the op lost to a later edit."
  (let* ((incoming (node write))
         (nid (id incoming))
         (local (peer-local-node nid graph)))
    (cond
      ((typep write 'tx-delete)
       ;; "Still live at the hub" = present AND not already soft-deleted (a purged/
       ;; removed edge is still returned by lookup, deleted-p T).
       (let ((live (and local (not (deleted-p local)))))
         (cond
           ;; B3-2: a device removing a safety-bearing edge that is STILL LIVE at the hub
           ;; SURFACES (direction-gated: only this re-home path, only when live) and the
           ;; edge is KEPT -- a safety relationship is never dropped from the authoritative
           ;; record without operator sign-off.  A hub-originated removal reaches devices on
           ;; the pull path (peer-merge-write applies deletes verbatim, no surface), so
           ;; authoritative deletions still propagate cleanly.
           ((and live policy (typep incoming 'edge)
                 (eq :safety-edge (merge-policy-edge-bucket policy (type-of incoming))))
            (values nil
                    (list (make-peer-conflict
                           :node-id nid :slot :presence :bucket :safety-edge
                           :kept-value (string-downcase (symbol-name (type-of local)))
                           :kept-origin nil
                           :loser-value "removed"
                           :loser-origin origin :loser-lamport lamport))))
           (t
            (when live (delete-node local graph))
            (values (list (list nid)) nil)))))
      ((null local)
       ;; New to the hub -- recreate with the incoming state, stamp every field.  For
       ;; an edge, carry FROM/TO/WEIGHT (separate slots, not in DATA).
       ;; B3-2b: a 2nd concurrent :safety-surface-edge edge on the same source
       ;; SURFACES a multiplicity conflict (both edges kept -- edges union).  Check
       ;; BEFORE the create so the incoming edge is not its own sibling.
       ;; *INITIALIZING-NODE* around the internal construction only -- see
       ;; COPY-NODE, transactions.lisp (GH #135).
       (let ((conflicts (edge-multiplicity-conflicts graph policy incoming origin lamport))
             (n (let ((*initializing-node* t))
                  (make-instance (type-of incoming)
                                 :id nid :type-id (type-id incoming)
                                 :revision 0))))
         (setf (data n) (copy-tree (data incoming))
               (bytes n) (serialize (data incoming)))
         (when (typep incoming 'edge)
           (setf (from n) (from incoming)
                 (to n) (to incoming)
                 (weight n) (weight incoming)))
         (create-node n graph)
         (values (loop for (slot . nil) in (data incoming)
                       collect (list nid slot lamport origin))
                 conflicts)))
      (t
       (multiple-value-bind (merged stamps conflicts lost-p)
           (merge-authored-fields (merge-policy-for incoming graph)
                                  (type-of incoming) nid
                                  (node-fields local) (node-fields incoming)
                                  (node-fields (old-node write))
                                  lamport origin (node-field-stamps graph nid))
         (update-node (set-node-fields (copy local) merged) graph)
         (values (loop for (slot . stamp) in stamps
                       collect (list nid slot (car stamp) (cdr stamp)))
                 conflicts
                 lost-p))))))

;; NOTINLINE so A-TRANSIENT-FAILURE-STILL-PROPAGATES can intercept this
;; with an FDEFINITION swap: ECL compiles %REHOME-OR-REJECT's same-file
;; call into a direct C call, bypassing the symbol, so the injected
;; failure was never observed on ECL.  Same reason as %MUNMAP-OR-WARN
;; (mmap.lisp).  Costs one indirect call per pushed op.
(declaim (notinline rehome-authored-op))
(defun rehome-authored-op (graph op)
  "Hub re-home of a device-pushed AUTHORED op: dedup by op-id, then apply through a
JOURNALING transaction (so every other device pulls the result), MERGING each held-
node update field-by-field inside the transaction body, and preserving the original
op-id/origin/lamport on the re-journaled feed entry (via *PEER-REHOME-OP*, design
§5).  The conflicts the merge surfaces and its per-field stamps go with the
transaction, which records them as it commits (GH #558, #562): those of the OCC
attempt that commits, and no other's.  The commit waits for no flush, unless
GRAPH is :STRICT: the caller flushes before it tells the device (GH #10098).
Returns T if applied, NIL if a duplicate, and the ids of the nodes of which a
field lost to a later edit."
  (if (op-applied-p graph (peer-op-op-id op))
      nil
      (let ((policy (merge-policy graph))
            (lamport (peer-op-lamport op))
            (origin (peer-op-origin op))
            (op-id (peer-op-op-id op))
            (lost '()))
        (let ((*peer-rehome-op* (list op-id origin lamport))
              (*graph* graph)
              ;; No flush of its own: PEER-RECEIVE-PUSH flushes once
              ;; before it acknowledges.  A strict hub keeps its way,
              ;; on the disk before applied (GH #10098).
              (*durability* (if (eq :strict (graph-durability graph))
                                *durability*
                                :relaxed)))
          (with-transaction ((transaction-manager graph))
            (let ((stamps '())
                  (conflicts '()))
              (setf lost '())
              (dolist (w (peer-op-writes op))
                (multiple-value-bind (its-stamps its-conflicts lost-p)
                    (rehome-one-write graph policy w lamport origin)
                  (when lost-p
                    (push (id (node w)) lost))
                  (setf stamps (revappend its-stamps stamps)
                        conflicts (revappend its-conflicts conflicts))))
              (dolist (c conflicts)
                (setf (peer-conflict-op-id c) op-id))
              (setf (tx-stamps *transaction*) (nreverse stamps)
                    (tx-conflicts *transaction*) (nreverse conflicts)))))
        ;; Advance the hub clock past the op it just re-homed (its next authored op
        ;; is causally after it), matching the device pull-apply.
        (peer-observe-lamport graph lamport)
        (values t lost))))

(defun %condition-name-string (condition)
  "CONDITION's type as a portable string -- package-qualified when it is not
GRAPH-DB's own, so a device can tell a spacetime refusal from a core one."
  (peer-portable-string
   (let ((*package* (find-package :graph-db)))
     (prin1-to-string (type-of condition)))))

(defun %rehome-or-reject (graph op device-seq)
  "Re-home OP, or REJECT it.  A CONSTRAINT-VIOLATION is deterministic -- a
pure function of the op and the hub's schema, which no retry can change --
so it is recorded as a PEER-REJECTION (durable, on the hub) and returned as
the second value instead of propagating, and PUSH-ACK advances past the op.
Anything else is treated as transient and propagates, leaving PUSH-ACK
below the op so the device re-streams it (GH #151).  Returns
 (values APPLIED-P REJECTION LOST), LOST as from REHOME-AUTHORED-OP."
  (handler-case (multiple-value-bind (applied-p lost)
                    (rehome-authored-op graph op)
                  (values applied-p nil lost))
    (constraint-violation (c)
      (let ((rejection (make-peer-rejection
                        :op-id (peer-op-op-id op)
                        :origin (peer-op-origin op)
                        :lamport (peer-op-lamport op)
                        :device-seq device-seq
                        :condition (%condition-name-string c)
                        ;; What the device may read (GH #584).
                        :message (peer-portable-string
                                  (peer-refusal-text c)))))
        (record-peer-rejection graph rejection)
        ;; The device keeps its value, and the stamp.  The hub's next edit of
        ;; the field has to be past that, or the device refuses it (GH #565).
        (peer-observe-lamport graph (peer-op-lamport op))
        (log:warn "peer push: refused op ~A (device-seq ~A) from ~A: ~A"
                  (peer-id->hex (peer-op-op-id op)) device-seq
                  (peer-id->hex (peer-op-origin op))
                  c)
        (values nil rejection)))))

(defun ship-again (graph device ids)
  "Have the next pull ship DEVICE the nodes IDS as they are: an edit it made of
them has lost.  It need not have the edit that won.  One that set a field to the
value the hub had already is not in the feed (GH #566)."
  (when ids
    ;; A pull that is under way may have shipped them as they were.  Its ack is
    ;; not to count, and it does not once another pull has begun.
    (let ((origin (peer-device-origin-id device)))
      (end-pull graph origin (begin-pull graph origin)))
    (with-recursive-lock-held ((peer-device-lock device))
      (setf (peer-device-manifest device)
            (set-difference (peer-device-manifest device) ids
                            :test #'equalp)))))

(defun peer-receive-push (graph socket device)
  "Hub push-receive (B2d-2b): read the device's streamed authored ops until its
:PUSH-END control, RE-HOME each (§5 -- merge + re-journal under a fresh hub-seq
preserving the author's op-id), and send back the new :PUSH-ACK -- the highest device
feed-seq the hub saw.  Runs on the session thread (the hub is multi-writer, and
REHOME-AUTHORED-OP journals + merges under its own transaction).  A dropped op leaves
PUSH-ACK below it, so the device re-streams it next time (re-deduped by op-id).

An op the hub refuses DETERMINISTICALLY (a CONSTRAINT-VIOLATION) is not
dropped: it is recorded as a rejection, PUSH-ACK advances past it, and the
ack carries it under :REJECTED so the device records it too -- otherwise the
device re-streamed it forever and every later op queued behind it (GH #151)."
  (check-store-not-stopped graph)
  (let ((*graph* graph)
        (high (peer-device-push-ack device))
        (rejected '()))
    (loop
      (let* ((packet (read-packet socket))
             (type (aref packet 9)))
        (cond
          ((= type +peer-meta-type-code+)
           (multiple-value-bind (origin op-id lamport op-class)
               (deserialize-peer-meta packet)
             (let* ((txh (deserialize-tx-header-vector (read-packet socket)))
                    (writes (loop repeat (write-count txh)
                                  collect (deserialize-tx-write-vector (read-packet socket))))
                    (seq (transaction-id txh)))
               (when (= op-class +peer-op-authored+)
                 (multiple-value-bind (applied rejection lost)
                     (%rehome-or-reject
                      graph
                      (make-peer-op :kind :authored :op-id op-id
                                    :origin origin :lamport lamport
                                    :tx-id seq :writes writes)
                      seq)
                   (declare (ignore applied))
                   (ship-again graph device lost)
                   (when rejection
                     (push (peer-rejection->plist rejection) rejected)))
                 (when (> seq high) (setf high seq))))))
          ((= type +plist-packet-type-code+)
           (let ((pl (deserialize-plist-packet packet)))
             (when (eq (getf pl :peer-control) :push-end)
               (return))))
          (t (error "Unknown peer push packet type ~A" type)))))
    ;; Told that its ops were taken, the device does not push them
    ;; again: they are on the disk first, on a relaxed hub too.
    (flush-feed graph)
    (with-recursive-lock-held ((peer-device-lock device))
      (setf (peer-device-push-ack device) high))
    ;; The plist channel admits scalars only (CHECK-PACKET-PLIST), so the
    ;; rejections ride as ONE printed string; PEER-STRING->REJECTIONS reads
    ;; it back the way the channel reads itself, *READ-EVAL* off.
    (peer-write-plist (append (list :peer-control :push-ack :push-ack high)
                              (when rejected
                                (list :rejected (peer-rejections->string
                                                 (nreverse rejected)))))
                      socket)
    high))

(defun peer-purge-node (graph node)
  "Hard-remove NODE from the device: drop it from every index/view (including the
spatial index, for a geometry-bearing vertex OR edge, and the vector segments),
then from its lhash table and the cache.
Unlike a tombstone this leaves nothing to look up -- a captured device must not
even reveal the existence/id of purged (undisclosed) work (design §7).  Its
files still do, until COMPACT-DEVICE rewrites them (GH #570)."
  ;; #6: release the node's unique keys BEFORE removal (reads its :ORIGIN partition,
  ;; still recorded) so the index does not keep a stale holder that would falsely
  ;; reject a future value; then drop its origin.  Guarded so a graph that never
  ;; used unique constraints pays nothing.
  (when (unique-indexes graph)
    (%uix-release node graph))
  ;; General ordered index: release the purged node's index entries too (guarded, so
  ;; a graph with no secondary indexes pays nothing).
  (when (secondary-indexes graph)
    (%ix-release node graph))
  ;; Counting indexes (GH #361): a purge is a delete without a write.
  (when (count-indexes graph)
    (%count-purge node graph))
  ;; Spatial index: an EDGE can carry geometry exactly as a vertex can (the write
  ;; path, REBUILD-SPATIAL-INDEXES and REGENERATE-SPATIAL-INDEX all have an edge
  ;; path), so this is released for both kinds, before the etypecase rather than
  ;; inside one of its branches.  A purge leaves no tombstone and no node, so
  ;; nothing ever visits that index key again: a missed unindex orphans the entry
  ;; permanently, and the id it still names now resolves to nothing.
  (%spatial-unindex-node graph node)
  (%vector-unindex-node graph node)     ; GH #567
  (etypecase node
    (edge
     (remove-from-ve-index node graph)
     (remove-from-vev-index node graph)
     (remove-from-type-index node graph)
     (remove-from-views graph node)
     (lhash-remove (edge-table graph) (id node)))
    (vertex
     (remove-from-type-index node graph)
     (remove-from-views graph node)
     (lhash-remove (vertex-table graph) (id node))))
  (remove-node-origin graph (id node))
  (remove-node-field-stamps graph (id node))
  (remhash (id node) (cache graph)))

(defun peer-purge-pending-file (graph)
  (make-pathname :name "purge-pending" :type "dat" :defaults (location graph)))

(defun apply-peer-purge (graph ids)
  "Purge IDS from the device, edges before vertices (so an edge is gone before the
endpoint it indexes on).  Missing ids are skipped (idempotent).  No commit comes
in between: it would put entries back into the indexes.  The ids are written
down first: a purge stopped part way can leave a node in its table and out of
its type index, and REPAIR-CUT-PULL finishes it (GH #573)."
  (with-pull-lock (graph)
    (let ((nodes (loop for id in ids
                       for node = (or (lookup-edge id :graph graph)
                                      (lookup-vertex id :graph graph))
                       when node collect node))
          (file (peer-purge-pending-file graph)))
      (when nodes
        (with-open-file (out file :direction :output :if-exists :supersede
                                  :if-does-not-exist :create)
          (with-standard-io-syntax
            (prin1 (mapcar #'string-id nodes) out))))
      (holding-off-interrupts
        (with-pulled-writes (graph)
          (dolist (n nodes)
            (when (typep n 'edge) (peer-purge-node graph n)))
          (dolist (n nodes)
            (when (typep n 'vertex) (peer-purge-node graph n))))
        (when (probe-file file)
          (%delete-file file))
        (forget-peer-conflicts graph ids)))))

(defun finish-cut-purge (graph)
  "Purge again the nodes of a purge that was stopped part way, if any."
  (let ((file (peer-purge-pending-file graph)))
    (when (probe-file file)
      (apply-peer-purge graph
                        (mapcar #'read-id-array-from-string
                                (with-open-file (in file)
                                  (with-standard-io-syntax
                                    (let ((*read-eval* nil))
                                      (read in)))))))))

(defun unshipped-node-ids (graph shipped unpushed-p)
  "The nodes of the device GRAPH, deleted ones too, that are not in the id table
SHIPPED and that UNPUSHED-P says have no op to push."
  (let ((ids '()))
    (flet ((note (node)
             (unless (or (gethash (id node) shipped)
                         (funcall unpushed-p (id node)))
               (push (id node) ids))))
      (with-transaction-manager-lock ((transaction-manager graph))
        (map-vertices #'note graph :include-deleted-p t)
        (map-edges #'note graph :include-deleted-p t)))
    ids))

(defun map-unpushed-ops (fn graph &key upto)
  "Call FN on each op in the device GRAPH's feed past its PUSH-ACK, in order:
the packet of its identity, that of its header, and a list of those of its
writes.  A device journals only what it authored, so its whole feed is
pushable.  UPTO is MAP-PEER-OPS's: by itself what is flushed, which is
what may be pushed; :APPENDED for every op the device has yet to push."
  (map-peer-ops fn graph :above (load-peer-push-ack graph) :upto upto))

(defun unpushed-node-ids (graph)
  "An id table of the nodes the device GRAPH's unpushed ops write."
  (let ((ids (make-id-table)))
    (map-unpushed-ops (lambda (meta header writes)
                        (declare (ignore meta header))
                        (dolist (w writes)
                          (setf (gethash (peer-tx-write-node-id w) ids) t)))
                      graph :upto :appended)
    ids))

;;; ---------------------------------------------------------------------------
;;; Compacting a device's store (GH #570).
;;; ---------------------------------------------------------------------------

(define-condition device-not-compactable (error)
  ((graph :initarg :graph :reader device-not-compactable-graph)
   (reason :initarg :reason :reader device-not-compactable-reason))
  (:report (lambda (condition stream)
             (format stream "~A cannot be compacted now: ~A."
                     (graph-name (device-not-compactable-graph condition))
                     (device-not-compactable-reason condition)))))

(defun compact-device (graph)
  "Rewrite the store of the device GRAPH to hold its live nodes and nothing
else, and close it; open it again with the app's own arguments.  Returns
its location (GH #570).  A purge takes a node out of every lookup and leaves
its id and values in the store's files: freed blocks, old versions, unlinked
index nodes, snapshot backups, the log of the device's own ops, a memory
device's journal and image.  None of those survive this; what the file
system and the disk keep is outside the engine.  Signals
DEVICE-NOT-COMPACTABLE, and leaves GRAPH as it was, while it has an op to
push (sync first), a pulled write that failed part way has left it to
repair (open it again first), or a directory it would use is taken
(someone else's, or a replacement's an open could not remove).  Nothing
else may use GRAPH meanwhile; after a crash part way, the
next OPEN-GRAPH finishes or undoes it.  The application's record of
refused ops, rejections.dat, is kept: CLEAR-PEER-REJECTIONS."
  (flet ((refuse (reason)
           (error 'device-not-compactable :graph graph :reason reason)))
    (unless (and (peer-graph-p graph) (eq (peer-role graph) :device))
      (refuse "it is not a peer device"))
    (when (pull-damaged-p graph)
      (refuse "a pulled write failed part way; open it again to repair it"))
    (let ((ops 0))
      (map-unpushed-ops (lambda (&rest packets)
                          (declare (ignore packets))
                          (incf ops))
                        graph :upto :appended)
      (when (plusp ops)
        (refuse (format nil "it has ~D op~:P to push; sync first" ops))))
    (unless (memory-graph-p graph)
      (let ((obstacle (first (%store-replacement-obstacles (location graph)))))
        (when obstacle
          (refuse (format nil "~A is in the way; move it" obstacle))))))
  (if (memory-graph-p graph)
      (%compact-memory-device graph)
      (%compact-disk-device graph)))

(defun %compact-disk-device (graph)
  "COMPACT-DEVICE on disk: replay the live nodes into a fresh store beside
GRAPH's (MIGRATE-GRAPH, which carries the peer sidecars), and put it in
GRAPH's place (%REPLACE-STORE)."
  (let ((name (graph-name graph))
        ;; Through a link, the directory it names is the one replaced.
        (location (%store-directory (location graph)))
        (highest (load-highest-transaction-id graph)))
    (%close-and-clear-marker graph :snapshot-p nil)
    (%replace-store
     location
     (lambda (directory)
       ;; The snapshot prints in *PACKAGE*: in KEYWORD every type and
       ;; symbol value prints whole, and reads back as itself.
       (let ((fresh (let ((*package* (find-package :keyword)))
                      (migrate-graph name location directory))))
         (unwind-protect
              (progn
                ;; Its ids go on from the old store's: an op of the device
                ;; with one at or below the push-ack is never pushed.
                (persist-highest-transaction-id highest fresh)
                ;; The replay keyed :ORIGIN-scoped unique values without
                ;; the nodes' origins; the device's first open rebuilds them.
                (drop-unique-indexes fresh))
           (%close-and-clear-marker fresh :snapshot-p nil))
         (let ((sidecar (unique-index-root-file directory)))
           (when (probe-file sidecar)
             (%delete-file sidecar))))))))

(defun %compact-memory-device (graph)
  "COMPACT-DEVICE in memory: the checkpoint writes the image whole, and
every op the device made is pushed, so its commit log goes, and the
replication logs an older engine left."
  (let ((location (%directory-pathname (location graph))))
    (checkpoint-memory-graph graph)
    (%close-and-clear-marker graph :snapshot-p nil)
    ;; The checkpoint's copies of the peer's files hold what was
    ;; purged as those files did (GH #10119).
    (let ((checkpoints (%checkpoints-root location)))
      (when (%posix-directory-p checkpoints)
        (%delete-checkpoint-tree checkpoints)
        (%posix-fsync-directory (%store-root location))))
    ;; The oldest first: a kill leaves a log that opens (GH #10079).
    (delete-commit-log-segments (merge-pathnames "tx/" location))
    (dolist (log (directory (merge-pathnames "tx/replication-*.log"
                                             location)))
      (%delete-file log))
    location))

(defun make-unpushed-test (graph)
  "A function of a node id: true when the device GRAPH has an op on that node
to push.  It reads the feed when that has grown since it last did; called
without an id, it forgets what it read.  A commit writes the feed under the
manager lock, which the caller holds."
  (let ((tm (transaction-manager graph))
        (size nil)
        (ids nil))
    (flet ((feed-size ()
             (let ((log (commit-log graph)))
               (if log
                   (commit-log-position log)
                   (replication-log-size tm)))))
      (lambda (&optional id)
        (cond ((null id)
               (setf size nil))
              (t
               (unless (eql size (feed-size))
                 (setf size (feed-size)
                       ids (unpushed-node-ids graph)))
               (gethash id ids)))))))

(defun %peer-op-refused (graph op)
  "=> the error that ends the pull that brought OP, or NIL: no room for OP
\(DISK-ROOM-LOW-ERROR, GH #10011), or a store that has stopped
\(STORE-NOT-ACCEPTING-ERROR, GH #10078).  The first op that is refused ends
its pull, whatever comes after: an edit applied would move the cursor past
those that were not."
  (let ((pull (peer-op-pull op)))
    (when pull
      (or (peer-pull-refused pull)
          (unless (eq :barrier (peer-op-kind op))
            (handler-case (progn (check-store-not-stopped graph)
                                 (check-disk-room graph (peer-op-size op))
                                 nil)
              ((or disk-room-low-error store-not-accepting-error) (c)
                (setf (peer-pull-refused pull) c))))))))

(defun peer-writer-loop (graph)
  "The device's single writer (WP-8): drain the mailbox and apply each op.  All
device graph mutations funnel through here, so OCC never contends (PT-5).
Accumulates the ids it durably holds/removed for the pull ack; a :barrier op
reports + resets that accumulator, a :shutdown op ends the thread.

A shipped node that has an edit to push is DEFERRED: it is not acknowledged, and
PEER-SYNC pulls again once it has pushed (APPLY-PEER-CREATE-WRITES, GH #564).

On a disk that is almost full, or once the store has stopped, it applies
nothing more of that PEER-PULL, and its answer to the :barrier is the error
\(GH #10011, #10078)."
  (let ((*graph* graph)
        (mailbox (peer-writer-mailbox graph))
        (unpushed-p (make-unpushed-test graph))
        (deferred (make-id-table))
        ;; state-create node-ids -> manifest additions this pull.  An id table,
        ;; not a PUSHNEW list: it keeps the ack bounded and duplicate-free
        ;; across resumes (unacked creates re-ship after a dropped connection,
        ;; and the accumulator survives it), and a list scan per op made a
        ;; first sync O(ops^2) (GH #260).
        (created (make-id-table))
        (purged '())      ; purge node-ids -> manifest removals this pull
        (kind nil))
    (loop
      (let ((op (receive-message mailbox :timeout 1)))
        (when op
          ;; Progress heartbeat: PEER-SYNC's barrier wait reads this to distinguish a
          ;; slow-but-advancing apply from a wedged writer (see PEER-SYNC).
          (incf (peer-writer-progress graph))
          (setf kind (if (%peer-op-refused graph op)
                         :passed-over
                         (peer-op-kind op)))
          (ecase kind
            (:passed-over               ; the hub sends it again
             (when (eq :barrier (peer-op-kind op))
               (send-message (peer-op-reply op)
                             (%peer-op-refused graph op))))
            (:state-create
             ;; A membership-create: a node ENTERING the device's scope.  Its id
             ;; joins the manifest (reported at the barrier), unless it is
             ;; deferred.  The clock first: an edit of what is shipped has to
             ;; be past it (GH #565).
             (peer-observe-lamport graph (peer-op-lamport op))
             (let ((again (apply-peer-create-writes
                           graph (peer-op-tx-id op) (peer-op-writes op)
                           (peer-op-origin op) unpushed-p)))
               (dolist (w (peer-op-writes op))
                 (let ((defer-p (member (id w) again :test #'equalp)))
                   (remhash (id w) (if defer-p created deferred))
                   (setf (gethash (id w) (if defer-p deferred created)) t)))))
            (:authored
             ;; An edit to a node the device already HOLDS: apply (op-id-deduped),
             ;; but membership is unchanged -- it does NOT join CREATED.
             (apply-peer-authored-op graph op))
            (:purge
             (apply-peer-purge graph (peer-op-ids op))
             (dolist (pid (peer-op-ids op))
               (push pid purged)
               (remhash pid created)
               (remhash pid deferred)))
            (:barrier
             ;; Advance the pull-cursor to the hub's frontier T (carried in TX-ID),
             ;; so it moves even when no authored op touched a held node.  Kept
             ;; separate from HIGHEST-TRANSACTION-ID (the device's own feed-seq) so a
             ;; Branch B device that authors locally does not conflate the two spaces.
             ;;
             ;; A node deferred in a full resync may be on the manifest.  The
             ;; hub's edits of it come only from the feed then, so the cursor
             ;; stays, and nothing is acknowledged: a node that is, must not
             ;; be sent its history from before it was shipped.
             (let ((frontier (peer-op-tx-id op))
                   (taken-p (not (and (peer-op-full-p op)
                                      (plusp (hash-table-count deferred))))))
               (when (and taken-p frontier
                          (> frontier (load-peer-pull-cursor graph)))
                 (persist-peer-pull-cursor frontier graph))
               ;; The frontier T dominates every epoch applied this pull; keep the
               ;; live counter above it so local edits can see all pulled nodes.
               (peer-observe-epoch graph frontier)
               ;; CREATED is the whole scope now.
               (when (and (peer-op-purge-rest-p op) taken-p)
                 (let ((rest (unshipped-node-ids graph created unpushed-p)))
                   (apply-peer-purge graph rest)
                   (setf purged (append rest purged))))
               ;; Hub folds the ack into a set (PEER-PULL-PHASE), so the
               ;; materialized list's order is free.
               (flet ((ids (table)
                        (loop for id being the hash-keys of table collect id)))
                 (send-message (peer-op-reply op)
                               (list :created (and taken-p (ids created))
                                     :purged (copy-list purged)
                                     :deferred (ids deferred)))))
             (clrhash created)
             (clrhash deferred)
             (setf purged '())
             ;; The push comes next, and moves PUSH-ACK.
             (funcall unpushed-p))
            (:local-write
             ;; A user/app write funneled here (WP-8) so it runs on the SAME thread as
             ;; the replication apply -- never a second writer contending with this loop
             ;; (intermittent deadlock on ECL otherwise).  Run the thunk, reply its value
             ;; (or the error), protecting the writer thread from a throw.
             (when (peer-op-reply op)
               (send-message (peer-op-reply op)
                             (list (handler-case (funcall (peer-op-thunk op))
                                     (error (e) (format nil "local-write ERROR: ~A" e)))))))
            (:shutdown
             (return))))))))

(defun peer-enqueue-write (graph thunk)
  "Run THUNK (a graph mutation) on GRAPH's single writer thread and return its value.
Funnels an app/user write through the SAME writer as the replication apply (WP-8), so
on ECL a user write never runs concurrently with the writer-loop (which otherwise
deadlocks intermittently).  Blocks until the writer applies it -- while it waits, it
re-checks writer liveness (see %PEER-AWAIT-BARRIER) rather than racing a deadline, so a
write queued behind a long pull-apply still completes.  Requires GRAPH be a :peer-role
:device peer (its writer-loop is running); signals an error otherwise."
  (let ((mailbox (peer-writer-mailbox graph)))
    (unless mailbox
      (error "peer-enqueue-write: no writer mailbox (graph is not a :device peer)"))
    (let ((reply (make-mailbox)))
      (send-message mailbox (make-peer-op :kind :local-write :thunk thunk :reply reply))
      (car (%peer-await-barrier graph reply 30 300)))))

;;; ---------------------------------------------------------------------------
;;; Device: receive a pull and ack it.
;;; ---------------------------------------------------------------------------

(defun peer-read-and-enqueue (socket graph mailbox pull)
  "Read ONE framed packet from SOCKET and enqueue the decoded op, one of the
PEER-PULL PULL, to MAILBOX (the single writer).  Returns :PULL-END on the
hub's end-of-pull control packet, else T.  Deserialization (which resolves node
type-ids against the schema, so it needs *GRAPH*) happens here on the receive
side; the actual graph mutation happens on
the writer (WP-8)."
  (let* ((*graph* graph)
         (packet (read-packet socket))
         (type (aref packet 9)))
    (cond
      ((= type +peer-meta-type-code+)
       (multiple-value-bind (origin op-id lamport op-class)
           (deserialize-peer-meta packet)
         (let* ((txh (deserialize-tx-header-vector (read-packet socket)))
                (packets (loop repeat (write-count txh)
                               collect (read-packet socket)))
                (writes (mapcar #'deserialize-tx-write-vector packets)))
           (send-message
            mailbox
            (make-peer-op :kind (if (= op-class +peer-op-authored+) :authored :state-create)
                          :op-id op-id :origin origin :lamport lamport
                          :tx-id (transaction-id txh) :writes writes
                          :pull pull
                          :size (reduce #'+ packets :key #'length)))
           t)))
      ((= type +peer-purge-type-code+)
       (send-message mailbox (make-peer-op :kind :purge :pull pull
                                           :ids (deserialize-purge-packet packet)))
       t)
      ((= type +plist-packet-type-code+)
       (let ((pl (deserialize-plist-packet packet)))
         ;; The pull-end control plist (it carries :CURSOR) is returned to the
         ;; caller so it can advance the pull-cursor; any other control is ignored.
         (if (eq (getf pl :peer-control) :pull-end) pl t)))
      (t
       (error "Unknown peer packet type ~A" type)))))

(defun peer-device-auth-plist (graph &key full-resync)
  "What a device sends to authenticate + drive a pull: origin, its PULL-CURSOR
(the op-stream lower bound), :PEER-PROTOCOL-VERSION (checked by the hub BEFORE
anything else, GH #206), the same-major schema gate inputs, and optionally
:FULL-RESYNC to ask the hub to re-ship the whole scope (seed/recovery)."
  (list :origin-id (peer-id->hex (origin-id graph))
        :pull-cursor (load-peer-pull-cursor graph)
        :push-ack 0
        :full-resync (and full-resync t)
        :peer-protocol-version *peer-protocol-version*
        :schema-major (first (peer-schema-version graph))
        :schema-minor (second (peer-schema-version graph))
        :replication-key (replication-key graph)))

(defun peer-push-phase (graph socket)
  "Device push-send (B2d-2b): stream the device's OWN authored ops past
PUSH-ACK (MAP-UNPUSHED-OPS) to the hub, then a :PUSH-END control: no held-
filter, unlike the hub's cursor-resumed pull stream.  Read the hub's :PUSH-ACK
reply and persist it so the next push resumes after it.  Returns the acked
feed-seq."
  (let* ((*graph* graph)
         (from (load-peer-push-ack graph)))
    ;; Nothing leaves that the device's disk lacks: a power loss would
    ;; take an op that the hub has, and give its number to another.
    (flush-feed graph)
    (map-unpushed-ops (lambda (meta header writes)
                        (write-packet meta socket)
                        (write-packet header socket)
                        (dolist (w writes) (write-packet w socket)))
                      graph)
    (peer-write-plist (list :peer-control :push-end) socket)
    (let* ((ack (read-plist-packet socket))
           (acked (getf ack :push-ack)))
      ;; Ops the hub refused deterministically: record them here too, so
      ;; the operator can see what did not land, and let PUSH-ACK move
      ;; past them (GH #151).
      (dolist (pl (peer-string->rejections (getf ack :rejected)))
        (let ((r (record-peer-rejection graph (plist->peer-rejection pl))))
          (log:warn "peer push: hub refused op ~A (device-seq ~A): ~A -- ~A; ~
not retried"
                    (getf pl :op-id) (peer-rejection-device-seq r)
                    (peer-rejection-condition r) (peer-rejection-message r))))
      (when (and acked (> acked from))
        (persist-peer-push-ack acked graph))
      (or acked from))))

(defun %peer-await-barrier (graph reply poll stall)
  "Wait for the writer's :barrier reply on REPLY.  The apply of an initial pull can
take arbitrarily long -- it scales with the pulled node count and device speed (a
765-node pull is ~41 s on an ECL/Android device; a bigger working set, minutes) --
so we must NOT race a wall-clock deadline: that spuriously abandons a healthy but
slow apply, leaving the membership un-acked (the hub then re-ships the whole scope
every pull, and purge never fires).  Instead re-check writer LIVENESS every POLL
seconds and keep waiting while the writer thread is alive and its progress counter
is advancing.  Give up only on a genuine fault: the writer thread died, or it is
alive but made no progress for STALL seconds (wedged -- shouldn't happen in the
single-writer funnel, but bounds an otherwise-infinite hang).  Returns the reply
plist, or signals an error: the reply itself when it is one (GH #10011)."
  (let ((writer (peer-writer-thread graph))
        (last (peer-writer-progress graph))
        (idle 0))
    (loop
      (let ((r (receive-message reply :timeout poll)))
        (when (typep r 'error) (error r))
        (when r (return r))
        (let ((now (peer-writer-progress graph)))
          (cond
            ((not (and (threadp writer) (thread-alive-p writer)))
             (error "peer-sync: device writer thread died while applying the pull"))
            ((> now last) (setf last now idle 0))            ; progressing -> keep waiting
            (t (incf idle poll)
               (when (>= idle stall)
                 (error "peer-sync: device writer made no progress for ~D s (wedged?)"
                        stall)))))))))

;; A test swaps it (tests/peer-cut-pull-tests.lisp): ECL would call it
;; directly from PEER-SYNC otherwise.
(declaim (notinline peer-sync-session))

(defun peer-sync-session (graph &key attempts full-resync purge-unshipped
                                  barrier-poll barrier-stall)
  "One connection of PEER-SYNC: handshake (same-major schema gate, WP-6/PT-6),
receive one authority-scoped DELTA pull, apply it through the single writer
(WP-8), advance the pull-cursor to the hub frontier T, ACK the membership delta
(PT-4: manifest advances incrementally, only on this ack), and push.  Returns
the writer's report, a plist of id lists: :CREATED, :PURGED and :DEFERRED."
  (let ((*graph* graph)
        ;; Only a full pull says what is not in the scope.
        (full-resync (or full-resync purge-unshipped))
        (socket nil))
    (unwind-protect
         (progn
           (setf socket (connect-slave-to-master (peer-host graph)
                                                 (replication-port graph)
                                                 :attempts attempts))
           (let ((hs (read-plist-packet socket)))
             (unless (eql (getf hs :peer-protocol-version) *peer-protocol-version*)
               (error "peer protocol version mismatch: hub ~S, device ~S"
                      (getf hs :peer-protocol-version) *peer-protocol-version*))
             (let ((hub-version (list (getf hs :schema-major) (getf hs :schema-minor)))
                   (my-version (peer-schema-version graph)))
               (unless (peer-schema-compatible-p hub-version my-version)
                 (error 'peer-schema-incompatible-error
                        :hub-version hub-version :device-version my-version))))
           (peer-write-plist (peer-device-auth-plist graph :full-resync full-resync) socket)
           (peer-device-accept-auth-ok (read-plist-packet socket)
                                       (%peer-registry graph))
           (let* ((mailbox (peer-writer-mailbox graph))
                  (pull (make-peer-pull))
                  ;; Drain the pull until the pull-end control plist (carries T).
                  (end (loop for r = (peer-read-and-enqueue socket graph mailbox
                                                            pull)
                             when (consp r) return r))
                  (frontier (or (getf end :cursor) 0)))
             ;; Barrier: the writer drains, advances the pull-cursor to T, and
             ;; reports the membership delta (created/purged) it durably applied.
             (let ((reply (make-mailbox)))
               (send-message mailbox (make-peer-op :kind :barrier :tx-id frontier
                                                   :pull pull
                                                   :full-p full-resync
                                                   :purge-rest-p purge-unshipped
                                                   :reply reply))
               (let ((result (%peer-await-barrier graph reply barrier-poll barrier-stall)))
                 (peer-write-plist
                  (list :created (peer-ids->string (getf result :created))
                        :purged  (peer-ids->string (getf result :purged))
                        :pull-cursor (load-peer-pull-cursor graph))
                  socket)
                 ;; B2d-2b: after the pull ack, push the device's own authored ops to
                 ;; the hub for re-home (§5).  Same connection, both directions.
                 (peer-push-phase graph socket)
                 result))))
      (when socket (ignore-errors (usocket:socket-close socket))))))

(defparameter *peer-sync-sessions* 5
  "The most connections one PEER-SYNC makes.  Two are enough, unless nodes it
pulls are edited on the device meanwhile.")

(defun peer-sync (graph &key (attempts 10) full-resync purge-unshipped
                          (barrier-poll 30) (barrier-stall 300))
  "Device entry point: pull the device's scope from the hub, then push the
device's own edits.  A resync is just another call; :FULL-RESYNC has the hub
ship the whole scope, as it is now.

:PURGE-UNSHIPPED is a full resync that also purges every node the hub did not
ship, the device's own included, unless it has an edit to push.  It is for a
device that has kept nodes its hub does not know it was sent (GH #569).

When the hub ships a node that has an edit to push, the device keeps its own
until the hub has had the edit, and then pulls once more: so it ends with what
the hub made of the two (GH #564).  Returns a plist of id lists: the nodes
:CREATED and :PURGED, and those still :DEFERRED, because each time one of them
was edited here again.  An ordinary sync takes these the next time; a full
resync with any is to be run again."
  (let ((created '())
        (purged '())
        (deferred '())
        ;; What a device pulled since its checkpoint is gone, in memory
        ;; after a kill and anywhere after a restore, and what the hub
        ;; took back since may be here again: a full resync that purges
        ;; what it does not ship (GH #573, #569, #10121).
        (lost-p (probe-file (peer-resync-needed-file graph))))
    (loop repeat *peer-sync-sessions*
          do (let ((result (peer-sync-session graph
                                              :attempts attempts
                                              :full-resync full-resync
                                              :purge-unshipped
                                              (or purge-unshipped lost-p)
                                              :barrier-poll barrier-poll
                                              :barrier-stall barrier-stall)))
               (setf created (append (getf result :created) created)
                     purged (append (getf result :purged) purged)
                     deferred (getf result :deferred)))
          while deferred)
    (when deferred
      (log:warn "peer-sync: ~D node~:P edited here during each of ~D pulls; ~
the hub's state of them is still to come"
                (length deferred) *peer-sync-sessions*))
    ;; A deferred node holds back the purge of the full resync.  At
    ;; its end the views and vector segments are built once more, and
    ;; commits wait for that (FINISH-LOST-PULL-RESYNC).
    (when (and lost-p (null deferred))
      (finish-lost-pull-resync graph))
    (list :created created :purged purged :deferred deferred)))

(defun %rebuild-from-nodes (graph)
  "Build the views and indexes of GRAPH again from its nodes."
  (regenerate-all-views graph)
  (regenerate-secondary-indexes graph)
  (regenerate-unique-indexes graph)
  (rebuild-count-indexes graph)
  (regenerate-spatial-indexes graph)
  (regenerate-vector-segments graph))

;; Tests swap it.
(declaim (notinline finish-lost-pull-resync))
(defun finish-lost-pull-resync (graph)
  "The full resync of the device GRAPH, which had lost what it pulled,
has ended with nothing deferred.  The views and the vector segments are
built once more: both leave out an edge whose end is not there, and
nothing puts it back when the end is shipped again.  Both rebuilds
stand readers, since the store is in use here.  The unique and spatial
indexes are not built again: their rebuilds empty them under readers
(GH #10132).  Then the mark is taken up.  A view's function that
signals is logged and leaves the mark, and so does a kill: the next
sync is a full one again.  => true when the mark went (GH #573,
#10121)."
  (let ((mark (probe-file (peer-resync-needed-file graph))))
    (when mark
      (handler-case
          (let ((*graph* graph))
            (regenerate-all-views graph)
            (regenerate-vector-segments graph)
            (with-store-gate (graph)
              (%delete-file mark))
            t)
        (error (c)
          (log:error "~A: its views could not be built again after a ~
full resync (~A); the next sync is a full one again"
                     (graph-name graph) c)
          nil)))))

(defun repair-cut-pull (graph)
  "Put right the device GRAPH, which a kill or an error stopped part way
through a pull, or which was killed before what it pulled was safe
(GH #573).  Its nodes are what was applied, and its views and indexes,
and the sidecars of a disk device, may not agree with them: they are built
again from the nodes.  On disk the hub sends again what the cursor has not
passed.  In memory what was pulled since the last checkpoint is gone,
while the cursor and the applied op-ids say it is here: the next PEER-SYNC
is a full resync that purges what the hub does not ship.  So it is on
disk after a restore from a checkpoint, whose open has put that mark
down itself (%MARK-DEVICE-RESTORED, GH #10121).  A purge that was
stopped part way is finished first."
  (let ((*graph* graph))
    (log:warn "~A: a pull was not finished; rebuilding the views and ~
indexes" (graph-name graph))
    (finish-cut-purge graph)
    (%rebuild-from-nodes graph)
    (when (memory-graph-p graph)
      (%touch-file (peer-resync-needed-file graph)))
    ;; The marker stays down: what was built again is safe only at the
    ;; next clean close or checkpoint, which take it up.
    (setf (pull-damaged-p graph) nil
          (pull-pending-p graph) t)))

;;; ---------------------------------------------------------------------------
;;; Lifecycle: start/stop-replication specialized on peer-graph.
;;;
;;; MAKE-GRAPH / OPEN-GRAPH already call (start-replication graph) and
;;; CLOSE-GRAPH calls (stop-replication graph) for every graph, so specializing
;;; the existing generics on peer-graph wires the peer transport into the normal
;;; lifecycle with no changes to graph.lisp.  Master/slave methods are untouched.
;;; ---------------------------------------------------------------------------

(defmethod start-replication ((graph peer-graph) &key package)
  (declare (ignore package))
  ;; A frozen open never checked this store's ids against the registry, and
  ;; the type table a hub ships describes the REGISTRY while its node heads
  ;; carry the STORE's ids: serving one would corrupt a remote peer (#186).
  (check-replicable graph)
  (setf (stop-replication-p graph) nil
        (replication-ended-by graph) nil)
  ;; On THIS thread, while the caller's *SYSTEM-DIRECTORY* binding is still
  ;; visible: the hub's session threads cannot see it (GH #186).
  (setf (peer-type-registry graph) (ensure-type-registry))
  (ecase (peer-role graph)
    (:hub
     (setf (peer-thread graph)
           (make-replication-thread
            graph (format nil "~A-peer-hub" (graph-name graph))
            (lambda () (peer-server-accept-loop graph)))))
    (:device
     ;; Before anything writes: a pull this device did not finish (GH #573).
     (when (probe-file (peer-pull-pending-file graph))
       (repair-cut-pull graph))
     ;; Start the single-writer funnel; pulls are driven explicitly by PEER-SYNC
     ;; (a Branch A device is read-only and pulls on demand, not a live stream).
     (setf (peer-writer-mailbox graph) (make-mailbox))
     (setf (peer-writer-thread graph)
           (make-replication-thread
            graph (format nil "~A-peer-writer" (graph-name graph))
            (lambda () (peer-writer-loop graph)))))))

(defmethod stop-replication ((graph peer-graph))
  (setf (stop-replication-p graph) t)
  (ecase (peer-role graph)
    (:hub
     (let ((thread (peer-thread graph)))
       (when (and (threadp thread) (thread-alive-p thread))
         (join-thread thread))))
    (:device
     (let ((mailbox (peer-writer-mailbox graph)))
       (when mailbox
         (send-message mailbox (make-peer-op :kind :shutdown))))
     (let ((thread (peer-writer-thread graph)))
       (when (and (threadp thread) (thread-alive-p thread))
         (join-thread thread))))))

;;; ---------------------------------------------------------------------------
;;; Refused pushes (GH #151): an authored op the hub could never accept.
;;; Recorded on the hub when it refuses, and on the device from the push
;;; ack; persisted beside the graph as rejections.dat, the same shape as the
;;; conflict review surface in peer-merge.lisp.
;;; ---------------------------------------------------------------------------

(defstruct (peer-rejection (:constructor make-peer-rejection))
  "An authored op refused DETERMINISTICALLY: OP-ID/ORIGIN/LAMPORT identify it,
DEVICE-SEQ is its feed-seq on the authoring device (the seq PUSH-ACK moved
past), CONDITION the refusing condition's name, MESSAGE its report, AT the
universal time it was recorded."
  op-id origin lamport device-seq condition message
  (at (get-universal-time)))

(defun peer-rejection->plist (r)
  "R as the plist that travels on the push ack and sits in rejections.dat --
ids as hex, strings portable."
  (list :op-id (peer-id->hex (peer-rejection-op-id r))
        :origin (and (peer-rejection-origin r)
                     (peer-id->hex (peer-rejection-origin r)))
        :lamport (peer-rejection-lamport r)
        :device-seq (peer-rejection-device-seq r)
        :condition (peer-portable-string (peer-rejection-condition r))
        :message (peer-portable-string (peer-rejection-message r))
        :at (peer-rejection-at r)))

(defun plist->peer-rejection (pl)
  (make-peer-rejection
   :op-id (peer-hex->id (getf pl :op-id))
   :origin (and (getf pl :origin) (peer-hex->id (getf pl :origin)))
   :lamport (getf pl :lamport)
   :device-seq (getf pl :device-seq)
   :condition (getf pl :condition)
   :message (getf pl :message)
   :at (or (getf pl :at) (get-universal-time))))

(defun peer-rejections->string (plists)
  "PLISTS (PEER-REJECTION->PLIST forms) as one printed string for the push
ack -- keywords, strings and integers only, so PEER-STRING->REJECTIONS can
read it with *READ-EVAL* off, exactly as the plist channel reads itself."
  (with-standard-io-syntax
    (let ((*package* (find-package :keyword)))
      (peer-portable-string (prin1-to-string plists)))))

(defun peer-string->rejections (string)
  "Inverse of PEER-REJECTIONS->STRING; NIL for NIL (an old hub sends none)."
  (when (and string (plusp (length string)))
    (with-standard-io-syntax
      (let ((*package* (find-package :keyword)) (*read-eval* nil))
        (values (read-from-string string))))))

(defgeneric peer-rejections-file (graph)
  (:method (graph)
    (make-pathname :name "rejections" :type "dat" :defaults (location graph))))

(defun persist-peer-rejections (graph &optional (rejections nil given-p))
  "Write REJECTIONS, or those GRAPH holds, which are read under the lock."
  (with-recursive-lock-held ((peer-rejections-lock graph))
    (replace-peer-file (peer-rejections-file graph)
                       (mapcar #'peer-rejection->plist
                               (if given-p
                                   rejections
                                   (peer-rejections graph)))
                       :flush t))
  graph)

(defun load-peer-rejections (graph)
  (let ((file (peer-rejections-file graph)))
    (setf (peer-rejections graph)
          (when (probe-file file)
            (with-open-file (s file :direction :input)
              (with-standard-io-syntax
                (let ((*package* (find-package :graph-db)) (*read-eval* nil))
                  (mapcar #'plist->peer-rejection (read s nil nil)))))))))

(defun record-peer-rejection (graph rejection)
  "Retain REJECTION -- idempotently by op-id, so a device that re-streams an
op before it has read the ack records it once -- and durably: in memory only
once it is on disk, as RECORD-PEER-CONFLICTS.  Returns the retained record."
  ;; The gate, then the lock of what the file keeps (GH #10119).
  (with-store-gate (graph)
    (with-recursive-lock-held ((peer-rejections-lock graph))
      (or (find (peer-rejection-op-id rejection) (peer-rejections graph)
                :key #'peer-rejection-op-id :test #'equalp)
          (let ((all (cons rejection (peer-rejections graph))))
            (persist-peer-rejections graph all)
            (setf (peer-rejections graph) all)
            rejection)))))

(defun get-peer-rejections (graph &key origin)
  "A snapshot list of the refused ops (newest first), optionally those
authored by ORIGIN.  NIL on a graph that has refused nothing."
  (with-recursive-lock-held ((peer-rejections-lock graph))
    (let ((all (copy-list (peer-rejections graph))))
      (if origin
          (remove-if-not (lambda (r) (equalp origin (peer-rejection-origin r)))
                         all)
          all))))

(defun clear-peer-rejections (graph)
  "Forget every recorded rejection (the operator has dealt with them)."
  (with-store-gate (graph)
    (with-recursive-lock-held ((peer-rejections-lock graph))
      (setf (peer-rejections graph) nil)
      (persist-peer-rejections graph))))
