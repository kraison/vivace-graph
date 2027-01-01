(in-package :graph-db)

(alexandria:define-constant +edge-header-size+
    ;; Size, in bytes, of the standard node header, plus two vertex
    ;; ids and a 64-bit weight
    (+ +node-header-size+
       16
       16
       8))

(defclass edge (node)
  ((from :accessor from :initform +null-key+ :initarg :from
         :type (simple-array (unsigned-byte 8) (16))
         :persistent nil :ephemeral nil :meta t)
   (to :accessor to :initform +null-key+ :initarg :to
       :type (simple-array (unsigned-byte 8) (16))
       :persistent nil :ephemeral nil :meta t)
   (weight :accessor weight :initform 1.0 :initarg :weight :type float
           :persistent nil :ephemeral nil :meta t))
  (:metaclass node-class))

(defmethod (setf weight) :before (new-value (edge edge))
  (declare (ignore new-value))
  (when *transaction* (%check-node-not-committing edge 'weight)))

(defmethod print-object ((node edge) stream)
  (format stream "#<~A ~S REV ~S (~S -> ~S)>"
          (type-of node) (string-id (id node))
          (revision node) (string-id (from node))
          (string-id (to node))))

(defun %make-edge (&key id type-id revision deleted-p data-pointer data bytes from
                     to weight written-p heap-written-p type-idx-written-p
                     ve-written-p vev-written-p views-written-p
                     commit-epoch prev-pointer (class 'edge) graph)
  ;; ECL ONLY: construct the target CLASS directly (ECL's CHANGE-CLASS leaks per
  ;; call -- #47), giving up the node buffer pool on ECL.  SBCL/CCL/LispWorks
  ;; keep the pooled base EDGE + CHANGE-CLASS path (no leak, pool is a perf win).
  (let ((edge #+ecl (let ((*initializing-node* t)) (make-instance class))
              #-ecl (get-edge-buffer)))
    ;; A pooled instance has no id.  A known store tag goes into the id
    ;; (GH #169).
    (cond (id
           (setf (id edge) id))
          ((and graph (store-id graph))
           (setf (id edge) (gen-edge-id (store-id graph))))
          ((equalp +null-key+ (id edge))
           (setf (id edge) (gen-edge-id))))
    (when from (setf (from edge) from))
    (when to (setf (to edge) to))
    (when weight (setf (weight edge) weight))
    (when type-id (setf (type-id edge) type-id))
    (when revision (setf (revision edge) revision))
    (when commit-epoch (setf (commit-epoch edge) commit-epoch))
    (when prev-pointer (setf (prev-pointer edge) prev-pointer))
    ;; Flags
    (when deleted-p (setf (deleted-p edge) deleted-p))
    (when written-p (setf (written-p edge) written-p))
    (when heap-written-p (setf (heap-written-p edge) heap-written-p))
    (when type-idx-written-p (setf (type-idx-written-p edge) type-idx-written-p))
    (when ve-written-p (setf (ve-written-p edge) ve-written-p))
    (when vev-written-p (setf (vev-written-p edge) vev-written-p))
    (when views-written-p (setf (views-written-p edge) views-written-p))

    (when data-pointer (setf (data-pointer edge) data-pointer))
    (when data (setf (data edge) data))
    (when bytes (setf (bytes edge) bytes))
    ;; Non-ECL: promote the pooled base EDGE to its subclass (unchanged; no leak
    ;; on these impls).  On ECL EDGE is already CLASS.
    #-ecl (change-node-class edge class)
    ;; ECL: EDGE is already CLASS; run the initform pass CHANGE-CLASS
    ;; would have performed (GH #312).
    #+ecl (%apply-missing-initforms edge)
    edge))

(defun serialize-edge-head (mf e offset)
  ;; Build the whole edge head (node head + from + to + weight) in one vector
  ;; and move it with a single SET-BYTES (see SERIALIZE-NODE-HEAD).
  (let ((vec (make-byte-vector +edge-header-size+))
        (i 0))
    (setq i (pack-node-head vec 0 e))      ;; i now past the node head
    (replace vec (from e) :start1 i)       (incf i 16)
    (replace vec (to e)   :start1 i)       (incf i 16)
    (pack-uint vec i (ieee-floats:encode-float64 (weight e)) 8)
    (set-bytes mf vec offset +edge-header-size+)
    (+ offset (1- +edge-header-size+))))

(defun deserialize-edge-head (mf offset)
  (multiple-value-bind
        (deleted-p written-p heap-written-p type-idx-written-p views-written-p
                   ve-written-p vev-written-p type-id revision pointer
                   commit-epoch prev-pointer offset)
      (funcall *node-head-reader* mf offset)
    (let* ((subclass (if (eq type-id 0)
                         'edge
                         (let ((type-meta
                                 (or (lookup-node-type-by-id
                                      type-id :edge)
                                     (adopt-node-type-by-id
                                      type-id :edge))))
                           (node-type-name type-meta))))
           ;; The reader sets the id; none is drawn for it (GH #10028).
           (e (%make-edge
               :class subclass
               :id +null-key+
               :deleted-p deleted-p
               :written-p written-p
               :heap-written-p heap-written-p
               :type-idx-written-p type-idx-written-p
               :views-written-p views-written-p
               :ve-written-p ve-written-p
               :vev-written-p vev-written-p
               :type-id type-id
               :revision revision
               :data-pointer pointer
               :commit-epoch commit-epoch
               :prev-pointer prev-pointer
               :from (let ((vec (get-buffer 16)))
                       (dotimes (i 16)
                         (setf (aref vec i) (get-byte mf (incf offset))))
                       vec)
               :to (let ((vec (get-buffer 16)))
                     (dotimes (i 16)
                       (setf (aref vec i) (get-byte mf (incf offset))))
                     vec)
               :weight (let ((int 0))
                         (dotimes (i 8)
                           (setq int (dpb (get-byte mf (incf offset))
                                          (byte 8 (* i 8)) int)))
                         (ieee-floats:decode-float64 int)))))
      e)))

(defun make-edge-table (location &key (key-test 'uuid-array-equal)
                                   (base-buckets (expt 2 18)))
  (let ((table
         (make-lhash :test key-test
                     :location location
                     :value-bytes +edge-header-size+
                     :bucket-size 24
                     :buckets base-buckets
                     :key-serializer 'serialize-key
                     :key-deserializer 'deserialize-key
                     :value-serializer 'serialize-edge-head
                     :value-deserializer 'deserialize-edge-head)))
    table))

(defmethod lookup-edge ((id string) &key (graph *graph*) as-of
                                      (if-reaped :error))
  (lookup-edge (read-id-array-from-string id)
               :graph graph :as-of as-of :if-reaped if-reaped))

(defmethod lookup-edge ((id array) &key (graph *graph*) as-of
                                     (if-reaped :error))
  "Return the edge with the given ID (a 16-byte id array or its string form) in
GRAPH, or NIL if none.  Returns it regardless of its deleted flag; the
generated LOOKUP-<type> functions filter deleted edges.

:AS-OF EPOCH answers at that epoch under a per-call snapshot (GH #115, spec
§3.4; see WITH-AS-OF for the refusals); the result is materialised so it is
safe to READ after the call, and a COPY of it saved inside a transaction
is a new revision over the live head carrying the old values -- the
write's base is the version the transaction sees for the id, never the
object copied (GH #355).

Never a vertex: the node cache is keyed by id alone, so the id of a
vertex can hit it (GH #271, #632)."
  (let ((e (if as-of
               (call-with-read-snapshot
                (lambda ()
                  (let ((e (lookup-object id (edge-table graph)
                                          *transaction* graph)))
                    (when e (ensure-node-bytes e graph))
                    e))
                graph :as-of as-of :if-reaped if-reaped)
               (lookup-object id (edge-table graph) *transaction*
                              graph))))
    (and (typep e 'edge) e)))

(defun lookup-edge-end (id &key (graph *graph*))
  "The vertex or the edge ID names in GRAPH, or NIL.  ID is an id
array or its string form.  For a reader that has an edge's end and
does not know its kind (GH #632)."
  (or (lookup-vertex id :graph graph)
      (lookup-edge id :graph graph)))

(defmethod add-to-ve-index ((edge edge) (graph graph) &key unless-present)
  (let ((in-ve-key (make-ve-key :id (to edge) :type-id (type-id edge)))
        (out-ve-key (make-ve-key :id (from edge) :type-id (type-id edge))))
    (ve-index-push (ve-index-in graph) in-ve-key (id edge)
                   :unless-present unless-present :heap (heap graph))
    (ve-index-push (ve-index-out graph) out-ve-key (id edge)
                   :unless-present unless-present :heap (heap graph))))

(defmethod remove-from-ve-index ((edge edge) (graph graph))
  (let ((in-ve-key (make-ve-key :id (to edge) :type-id (type-id edge)))
        (out-ve-key (make-ve-key :id (from edge) :type-id (type-id edge))))
    (ve-index-remove (ve-index-in graph) in-ve-key (id edge))
    (ve-index-remove (ve-index-out graph) out-ve-key (id edge))))

(defmethod add-to-vev-index ((edge edge) (graph graph) &key unless-present)
  (let ((vev-key (make-vev-key :in-id (to edge)
                               :out-id (from edge)
                               :type-id (type-id edge)))
        (table (vev-index-table (vev-index graph))))
    ;;(log:debug "add-to-vev-index: ~A" vev-key)
    ;;(log:debug "add-to-vev-index: EDGE: ~A" edge)
    (with-locked-hash-key (table vev-key)
      (let ((index-list (%lhash-get table vev-key)))
        (if index-list
            (progn
              ;;(log:debug "add-to-vev-index: Got ~A" index-list)
              (if unless-present
                  (index-list-pushnew (id edge) index-list)
                  (index-list-push (id edge) index-list))
              (%lhash-update table vev-key index-list)
              ;;(log:debug "add-to-vev-index: AFTER PUSH: ~A" index-list)
              )
            (progn
              (setq index-list
                    (make-index-list (heap graph) (id edge)))
              ;;(log:debug "add-to-vev-index: Made new ~A" index-list)
              (%lhash-insert table vev-key index-list)))
        (cache-index-list (vev-index graph) vev-key index-list)))))

(defmethod remove-from-vev-index ((edge edge) (graph graph))
  (let ((vev-key (make-vev-key :in-id (to edge)
                               :out-id (from edge)
                               :type-id (type-id edge)))
        (table (vev-index-table (vev-index graph))))
    (with-locked-hash-key (table vev-key)
      (let ((index-list (%lhash-get table vev-key)))
        (when index-list
          ;;(log:debug "Removing ~A from ~A" edge index-list)
          (remove-from-index-list (id edge) index-list)
          (%lhash-update table vev-key index-list)
          (cache-index-list (vev-index graph) vev-key index-list))))))

(defmethod add-to-type-index ((edge edge) (graph graph) &key unless-present)
  (type-index-push (id edge) (type-id edge) (edge-index graph)
                   :unless-present unless-present))

(defmethod remove-from-type-index ((edge edge) (graph graph))
  (type-index-remove (id edge) (type-id edge) (edge-index graph)))

(defun make-edge (type from to weight data &key id revision deleted-p
                  retry-p
                  (graph *graph*))
  "Create and persist an edge of the type named/identified by TYPE (a node type
name, integer id, or :GENERIC) from node FROM to node TO in GRAPH, with the
given WEIGHT and slot DATA; return it.  FROM and TO may be vertices or edges
(GH #632), id arrays, or id strings.  Must run inside a transaction.  You
normally call the generated MAKE-<type> constructor (e.g. (MAKE-FOLLOWS :FROM
a :TO b)) instead.  :RETRY-P regenerates the id on a duplicate-key collision."
  (when (stringp id)
    (setq id (read-id-array-from-string id)))
  ;; An end is a node of either kind: a vertex or an edge (GH #632).
  (typecase from
    (string (setq from (read-id-array-from-string from)))
    (node (setq from (id from))))
  (typecase to
    (string (setq to (read-id-array-from-string to)))
    (node (setq to (id to))))
  (let ((type-meta (or (and (eq type :generic) :generic)
                       (and (eq 0 type) :generic)
                       (and (integerp type)
                            (lookup-node-type-by-id type :edge :graph graph))
                       (lookup-node-type-by-name type :edge :graph graph))))
    (if type-meta
        (let* ((subclass (if (eq type-meta :generic)
                             'edge
                             (node-type-name type-meta)))
               (bytes (when data (serialize data)))
               (e (%make-edge
                   :class subclass
                   :id (or id (mint-node-id #'gen-edge-id #'edge-table
                                            graph retry-p))
                   :type-id (if (eq type-meta :generic)
                                0
                                (node-type-id type-meta))
                   :revision (or revision 0)
                   :deleted-p deleted-p
                   :written-p nil
                   :from from
                   :to to
                   :weight weight
                   :bytes bytes
                   :data data
                   :graph graph)))
          (setf (bytes e) bytes)
          ;; Stamped from birth: the edge is live for the whole creating
          ;; transaction, long before commit stamps it (GH #53).
          (setf (node-graph e) graph)
          (handler-case
              (create-node e graph)
            (duplicate-key-error (c)
              (if retry-p
                  (let ((*print-pretty* nil))
                    (log:error "EDGE: Duplicate key error: ~A. Retrying MAKE-EDGE"
                               (id e))
                    (make-edge type from to weight data
                               :id (gen-edge-id (and graph (store-id graph)))
                               :revision revision
                               :deleted-p deleted-p :graph graph))
                  (error c)))))
        (error "Unknown edge type ~A" type))))

(defmethod copy-edge ((edge edge))
  (let ((e (copy-node edge)))
    (setf (slot-value e 'from) (slot-value edge 'from)
          (slot-value e 'to) (slot-value edge 'to)
          (slot-value e 'weight) (slot-value edge 'weight))
    e))

(defmethod delete-edge ((edge edge) &key (graph *graph*))
  (when (deleted-p edge)
    (error 'edge-already-deleted-error
           :node edge))
  (delete-node edge graph))

(defun %another-store-open-p (graph)
  "True when any open graph other than GRAPH is registered in *GRAPHS*.
Gates the v5 cross-store scan in %ACTIVE-ENDPOINT-STATUS (GH #208)."
  (maphash (lambda (name g)
             (declare (ignore name))
             (when (and (not (eq g graph)) (graph-open-p g))
               (return-from %another-store-open-p t)))
           *graphs*)
  nil)

;; NOTINLINE: a test counts the calls by swapping the definition
;; (tests/graph-tests.lisp, GH #373; CLAUDE.md, engine traps).
(declaim (notinline %active-endpoint-status))
(defun %active-endpoint-status (id graph &optional class-hint)
  "(values NODE-OR-NIL STATUS) for edge endpoint ID against GRAPH,
for ACTIVE-EDGE-P and COMPACT-EDGES.  The node is a vertex or, for an
edge that ends at an edge, an edge (GH #632); the scan of every open
store for a tagless id finds vertices only.  STATUS is one of:
  :FOUND    -- a live table holds the vertex (GRAPH's own, or another
     open store's -- including a v5 id found by the all-open-stores
     scan, which runs on a miss whenever another store is open;
     measured ~3.5us per open store, affordable here (GH #208)).
  :MISSING  -- disproved without trusting a tag: a same-store v8
     miss, or a v5 miss after (or with no stores to) scan -- a
     completed v5 scan IS disproof, there is no tag to mistrust,
     though it covers OPEN stores only: a v5 vertex in a detached
     store is invisible (a tagless id cannot name it) and its edge
     compacts even under :CONSERVATIVE.
  :ABSENT-IN-STORE -- the tag resolves to an open store whose own
     table misses.
  :DETACHED -- the registry knows the tag; its store is not open.
  :UNKNOWN  -- this system's registry never assigned the tag.
Trap (GH #208, #209): a tag indexes THIS system's registry, but ids
travel -- peer hubs hold device-minted v8 ids verbatim, restores cross
systems -- so :ABSENT-IN-STORE and :UNKNOWN are disproof only where
the tag is trusted.  ACTIVE-EDGE-P counts both (and :DETACHED) as
live; only COMPACT-EDGES' explicit :TRUST-TAGS policy collects them.
RESOLVE-NODE-GRAPH / LOOKUP-VERTEX-ANYWHERE live in interface.lisp,
loaded after this file; resolved at runtime like PIN-READ-EPOCH in
graph-class.lisp."
  ;; An end is a vertex or an edge (GH #632).  The vertex table
  ;; first, since nearly every end is one.  For an id tagged for
  ;; another store, that store next, and this store's edge table only
  ;; when it has no node there: a store holds ids minted elsewhere (a
  ;; replay into a store of another name, a restore across systems,
  ;; GH #209), and one of them may be its own edge.  So an end found
  ;; as a vertex here, or as a node in its tagged store, costs no
  ;; probe it did not cost before.
  (let ((v (lookup-vertex id :graph graph)))
    (if v
        (values v :found)
        (let ((tag (id-store-tag id)))
          (if (and tag (not (eql tag (store-id graph))))
              (multiple-value-bind (other status) (resolve-node-graph id)
                (let ((r (or (and (eq status :resolved)
                                  (lookup-edge-end id :graph other))
                             (lookup-edge id :graph graph))))
                  (if r
                      (values r :found)
                      (values nil (ecase status
                                    (:resolved :absent-in-store)
                                    (:detached :detached)
                                    (:unknown :unknown))))))
              (let ((e (lookup-edge id :graph graph)))
                (cond
                  (e (values e :found))
                  ((and (null tag) (%another-store-open-p graph))
                   ;; GH #244: the edge's class orders the scan.
                   (let ((r (lookup-vertex-anywhere
                             id :class-hint class-hint)))
                     (if (vertex-p r)
                         (values r :found)
                         (values nil :missing))))
                  (t (values nil :missing)))))))))

(defun %end-edge-live-p (edge graph path)
  "True when EDGE, found as the end of another edge, has live ends
itself: liveness is recursive, so a read, a compaction and a snapshot
agree on an edge about an edge whose own end is gone.  The engine's
liveness only, never an add-on's ACTIVE-EDGE-P.  PATH is the ids of
the edges being asked about: an edge met again is a cycle of ends and
counts as live, which ends the recursion (GH #632)."
  (or (member (id edge) path :test #'id-equal)
      (let ((path (cons (id edge) path))
            (hint (class-name (class-of edge))))
        (and (%endpoint-live-p (from edge) graph hint path)
             (%endpoint-live-p (to edge) graph hint path)))))

(defun %endpoint-live-p (id graph &optional class-hint path)
  "True when edge endpoint ID counts as live for ACTIVE-EDGE-P: found and
not deleted, or not disprovable without trusting the tag (GH #208,
#209); COMPACT-EDGES :TRUST-TAGS is the explicit opt-in.  An end that
is an edge must also have live ends (%END-EDGE-LIVE-P, whose PATH this
passes on)."
  (multiple-value-bind (v status)
      (%active-endpoint-status id graph class-hint)
    (ecase status
      (:found (and (not (deleted-p v))
                   (or (not (typep v 'edge))
                       (%end-edge-live-p v (or (node-graph v) graph)
                                         path))))
      ((:detached :unknown :absent-in-store) t)
      (:missing nil))))

(defmethod active-edge-p ((edge edge) &key (graph *graph*) known-live)
  "True when EDGE is not deleted and both its endpoints are live: the
engine's liveness.  An add-on may specialise this to say what a walk
should see, and must then add nothing while *EDGE-LIVENESS-ONLY* is
true, which the engine's own passes bind (GH #630).  An
endpoint whose id is in KNOWN-LIVE, a list, is taken as live without a
lookup: MAP-EDGES passes the vertex an adjacency read is keyed on, which
it checked once for the call, so each emitted edge costs one endpoint
lookup instead of two (GH #373)."
  (let ((hint (class-name (class-of edge))))
    (flet ((live-p (id)
             (or (member id known-live :test #'id-equal)
                 (%endpoint-live-p id graph hint))))
      (and (not (deleted-p edge))
           (live-p (from edge))
           (live-p (to edge))))))

(define-condition edge-rank-cycle (error)
  ((node :initarg :node :reader edge-rank-cycle-node))
  (:report (lambda (c s)
             (format s "~A is, through a chain of ends, its own end: it ~
has no rank.  Only ids a caller chose can make this (GH #632)."
                     (edge-rank-cycle-node c)))))

(defun node-rank (node &key (graph (or (node-graph node) *graph*)))
  "NODE's rank in GRAPH: 0 for a vertex, and for an edge one more than
the greater rank of its two ends.  An end GRAPH does not hold counts
as a vertex.  Signals EDGE-RANK-CYCLE for an edge that is its own end
through any chain: the engine does not check that at write (design
2026-12-16-edge-ends, section 5; GH #632)."
  (let ((ranks (make-hash-table :test 'equalp))
        (path '()))
    (labels ((rank (n)
               (cond ((not (typep n 'edge)) 0)
                     ((gethash (id n) ranks))
                     ((member (id n) path :test #'id-equal)
                      (error 'edge-rank-cycle :node node))
                     (t
                      (push (id n) path)
                      (let ((r (1+ (max (rank (lookup-edge-end
                                               (from n) :graph graph))
                                        (rank (lookup-edge-end
                                               (to n) :graph graph))))))
                        (pop path)
                        (setf (gethash (id n) ranks) r))))))
      (rank node))))

(defmethod edge-exists-p (edge-type (vertex1 node) (vertex2 node)
                          &key (graph *graph*))
  "An active edge of EDGE-TYPE from VERTEX1 to VERTEX2 in GRAPH, or
NIL.  Each is a vertex or an edge (GH #632)."
  (let ((type-meta (or (and (integerp edge-type)
                            (lookup-node-type-by-id edge-type :edge :graph graph))
                       (lookup-node-type-by-name edge-type :edge :graph graph))))
    (when type-meta
      (let* ((type-id (node-type-id type-meta))
             (vev-key (make-vev-key :in-id (id vertex2)
                                    :out-id (id vertex1)
                                    :type-id type-id))
             (index-list (lookup-vev-index-list vev-key graph))
             ;; GH #408: the walk skips the open transaction's own ids,
             ;; the overlay supplies its own live edges (spec §4.3).
             (ov (current-overlay graph)))
        (when index-list
          (map-index-list
           (lambda (edge-id)
             (unless (and ov (overlay-effective-write ov edge-id))
               (let ((edge (lookup-edge edge-id :graph graph)))
                 (when (and edge (written-p edge)
                            (active-edge-p edge :graph graph))
                   (return-from edge-exists-p edge)))))
           index-list
           ;; Under an as-of snapshot, tombstoned entries too: each id
           ;; resolves at E (GH #115 spec §3.3).
           :include-deleted-p (not (null (%as-of-snapshot graph)))))
        (when ov
          (find-if (lambda (e) (active-edge-p e :graph graph))
                   (overlay-edges-between ov (id vertex1) (id vertex2)
                                          (list type-id))))))))

(defun map-edges (fn graph &key collect-p edge-type include-edge-types vertex
                             direction include-deleted-p to-vertex from-vertex
                             exclude-edge-types (include-subclasses-p t)
                             (record-reads t) as-of (if-reaped :error))
  "Call FN on edges of GRAPH.

Narrow the set with :EDGE-TYPE (a single type name or numeric type-id) and/or
:INCLUDE-EDGE-TYPES (a list of either) -- their union is visited; with no type
given, EVERY edge type is visited.  :EXCLUDE-EDGE-TYPES (a list) removes types
from that set.  Unless :INCLUDE-SUBCLASSES-P is NIL (default T) each named type
also matches its subtypes (see RESOLVE-NODE-TYPE-IDS) -- mirroring MAP-VERTICES.
Restrict to a vertex's adjacent edges with :VERTEX plus :DIRECTION (:OUT or :IN),
or to a specific endpoint pair with :FROM-VERTEX and :TO-VERTEX.  Each of the
three takes a vertex or an edge: an edge may end at an edge (GH #632).
Deleted edges are skipped unless :INCLUDE-DELETED-P.  With :COLLECT-P, collect
and return FN's values; otherwise return NIL.  This drives OUTGOING-EDGES /
INCOMING-EDGES.

Per-type walks OVERLAP by default: :INCLUDE-SUBCLASSES-P T expands a parent type
over its subtypes, so summing parent + subtypes double-counts them.  A per-type
sum is comparable to the untyped total only with :INCLUDE-SUBCLASSES-P NIL on
every non-leaf type (GH #219).

NOTE: the fully-untyped, non-adjacency scan (no type and no vertex/endpoint)
walks the raw edge lhash, which reads LIVE edge versions and so BYPASSES MVCC
snapshot isolation -- intended for back-end / admin passes run while the graph is
quiescent.  Every typed or adjacency scan goes through an index + LOOKUP-EDGE and
is snapshot-consistent.  (Generic, type-0 edges appear only in this untyped scan;
typed/adjacency scans skip the 0 sentinel, as they always have.)  Under an as-of
snapshot (WITH-AS-OF, GH #115) the untyped scan is refused.

:AS-OF EPOCH runs the whole call under a fresh per-call snapshot of GRAPH
at EPOCH (GH #115, spec §3.4); an enclosing as-of extent on GRAPH at the
same epoch is inherited instead.  :IF-REAPED as CALL-WITH-READ-SNAPSHOT.
Under an as-of snapshot a typed scan visits every entry ever indexed under
the type, tombstones included, and under the default :IF-REAPED :ERROR it
signals VERSION-REAPED-ERROR for any visited node whose version at EPOCH
was reaped; :IF-REAPED :SKIP skips those reads and counts them
(AS-OF-SKIPPED-COUNT)."
  (when as-of                           ; GH #115 spec §3.4
    (return-from map-edges
      (call-with-read-snapshot
       (lambda ()
         (map-edges fn graph :collect-p collect-p :edge-type edge-type
                    :include-edge-types include-edge-types :vertex vertex
                    :direction direction :include-deleted-p include-deleted-p
                    :to-vertex to-vertex :from-vertex from-vertex
                    :exclude-edge-types exclude-edge-types
                    :include-subclasses-p include-subclasses-p
                    :record-reads record-reads))
       graph :as-of as-of :if-reaped if-reaped)))
  ;; Bind *GRAPH* to GRAPH so the value-deserializer (deserialize-edge-head)
  ;; resolves type-ids against the right schema even when mapping a graph that
  ;; isn't the current *GRAPH* (see the note in MAP-VERTICES).
  (let* ((result nil)
         (*record-reads* (if record-reads *record-reads* nil))
         (*graph* graph)
         ;; Collected edges escape the scan pin -> materialize before FN; a
         ;; side-effect scan runs FN inside the pin so its lazy reads are safe.
         (fn (if collect-p
                 (let ((user-fn fn))
                   (lambda (e) (ensure-node-bytes e graph) (funcall user-fn e)))
                 fn))
         (requested (append (when edge-type (list edge-type)) include-edge-types))
         (excluded (when exclude-edge-types
                     (resolve-node-type-ids exclude-edge-types :edge
                                            :include-subclasses-p include-subclasses-p
                                            :graph graph)))
         ;; Type-ids to scan: the resolved (subclass-expanded) union for a typed
         ;; query, or EVERY edge type for an untyped one.  The all-types list is
         ;; deliberately NOT subclass-expanded -- each concrete type-id is visited
         ;; exactly once, the guard against double-counting a subtype (which would
         ;; otherwise be hit directly AND under its parent).
         (type-ids (if requested
                       (resolve-node-type-ids requested :edge
                                              :include-subclasses-p include-subclasses-p
                                              :graph graph)
                       (list-edge-types graph))))
    (with-read-pin (graph) ; retain whatever versions this scan observes
      ;; GH #115 spec §3.3: membership at E is the tombstone walk.  Under
      ;; as-of each index walk visits tombstoned entries too -- every id
      ;; resolves at E, and EMIT's filter runs on THAT version.
      ;; GH #408: OV as in MAP-VERTICES -- the walks skip an id the open
      ;; transaction wrote, the overlay supplies its own live edges, asked
      ;; for before the walk as FN may write (GH #658).
      (let ((as-of (%as-of-snapshot graph))
            (ov (current-overlay graph))
            ;; GH #373: the endpoints an adjacency read is keyed on are
            ;; the same for every edge of the call; checked once below,
            ;; so ACTIVE-EDGE-P looks only the other endpoint up.
            (known-live nil))
        (flet ((emit (edge)
                 (when (and edge (written-p edge)
                            ;; Explicit :GRAPH, not dynamic *GRAPH* --
                            ;; the wrong-graph pattern (GH #208 unit).
                            (or include-deleted-p
                                (active-edge-p edge :graph graph
                                                    :known-live known-live)))
                   (if collect-p
                       (push (funcall fn edge) result)
                       (funcall fn edge))))
               (emit-own (edge)
                 ;; An own edge has no WRITTEN-P until commit.
                 (when (or include-deleted-p
                           (active-edge-p edge :graph graph
                                               :known-live known-live))
                   (if collect-p
                       (push (funcall fn edge) result)
                       (funcall fn edge))))
               (own-p (eid)
                 (and ov (overlay-effective-write ov eid)))
               (keep-type (tid)
                 (and (plusp tid) (not (member tid excluded)))))
          (cond
            ;; a specific endpoint pair -> vev-index per type-id
            ((and to-vertex from-vertex)
             (setq known-live
                   (and (%endpoint-live-p (id from-vertex) graph)
                        (%endpoint-live-p (id to-vertex) graph)
                        (list (id from-vertex) (id to-vertex))))
             (when (or include-deleted-p known-live)
               (let ((own (and ov (overlay-edges-between
                                   ov (id from-vertex) (id to-vertex)
                                   (remove-if-not #'keep-type type-ids)
                                   :include-deleted-p include-deleted-p))))
                 (dolist (tid type-ids)
                   (when (keep-type tid)
                     (let* ((vev-key (make-vev-key :in-id (id to-vertex)
                                                   :out-id (id from-vertex)
                                                   :type-id tid))
                            (il (lookup-vev-index-list vev-key graph)))
                       (when il
                         (map-index-list
                          (lambda (eid)
                            (unless (own-p eid)
                              (emit (lookup-edge eid :graph graph))))
                          il :include-deleted-p (not (null as-of)))))))
                 (mapc #'emit-own own))))
            ;; a vertex's adjacent edges -> ve-index (in/out) per type-id
            (vertex
             ;; A dead near vertex has no live edge: nothing to walk.
             (unless include-deleted-p
               (setq known-live (and (%endpoint-live-p (id vertex) graph)
                                     (list (id vertex)))))
             (when (or include-deleted-p known-live)
               (let ((own (and ov (member direction '(:in :out))
                               (overlay-edges-at
                                ov (id vertex) direction
                                (remove-if-not #'keep-type type-ids)
                                :include-deleted-p include-deleted-p))))
                 (dolist (tid type-ids)
                   (when (keep-type tid)
                     (let* ((ve-key (make-ve-key :id (id vertex)
                                                 :type-id tid))
                            (il (cond ((eq direction :out)
                                       (lookup-ve-out-index-list ve-key
                                                                 graph))
                                      ((eq direction :in)
                                       (lookup-ve-in-index-list ve-key
                                                                graph))
                                      (t (error "Unknown direction: ~S"
                                                direction)))))
                       (when il
                         (map-index-list
                          (lambda (eid)
                            (unless (own-p eid)
                              (emit (lookup-edge eid :graph graph))))
                          il :include-deleted-p (not (null as-of)))))))
                 (mapc #'emit-own own))))
            ;; typed, no adjacency -> type-index per type-id
            (requested
             (let ((own (and ov (overlay-nodes
                                 ov :edge
                                 (remove-if-not #'keep-type type-ids)
                                 :include-deleted-p include-deleted-p))))
               (dolist (tid type-ids)
                 (when (keep-type tid)
                   (let ((il (get-type-index-list (edge-index graph) tid)))
                     (when il
                       (map-index-list
                        (lambda (eid)
                          (unless (own-p eid)
                            (emit (lookup-edge eid :graph graph))))
                        il :include-deleted-p (not (null as-of)))))))
               (mapc #'emit-own own)))
            ;; fully untyped -> live lhash scan (see NOTE); per-edge
            ;; exclude.  Refused under an as-of snapshot (GH #115, R6).
            (t
             (when as-of
               (error 'as-of-refused :graph graph
                                     :epoch (as-of-epoch as-of)
                                     :reason :untyped-scan))
             ;; Liveness may read this table for an end that is an
             ;; edge, under the split lock the scan holds (GH #632).
             (let ((*lhash-under-scan* (edge-table graph)))
               (map-lhash
                #'(lambda (pair)
                    (let ((edge (cdr pair)))
                      (when (and edge (written-p edge)
                                 ;; Explicit :GRAPH -- see EMIT above.
                                 (or include-deleted-p
                                     (active-edge-p edge :graph graph))
                                 (not (member (type-id edge) excluded)))
                        (setf (id edge) (car pair))
                        ;; The deserializer builds these; a side-effect
                        ;; scan never sees ENSURE-NODE-BYTES (GH #53).
                        (setf (node-graph edge) graph)
                        (if collect-p
                            (push (funcall fn edge) result)
                            (funcall fn edge)))))
                (edge-table graph))))))))
    (when collect-p (nreverse result))))

(defmethod outgoing-edges ((vertex node) &key (graph *graph*) edge-type
                                           include-edge-types
                                           (include-subclasses-p t)
                                           include-deleted-p)
  "Return a list of edges directed out of VERTEX (i.e. whose FROM is VERTEX) in
GRAPH.  VERTEX is a vertex or an edge: an edge's own edges are the ones
that end at it (GH #632).  :EDGE-TYPE restricts to one edge type and
:INCLUDE-EDGE-TYPES to a list of types (their union); with neither, all edge
types are returned.  Unless :INCLUDE-SUBCLASSES-P is NIL (default T) each
named type also matches its subtypes.  :INCLUDE-DELETED-P includes
soft-deleted edges (excluded by default)."
  (map-edges 'identity graph :vertex vertex :edge-type edge-type
             :include-edge-types include-edge-types
             :include-subclasses-p include-subclasses-p :direction :out
             :collect-p t :include-deleted-p include-deleted-p))

(defmethod incoming-edges ((vertex node) &key (graph *graph*) edge-type
                                           include-edge-types
                                           (include-subclasses-p t)
                                           include-deleted-p)
  "Return a list of edges directed into VERTEX (i.e. whose TO is VERTEX) in
GRAPH.  VERTEX is a vertex or an edge (GH #632).  :EDGE-TYPE restricts to one
edge type and :INCLUDE-EDGE-TYPES to a list of types (their union); with
neither, all edge types are returned.  Unless :INCLUDE-SUBCLASSES-P is NIL
(default T) each named type also matches its subtypes.  :INCLUDE-DELETED-P
includes soft-deleted edges (excluded by default)."
  (map-edges 'identity graph :vertex vertex :edge-type edge-type
             :include-edge-types include-edge-types
             :include-subclasses-p include-subclasses-p :direction :in
             :collect-p t :include-deleted-p include-deleted-p))

;; Ill-typed dispatch on the adjacency generics signals the engine's own
;; QUERY-PRECONDITION-ERROR instead of the implementation's
;; no-applicable-method condition -- ECL's is a bare SIMPLE-ERROR the GUI
;; classifier cannot distinguish from a defect (GH #309).
(defmethod no-applicable-method ((gf (eql #'outgoing-edges)) &rest args)
  (declare (ignore args))
  (error 'query-precondition-error
         :reason "OUTGOING-EDGES needs a vertex or an edge as its first ~
argument"))

(defmethod no-applicable-method ((gf (eql #'incoming-edges)) &rest args)
  (declare (ignore args))
  (error 'query-precondition-error
         :reason "INCOMING-EDGES needs a vertex or an edge as its first ~
argument"))

(define-condition compact-trust-tags-on-peer-error (error)
  ((graph :initarg :graph :reader compact-trust-tags-peer-graph))
  (:report
   (lambda (c s)
     (format s "COMPACT-EDGES :POLICY :TRUST-TAGS refused on peer ~
graph ~S: peer tables hold foreign-minted v8 ids whose tags index ~
ANOTHER system's registry, so an unrecognized tag is not disproof of ~
liveness there (GH #209)."
             (compact-trust-tags-peer-graph c)))))

(define-condition compact-trust-tags-no-registry-error (error)
  ((graph :initarg :graph :reader compact-trust-tags-registry-graph))
  (:report
   (lambda (c s)
     (format s "COMPACT-EDGES :POLICY :TRUST-TAGS refused on ~S: no ~
store registry is loaded (*SYSTEM-DIRECTORY* is NIL), so a ~
registered-but-detached tag cannot be told apart from an unassigned ~
one -- :TRUST-TAGS would delete edges to reattachable stores ~
(GH #208, #209)."
             (compact-trust-tags-registry-graph c)))))

(defmethod compact-edges :around ((graph graph) &key policy)
  ;; As COMPACT-VERTICES: past the gate, whole (GH #10119).
  (declare (ignore policy))
  (with-store-gate (graph) (call-next-method)))

(defmethod compact-edges ((graph graph) &key (policy :conservative))
  "Delete and de-index GRAPH's edges whose endpoints are disproved.
:POLICY :CONSERVATIVE (default) compacts only tag-free disproof --
a soft-deleted edge's indexes, a :MISSING endpoint, or a :FOUND
endpoint that is itself deleted.  :POLICY :TRUST-TAGS additionally
compacts :UNKNOWN and :ABSENT-IN-STORE endpoints, treating this
system's tag space as authoritative -- refused on a PEER-GRAPH
(COMPACT-TRUST-TAGS-ON-PEER-ERROR), whose tables hold foreign-tagged
ids, and with no store registry loaded (*SYSTEM-DIRECTORY* NIL,
COMPACT-TRUST-TAGS-NO-REGISTRY-ERROR), where :DETACHED cannot be told
from :UNKNOWN (GH #208, #209).  A :DETACHED endpoint is never
compacted under either policy: its store may reattach.  Returns NIL.
Trap: runs the untyped live-lhash scan -- use on a quiescent graph
only."
  (ecase policy ((:conservative :trust-tags)))
  (when (eq policy :trust-tags)
    (when (typep graph 'peer-graph)
      (error 'compact-trust-tags-on-peer-error :graph graph))
    ;; No registry -> :detached is unreachable (RESOLVE-NODE-GRAPH
    ;; needs *SYSTEM-DIRECTORY* to confirm a tag), so every detached
    ;; tag would classify :UNKNOWN and be collected (GH #208, #209).
    (unless *system-directory*
      (error 'compact-trust-tags-no-registry-error :graph graph)))
  (flet ((endpoint-dead-p (id class-hint)
           (multiple-value-bind (v status)
               (%active-endpoint-status id graph class-hint)
             (ecase status
               ;; An end that is an edge is dead with its own ends,
               ;; so a chain goes in one pass whatever its order;
               ;; an end of unknown tag stays live in the recursion
               ;; even under :TRUST-TAGS, so there it may take two.
               (:found (or (deleted-p v)
                           (and (typep v 'edge)
                                (not (%end-edge-live-p
                                      v (or (node-graph v) graph)
                                      nil)))))
               (:missing t)
               (:detached nil)
               ((:unknown :absent-in-store) (eq policy :trust-tags))))))
    (map-edges (lambda (edge)
                 (when (or (deleted-p edge)
                           (let ((hint (class-name (class-of edge))))
                             (or (endpoint-dead-p (from edge) hint)
                                 (endpoint-dead-p (to edge) hint))))
                   (unless (deleted-p edge)
                     (delete-edge edge :graph graph))
                   (remove-from-type-index edge graph)
                   (remove-from-ve-index edge graph)
                   (remove-from-vev-index edge graph)))
               graph
               :include-deleted-p t)))

(defun map-nodes-inheriting (fn graph owner &key (record-reads t))
  "Call FN on every live node of GRAPH whose class is OWNER or inherits
it: the scan behind a declaration's build, rebuild or audit.  OWNER is
a vertex type, an edge type, or a mix-in that is neither -- a
NODE-CLASS that types of both kinds inherit -- whose registered
subtypes of each kind are scanned (GH #631).

An edge is read past the liveness test: one whose end vertex is gone
is visited, because commit maintenance keeps it in its indexes and a
build must agree with that (GH #630, design 5.9).  A deleted node of
either kind is not visited."
  (let ((class (find-class owner nil)))
    (flet ((live (node) (unless (deleted-p node) (funcall fn node)))
           (inheriting (kind)
             (loop for sub in (find-all-subclass-names class)
                   when (lookup-node-type-by-name sub kind :graph graph)
                     collect sub)))
      (cond ((and class (subtypep owner 'edge))
             (map-edges #'live graph :edge-type owner
                                     :include-deleted-p t
                                     :record-reads record-reads))
            ((or (null class) (subtypep owner 'vertex))
             (map-vertices #'live graph :vertex-type owner
                                        :record-reads record-reads))
            (t
             (let ((vertex-types (inheriting :vertex))
                   (edge-types (inheriting :edge)))
               (when vertex-types
                 (map-vertices #'live graph
                               :include-vertex-types vertex-types
                               :record-reads record-reads))
               (when edge-types
                 (map-edges #'live graph
                            :include-edge-types edge-types
                            :include-deleted-p t
                            :record-reads record-reads))))))))
