(in-package :graph-db)

;;; Index-backed spatial queries (public spatial extension).
;;;
;;; These hit the graph's spatial index for candidate node ids, resolve them to
;;; live nodes, and refine with the exact geometry-ops predicates using each
;;; node's NODE-GEOMETRY.  A node is matched by its representative point: the
;;; point itself for a :POINT geometry, the bounding-box centre otherwise (so
;;; the point-in-region case is exact; extended geometries are approximate).
;;;
;;; Every query takes a required SCOPE as its first argument -- a node-class name,
;;; a list of them, or :ALL -- which both selects the indexes scanned and filters
;;; the results by type.  Both a Lisp API (FIND-NODES-WITHIN / FIND-NODES-NEAR) and
;;; Prolog functors (FIND-WITHIN/3, FIND-NEAR/5) are provided; the functors yield
;;; matching nodes so they compose with graph traversal in a query, e.g.:
;;;   (select-flat (?s) (find-near ?s sensor 45.67 12.34 500.0))

;; Forward references: the (owner . slot) registry lives in spatial-registry.lisp,
;; which loads after this file (it needs the MOP helpers, the graph and the
;; memory-graph backend).  Same idiom graph.lisp uses for the unique/secondary
;; index functions.
(declaim (ftype (function (t t &key (:slot t)) t) %resolve-spatial-scope))
(declaim (ftype (function () t) %forget-spatial-class-memos))
(declaim (ftype (function (t t) t) %scope-admits-p))
(declaim (ftype (function (t) t) all-spatial-indexes))
(declaim (ftype (function (t t t) t) %spatial-index-for))
;; Forward reference: SAVE-SPATIAL-INDEX-ROOTS lives in graph.lisp, which loads
;; before this file but does not depend on it (and vice versa) -- declared for the
;; same reason graph.lisp declares REBUILD-SPATIAL-INDEXES.  (&REST, not &KEY: its
;; single :COMPLETE keyword doesn't need spelling out here.)
(declaim (ftype (function (t &rest t) t) save-spatial-index-roots))


;; NOTINLINE so COUNTING-MATERIALISATIONS can intercept this with an FDEFINITION
;; swap: ECL compiles the same-file call below into a direct C call, bypassing the
;; symbol, so the counter observed nothing and #104's regression test failed against
;; correct code.  Same reason as %MUNMAP-OR-WARN (mmap.lisp).
(declaim (notinline %node-by-id))
(defun %node-by-id (id graph)
  "Resolve a spatial-index id (uuid bytes) to its live node, or NIL."
  (or (lookup-vertex id :graph graph)
      (lookup-edge id :graph graph)))

(defun %geometry-rep-point (geom)
  "Representative (values lat lon) for GEOM: the point itself for a :POINT,
otherwise the centre of its bounding box."
  (if (eq (geometry-kind geom) :point)
      (values (geometry-lat geom) (geometry-lon geom))
      (multiple-value-bind (min-lon min-lat max-lon max-lat) (geometry-bbox geom)
        (values (/ (+ min-lat max-lat) 2) (/ (+ min-lon max-lon) 2)))))

(defun %node-within-area-p (area geom)
  "True if node geometry GEOM lies within AREA.  Exact for a :POINT (always) and
-- with the graph-db/geos add-on -- for extended geometries too.  Without GEOS,
extended geometries fall back to the representative-point approximation (the
historical behaviour), so results are unchanged when the add-on is absent."
  (if (eq (geometry-kind geom) :point)
      (geometry-contains-point-p area (geometry-lon geom) (geometry-lat geom))
      (if *geos-available-p*
          (geometry-contains-geometry-p area geom)
          (multiple-value-bind (lat lon) (%geometry-rep-point geom)
            (geometry-contains-point-p area lon lat)))))

(defun %overlay-spatial-candidates (ov keys types)
  "The open transaction's own live nodes the apply pass will index under
one of KEYS -- (OWNER . SLOT) pairs -- and that TYPES admits
\(GH #410): the overlay's half of %DO-SCOPED-CANDIDATES, at each node's
CURRENT geometry.  No window pre-filter: the body's exact predicate is
the truth, and the write set is small."
  (loop for n in (overlay-live-nodes ov)
        when (and (%scope-admits-p n types)
                  (some (lambda (entry)
                          (member (car entry) keys :test #'equalp))
                        (%node-spatial-keys n)))
          collect n))

(defun %scope-geometry (node keys)
  "The geometry of NODE a scope resolving to KEYS tests: the first of its
%NODE-SPATIAL-KEYS whose key is in KEYS, or NIL (#60, spec §5.4)."
  (loop for (key . geom) in (%node-spatial-keys node)
        when (member key keys :test #'equalp) return geom))

(defmacro %do-scoped-candidates ((node-var geom-var scope graph
                                  &key slot bbox radius (guard t))
                                 &body body)
  "Run BODY with NODE-VAR bound to each live, scope-admitted node whose id came
back from every index in SCOPE, and GEOM-VAR to the geometry the scope tests on
it (%SCOPE-GEOMETRY; a candidate with none is skipped).  SLOT is the query's
:SLOT (#60).  Dedups by node id across indexes, so a node reachable through
two of its own slot-indexes is visited once.

The scope's TYPE FILTER is pushed INTO the index scan as a tag set (GH #104):
each entry carries its node's type tag, so a candidate outside the scope is
rejected without being deduped, consed or -- above all -- materialised.  Before
that, a shared index (the normal outcome of a geometry slot on a mixin) made
every scoped query pay for the whole index's population: 206 results and
29,739 results cost the same 120 ms because the cost tracked candidates, not
answers.  %SCOPE-ADMITS-P still runs on the survivors and remains authoritative
-- the tag set is only ever a conservative pre-filter, and is skipped entirely
for :ALL and for an entry written before the tag existed.

The dedup table is created ONCE here and threaded through every index scan,
rather than each scan building its own and this loop building a second one over
the results; one table, one hash per surviving candidate.

SCOPE is resolved -- and therefore VALIDATED -- BEFORE GUARD is evaluated, so a
query naming a class that is not spatially indexed signals even when its payload
argument is junk too.  Signalling on an unscopeable class is the entire point of
the required scope, and a payload-first guard made it reachable only when the
payload happened to be well formed.

GUARD is the payload-validity test; BBOX / RADIUS are evaluated once, after it
passes, so they may assume a well-formed payload.

Inside an open transaction (GH #410, the #408 rule): an id the transaction
wrote is skipped in the index walk, and after it every own live node whose
current geometry the apply pass will index under one of the scope's keys
runs BODY -- not through SEEN, which the walk marks for a skipped id too."
  (let ((indexes (gensym "IX")) (types (gensym "TY")) (tags (gensym "TAGS"))
        (keys (gensym "KEYS")) (ov (gensym "OV")) (own (gensym "OWN"))
        (seen (gensym "SEEN")) (visit (gensym "VISIT"))
        (idx (gensym "I")) (id (gensym "ID")) (win (gensym "WINDOW"))
        (a (gensym "A")) (b (gensym "B")) (c (gensym "C")) (d (gensym "D")))
    `(multiple-value-bind (,indexes ,types ,tags ,keys)
         (%resolve-spatial-scope ,scope ,graph :slot ,slot)
       (when ,guard
         (let* ((,seen (make-hash-table :test 'equalp))
                (,win ,(or bbox radius))
                (,ov (current-overlay ,graph))
                ;; Before the walk: BODY may write (GH #658).
                (,own (and ,ov (%overlay-spatial-candidates ,ov ,keys
                                                            ,types))))
           (flet ((,visit (,id)
                    (unless (and ,ov (overlay-effective-write ,ov ,id))
                      (let ((,node-var (%node-by-id ,id ,graph)))
                        (when (and ,node-var (not (deleted-p ,node-var))
                                   (%scope-admits-p ,node-var ,types))
                          (let ((,geom-var (%scope-geometry ,node-var ,keys)))
                            (when ,geom-var
                              ,@body)))))))
             (dolist (,idx ,indexes)
               ,(if bbox
                    `(destructuring-bind (,a ,b ,c ,d) ,win
                       (map-spatial-index-bbox #',visit ,idx ,a ,b ,c ,d
                                               :tags ,tags :seen ,seen))
                    `(destructuring-bind (,a ,b ,c) ,win
                       (map-spatial-index-radius #',visit ,idx ,a ,b ,c
                                                 :tags ,tags
                                                 :seen ,seen))))
             (dolist (,node-var ,own)
               (let ((,geom-var (%scope-geometry ,node-var ,keys)))
                 (when ,geom-var
                   ,@body)))))))))

(defun find-nodes-within (scope area &key slot (graph *graph*))
  "Live nodes in SCOPE whose SLOT geometry lies within AREA (a :POLYGON or
:MULTIPOLYGON).  SCOPE is a node-class name, a list of them, or :ALL; it selects
which spatial indexes are scanned AND filters the results by type.  SLOT names
the geometry slot tested; it may be omitted on a class with one geometry slot,
and on a class with several the omission follows *SPATIAL-UNNAMED-SLOT-POLICY*
(#60).  Signals when SCOPE names a class that is not spatially indexed, or a
slot it does not declare.

A :POINT node is judged exactly; an extended-geometry node is judged exactly when
graph-db/geos is loaded, otherwise by its representative point (bbox centre)."
  (let ((result '()))
    (%do-scoped-candidates (node geom scope graph :slot slot
                            :guard (geometryp area)
                            :bbox (multiple-value-bind (mnl mnt mxl mxt)
                                      (geometry-bbox area)
                                    (list mnl mnt mxl mxt)))
      (when (%node-within-area-p area geom)
        (push node result)))
    (nreverse result)))

(defun find-nodes-intersecting (scope area &key slot (graph *graph*))
  "Live nodes in SCOPE whose SLOT geometry INTERSECTS AREA (any geometry kind).
Exact with the graph-db/geos add-on; without it, extended-geometry candidates
use a COARSE bounding-box overlap test (point candidates are always exact).
SCOPE and SLOT are as for FIND-NODES-WITHIN."
  (let ((result '()))
    (%do-scoped-candidates (node geom scope graph :slot slot
                            :guard (geometryp area)
                            :bbox (multiple-value-bind (mnl mnt mxl mxt)
                                      (geometry-bbox area)
                                    (list mnl mnt mxl mxt)))
      (when (geometry-intersects-p area geom)
        (push node result)))
    (nreverse result)))

(defun find-nodes-near (scope lat lon radius &key slot (graph *graph*))
  "(NODE . DISTANCE-METRES) for live nodes in SCOPE whose SLOT geometry lies
within RADIUS of (LAT, LON), nearest first; the distance is to that geometry's
representative point.  SCOPE and SLOT are as for FIND-NODES-WITHIN."
  ;; Clamp ONCE, here, so the index window and the exact GEODESIC-DISTANCE
  ;; refinement below agree on the same numbers -- and so neither
  ;; overflows on a bignum or ratio argument (GH #279).
  (when (and (numberp lat) (numberp lon) (numberp radius))
    (setf lat (clamp-latitude lat)
          lon (clamp-longitude lon)
          radius (clamp-radius-metres radius)))
  (let ((result '()))
    (%do-scoped-candidates (node geom scope graph :slot slot
                            :guard (and (numberp lat) (numberp lon)
                                        (numberp radius))
                            :radius (list lat lon radius))
      (multiple-value-bind (nlat nlon) (%geometry-rep-point geom)
        (let ((d (geodesic-distance lat lon nlat nlon)))
          (when (<= d radius)
            (push (cons node d) result)))))
    (sort result #'< :key #'cdr)))

(def-global-prolog-functor find-within/3 (?node ?scope ?area cont)
  "Yield each node in ?SCOPE whose geometry lies within the bound :POLYGON or
:MULTIPOLYGON ?AREA.  ?SCOPE is a node-class name or :ALL."
  (let ((node-var (var-deref ?node))
        (scope (var-deref ?scope))
        (area (var-deref ?area)))
    (when (geometryp area)
      (dolist (node (find-nodes-within scope area :graph *graph*))
        (let ((old-trail (fill-pointer *trail*)))
          (when (unify node-var node)
            (funcall cont))
          (undo-bindings old-trail))))))

(def-global-prolog-functor find-within/4 (?node ?scope ?slot ?area cont)
  "FIND-WITHIN/3 with the geometry slot to test in third position (#60)."
  (let ((node-var (var-deref ?node))
        (scope (var-deref ?scope))
        (slot (var-deref ?slot))
        (area (var-deref ?area)))
    (when (geometryp area)
      (dolist (node (find-nodes-within scope area :slot slot :graph *graph*))
        (let ((old-trail (fill-pointer *trail*)))
          (when (unify node-var node)
            (funcall cont))
          (undo-bindings old-trail))))))

(def-global-prolog-functor find-intersects/3 (?node ?scope ?area cont)
  "Yield each node in ?SCOPE whose geometry intersects the bound ?AREA geometry."
  (let ((node-var (var-deref ?node))
        (scope (var-deref ?scope))
        (area (var-deref ?area)))
    (when (geometryp area)
      (dolist (node (find-nodes-intersecting scope area :graph *graph*))
        (let ((old-trail (fill-pointer *trail*)))
          (when (unify node-var node)
            (funcall cont))
          (undo-bindings old-trail))))))

(def-global-prolog-functor find-intersects/4 (?node ?scope ?slot ?area cont)
  "FIND-INTERSECTS/3 with the geometry slot to test in third position (#60)."
  (let ((node-var (var-deref ?node))
        (scope (var-deref ?scope))
        (slot (var-deref ?slot))
        (area (var-deref ?area)))
    (when (geometryp area)
      (dolist (node (find-nodes-intersecting scope area :slot slot
                                                        :graph *graph*))
        (let ((old-trail (fill-pointer *trail*)))
          (when (unify node-var node)
            (funcall cont))
          (undo-bindings old-trail))))))

(def-global-prolog-functor find-near/5 (?node ?scope ?lat ?lon ?radius cont)
  "Yield each node in ?SCOPE within ?RADIUS metres of (?LAT, ?LON)."
  (let ((node-var (var-deref ?node))
        (scope (var-deref ?scope))
        (lat (var-deref ?lat)) (lon (var-deref ?lon)) (radius (var-deref ?radius)))
    (when (and (numberp lat) (numberp lon) (numberp radius))
      (dolist (nd (find-nodes-near scope lat lon radius :graph *graph*))
        (let ((old-trail (fill-pointer *trail*)))
          (when (unify node-var (car nd))
            (funcall cont))
          (undo-bindings old-trail))))))

(def-global-prolog-functor find-near/6 (?node ?scope ?slot ?lat ?lon ?radius
                                        cont)
  "FIND-NEAR/5 with the geometry slot to test in third position (#60)."
  (let ((node-var (var-deref ?node))
        (scope (var-deref ?scope))
        (slot (var-deref ?slot))
        (lat (var-deref ?lat)) (lon (var-deref ?lon))
        (radius (var-deref ?radius)))
    (when (and (numberp lat) (numberp lon) (numberp radius))
      (dolist (nd (find-nodes-near scope lat lon radius :slot slot
                                                        :graph *graph*))
        (let ((old-trail (fill-pointer *trail*)))
          (when (unify node-var (car nd))
            (funcall cont))
          (undo-bindings old-trail))))))

(defun find-nearest-k (scope lat lon k &key slot (graph *graph*)
                                            (max-radius 2.5d4))
  "The K nodes in SCOPE nearest (LAT, LON) by their SLOT geometry, as
 (NODE . DISTANCE-METRES), nearest first (fewer than K if SCOPE holds fewer
within MAX-RADIUS).  SCOPE and SLOT are as for FIND-NODES-WITHIN.

Correctness: FIND-NODES-NEAR returns every node within a radius sorted by distance,
so once a radius encloses at least K nodes, those K are the global K nearest --
anything outside the radius is farther than everything inside it.  The seed radius
comes from the FINEST precision in scope and doubles until K are enclosed or
MAX-RADIUS is reached.

MAX-RADIUS is a deliberate bound (default 25 km): kNN is \"K nearest within
MAX-RADIUS\".  Each widening re-runs the window query, whose cost grows with the
number of indexed nodes the window encloses (the bbox query covers a window with
a bounded set of coarse cells and range-scans them, so empty space is free);
widen MAX-RADIUS only if you accept scanning the larger candidate set."
  (let ((indexes (%resolve-spatial-scope scope graph :slot slot))
        ;; GH #410: with no index built yet, the open transaction's own
        ;; nodes can still be the answer; the default grid seeds then.
        (ov (current-overlay graph)))
    (when (and (numberp lat) (numberp lon))
      ;; As FIND-NODES-NEAR: clamp before any float arithmetic (GH #279).
      (setf lat (clamp-latitude lat) lon (clamp-longitude lon)))
    (when (and (or indexes ov) (numberp lat) (numberp lon) (integerp k)
               (plusp k))
      ;; Seed off the FINEST precision in scope: with a mixed-precision scope,
      ;; seeding from a coarse index would make the very first query an enormous
      ;; sweep.  (LOOP MAXIMIZE, not REDUCE :KEY -- ANSI leaves it unspecified
      ;; whether REDUCE applies :KEY to a one-element sequence, and one index is
      ;; the common case.)
      (let* ((prec (if indexes
                       (loop for i in indexes
                             maximize (spatial-index-precision i))
                       7))
             ;; seed radius: the index cell's latitude extent in metres
             (r (max 1d0 (* (nth-value 1 (geohash-cell-size prec)) 111320d0)))
             (found '()))
        (loop
          (setf found (find-nodes-near scope lat lon r :slot slot
                                                       :graph graph))
          (when (or (>= (length found) k) (>= r max-radius))
            (return))
          (setf r (min max-radius (* r 2d0))))
        (subseq found 0 (min k (length found)))))))

(def-global-prolog-functor find-nearest/5 (?node ?scope ?lat ?lon ?k cont)
  "Yield each of the ?K nodes in ?SCOPE nearest (?LAT, ?LON), nearest first."
  (let ((node-var (var-deref ?node))
        (scope (var-deref ?scope))
        (lat (var-deref ?lat)) (lon (var-deref ?lon)) (k (var-deref ?k)))
    (when (and (numberp lat) (numberp lon) (integerp k))
      (dolist (nd (find-nearest-k scope lat lon k :graph *graph*))
        (let ((old-trail (fill-pointer *trail*)))
          (when (unify node-var (car nd))
            (funcall cont))
          (undo-bindings old-trail))))))

(def-global-prolog-functor find-nearest/6 (?node ?scope ?slot ?lat ?lon ?k
                                           cont)
  "FIND-NEAREST/5 with the geometry slot to test in third position (#60)."
  (let ((node-var (var-deref ?node))
        (scope (var-deref ?scope))
        (slot (var-deref ?slot))
        (lat (var-deref ?lat)) (lon (var-deref ?lon)) (k (var-deref ?k)))
    (when (and (numberp lat) (numberp lon) (integerp k))
      (dolist (nd (find-nearest-k scope lat lon k :slot slot :graph *graph*))
        (let ((old-trail (fill-pointer *trail*)))
          (when (unify node-var (car nd))
            (funcall cont))
          (undo-bindings old-trail))))))

(defun make-spatial-replication-filter (area)
  "Return a predicate (NODE) -> generalized boolean for use as a slave graph's
REPLICATION-FILTER (see MAKE-GRAPH :replication-filter).  It accepts a node when
it has no geometry (so non-spatial data -- schema, reference data -- replicates
in full) or when the representative point of ANY of its geometries
 (NODE-GEOMETRIES) lies within AREA (a :polygon / :multipolygon): replication
is about having the data, so union is right here and only here (#60, spec §7).
A field slave then receives only the nodes for its coverage area, plus all
non-spatial nodes.  The rep-point test is a known coarseness: an outline that
overlaps AREA with its bbox centre outside does not ship."
  (lambda (node)
    (let ((geoms (node-geometries node)))
      (or (null geoms)
          (some (lambda (pair)
                  (multiple-value-bind (lat lon)
                      (%geometry-rep-point (cdr pair))
                    (geometry-contains-point-p area lon lat)))
                geoms)))))

(defun report-degraded-spatial-indexes (graph)
  "Warn ONCE PER INDEX whose coarsest occupied precision is below the precision it
was configured with -- i.e. an oversized geometry has capped its insert cover and
widened every query's covering clamp (§7.2).

%SPATIAL-INDEX-NODE warns at the moment of the coarsening, but that warning fires
on the transition only, and no rebuild path routes through it.  Without this, an
index that comes back up still degraded -- through a reopen from the sidecar, or a
rebuild -- would be silent forever after that one original warning.  Emitted per
INDEX, never per node: a rebuild must not produce a warning storm."
  (when (spatial-indexes graph)
    (maphash (lambda (key idx)
               (let ((configured (spatial-index-precision idx))
                     (coarsest (spatial-index-coarsest-precision idx)))
                 (when (< coarsest configured)
                   (warn "Spatial index ~S.~S is DEGRADED: configured precision ~D, ~
                          but cells are stored as coarsely as ~D, so every query on ~
                          it covers at precision ~D.  Delete the oversized ~
                          geometries (the clamp is self-healing) or call ~
                          (REGENERATE-SPATIAL-INDEX graph '~S '~S)."
                         (car key) (cdr key) configured coarsest coarsest
                         (car key) (cdr key)))))
             (spatial-indexes graph)))
  nil)

(defun %application-method-applies-p (generic-function class)
  "True when GENERIC-FUNCTION has a method, other than the built-in
ones on T and NODE, that can apply to an instance of CLASS.  A
specializer that is not a class (EQL) cannot be ruled out, so counts."
  (dolist (method (generic-function-methods generic-function) nil)
    (let ((spec (first (method-specializers method))))
      (cond ((not (typep spec 'class)) (return t))
            ((member (class-name spec) '(t node)))
            ((subtypep class spec) (return t))))))

(defun %class-may-hold-geometry-p (class)
  "NIL only when no instance of CLASS can have a geometry: it declares
no geometry slot and no application method on NODE-GEOMETRY or
NODE-GEOMETRIES applies to it.  A CLASS of NIL (not loaded) and one not
finalized cannot be read, so answer T."
  (or (null class)
      (not (class-finalized-p class))
      (and (node-geometry-index-slots class) t)
      (%application-method-applies-p #'node-geometry class)
      (%application-method-applies-p #'node-geometries class)))

(defun %graph-may-hold-geometry-p (graph)
  "NIL only when REBUILD-SPATIAL-INDEXES on GRAPH would walk every node
and write nothing: GRAPH holds no spatial index, and no class of its
schema, nor VERTEX nor EDGE, may hold a geometry (GH #521)."
  (or (and (all-spatial-indexes graph) t)
      (some #'%class-may-hold-geometry-p
            (list* (find-class 'vertex) (find-class 'edge)
                   (mapcar (lambda (claim) (find-class (first claim) nil))
                           (%store-schema-claims (schema graph)))))))

(defmacro with-spatial-rebuild ((graph) &body body)
  "BODY with no commit of GRAPH and no other rebuild under way."
  `(with-commits-held-off (,graph)
     (with-recursive-lock-held ((txn-lock ,graph)) ,@body)))

(defun rebuild-spatial-indexes (graph)
  "Rebuild GRAPH's spatial indexes from scratch: drop every current index, then
re-index each live node into the (owner . slot) index of each of its geometries.
Returns the number of index entries written: a node with two bound geometry
slots counts twice (#60).

Use this to adopt the per-class scheme on a graph that predates it, to change grid
precision (set GRAPH-DEFAULT-SPATIAL-PRECISION first), or to repair.  It mutates
the indexes directly (outside the transaction write path), so run it when the
graph is quiescent -- analogous to REGENERATE-VIEW.

The sidecar is bracketed :COMPLETE NIL / :COMPLETE T around the ENTIRE rebuild,
not saved once per index as it is created along the way: *SPATIAL-REBUILD-IN-
PROGRESS* suppresses %SPATIAL-INDEX-FOR's ordinary per-creation save for the
duration, so a crash anywhere between the two brackets -- including before the
first index is even recreated, or on a graph whose geometry-bearing nodes are all
deleted, so nothing gets recreated at all -- leaves a sidecar that reads back
:COMPLETE NIL, and RESTORE-SPATIAL-INDEX-ROOTS re-derives on the next open rather
than trusting a file naming a freed address or missing an index the crash never
reached.

The closing save lives HERE, inside the function, not left to callers as it once
was: this function is exported, and a bare external call that relied on a caller's
after-the-fact save would strand the sidecar on :COMPLETE NIL, forcing a needless
full rebuild on every subsequent open until something happened to save it complete."
  (with-spatial-rebuild (graph)
    ;; Bind *GRAPH*: NODE-GEOMETRY reads slots, and a node read that falls back to
    ;; the dynamic current graph must resolve in GRAPH, not in whatever the caller
    ;; happened to have current (the wrong-graph bug class).
    (let ((*graph* graph)
          (count 0))
      ;; Re-derive the class memos too: a NODE-GEOMETRY method swapped since
      ;; the class was first written must key this rebuild (#60).
      (%forget-spatial-class-memos)
      (dolist (idx (all-spatial-indexes graph))
        ;; Only a heap-backed ordered map owns storage that must be freed; a
        ;; memory-graph's in-RAM index is simply dropped with the registry entry.
        (when (view-index-p (spatial-index-skip-list idx))
          (delete-spatial-index idx)))
      (clrhash (spatial-indexes graph))
      ;; Mark the sidecar INCOMPLETE before any reindexing below.  It now names
      ;; zero indexes -- momentarily true, and, if a crash intervenes before the
      ;; closing save below runs, the last thing a reopen will read back.  The
      ;; :COMPLETE NIL marker (not the emptiness of :INDEXES) is what makes
      ;; RESTORE-SPATIAL-INDEX-ROOTS refuse to trust it.
      (save-spatial-index-roots graph :complete nil)
      (flet ((reindex (node)
               (unless (deleted-p node)
                 ;; One insert per geometry (#60): COUNT counts inserts.
                 (loop for ((owner . slot) . geom) in (%node-spatial-keys node)
                       do (spatial-index-insert
                           (%spatial-index-for graph owner slot)
                           (id node) geom (%node-spatial-type-tag node))
                          (incf count)))))
        (map-vertices #'reindex graph)
        ;; By the engine's liveness, not a walk's (GH #630).
        (let ((*edge-liveness-only* t))
          (map-edges #'reindex graph)))
      (report-degraded-spatial-indexes graph)
      ;; Every index named above is back in place; mark the sidecar COMPLETE
      ;; again.  A crash before this point re-derives from scratch on the next
      ;; open; a crash after it (or none at all) reopens by address, as usual.
      (save-spatial-index-roots graph)
      count)))

(defun regenerate-spatial-index (graph owner-name slot-name)
  "Drop and rebuild ONE spatial index, re-deriving its precision histogram from
live nodes.  This is the manual recovery for an index whose selectivity was
degraded by an oversized insert (§7.2) -- reach for this rather than
REGENERATE-SPATIAL-INDEXES, which rebuilds every index in the graph.  Returns the
number of nodes indexed.

WARNS (but still returns 0, not an error) when OWNER-NAME does not name any
vertex or edge type registered in GRAPH: RESOLVE-NODE-TYPE-IDS silently skips an
unresolvable designator, so the scan below would otherwise just find nothing --
a return value indistinguishable from a real index whose nodes were all deleted.
That is a plausible mistake, since a shared index may be declared on an ancestor
class with several subclasses (§4).

The sidecar is bracketed :COMPLETE NIL / :COMPLETE T the same way REBUILD-SPATIAL-
INDEXES is: this function deletes and remhashes the OLD index before recreating
it, so a crash in between would otherwise leave the sidecar naming an address
DELETE-SPATIAL-INDEX just freed.  Marking the WHOLE sidecar incomplete for a
single-index regenerate is heavier than strictly necessary -- it forces every
OTHER index to re-derive too, on the next open after a crash, since the v3 format
has no per-index completeness granularity -- but it is the safe direction."
  (with-spatial-rebuild (graph)
    ;; Bind *GRAPH*: NODE-GEOMETRY reads slots, and a node read that falls back to
    ;; the dynamic current graph must resolve in GRAPH (the wrong-graph bug class).
    (let ((*graph* graph)
          (key (cons owner-name slot-name)))
      ;; Mark the sidecar INCOMPLETE before touching the old index's storage: a
      ;; crash between here and the closing save below would otherwise leave the
      ;; sidecar naming a freed address, exactly the freed-root window §7.2 and
      ;; the fix in 6e1462b closed for REBUILD-SPATIAL-INDEXES.
      (save-spatial-index-roots graph :complete nil)
      (unless (or (resolve-node-type-ids owner-name :vertex :graph graph)
                  (resolve-node-type-ids owner-name :edge :graph graph))
        (warn "REGENERATE-SPATIAL-INDEX: ~S is not a registered vertex or edge ~
               type in ~S, so the (~S . ~S) index will be rebuilt from ZERO ~
               nodes -- indistinguishable from a real index whose nodes were all ~
               deleted.  Check the class name and that it is declared on this ~
               graph."
              owner-name graph owner-name slot-name))
      (let ((old (gethash key (spatial-indexes graph))))
        ;; Only a heap-backed ordered map owns storage that must be freed; a
        ;; memory-graph's in-RAM index is simply dropped with the registry entry.
        (when (and old (view-index-p (spatial-index-skip-list old)))
          (delete-spatial-index old)))
      (remhash key (spatial-indexes graph))
      (let ((count 0))
        (flet ((reindex (node)
                 (unless (deleted-p node)
                   ;; Only the geometry keyed (OWNER-NAME . SLOT-NAME) (#60).
                   (let ((geom (cdr (assoc key (%node-spatial-keys node)
                                           :test #'equalp))))
                     (when geom
                       (spatial-index-insert
                        (%spatial-index-for graph owner-name slot-name)
                        (id node) geom (%node-spatial-type-tag node))
                       (incf count))))))
          ;; OWNER-NAME is the DECLARING class, and its subclasses share the
          ;; index, so the typed scan must include them -- MAP-VERTICES/MAP-EDGES
          ;; do by default.  FIND-CLASS guards SUBTYPEP against a name that no
          ;; longer designates a class (a sidecar entry whose class was never
          ;; redefined in this image); the vertex scan then simply finds nothing.
          (let ((class (find-class owner-name nil)))
            (if (and class (subtypep class 'edge))
                (let ((*edge-liveness-only* t)) ; GH #630
                  (map-edges #'reindex graph :edge-type owner-name))
                (map-vertices #'reindex graph :vertex-type owner-name))))
        ;; The (owner . slot) index is back in place; mark the sidecar COMPLETE
        ;; again.  A crash before this point re-derives EVERY index from scratch
        ;; on the next open; a crash after it (or none at all) reopens by address.
        (save-spatial-index-roots graph)
        (report-degraded-spatial-indexes graph)
        count))))

(defun regenerate-spatial-indexes (graph)
  "Drop every spatial index and rebuild it on GRAPH's CURRENT :INDEX-BACKEND,
persisting the new roots.  The parallel of REGENERATE-ALL-VIEWS /
REGENERATE-SECONDARY-INDEXES for an in-place backend switch.

REBUILD-SPATIAL-INDEXES persists the completed sidecar itself; no trailing save
is needed here."
  (rebuild-spatial-indexes graph)
  graph)

;;; What EXPLAIN-GOALS says of the spatial predicates (design D3, GH
;;; #124).
(dolist (functor '(find-within/3 find-within/4 find-intersects/3
                   find-intersects/4 find-near/5 find-near/6
                   find-nearest/5 find-nearest/6))
  (register-access-path functor
                        (lambda (bound args graph)
                          (declare (ignore bound args graph))
                          "spatial index")))
