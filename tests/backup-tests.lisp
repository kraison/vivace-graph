;;;; Manual snapshot + replay (restore-from-snapshot) round trip.
;;;;
;;;; Exercises the high-level backup path: SNAPSHOT writes a snap-<ts> file (one
;;;; s-expression per node) under the graph's txn-log/ dir, and REPLAY rebuilds a
;;;; brand-new empty graph from the newest snapshot in a directory -- restoring
;;;; nodes, slot values, edge endpoints/weight and (preserved) ids, then
;;;; regenerating views.  Reuses the g-person / g-knows schema from
;;;; graph-tests.lisp.

(in-package #:graph-db/test)

(def-suite backup-suite
  :description "Manual snapshot and replay (restore-from-snapshot)."
  :in graph-db-suite)

(in-suite backup-suite)

;;; ---------------------------------------------------------------------------
;;; Issue #56: specialized (non-byte) vector slots must survive snapshot/replay.
;;;
;;; The snapshot file is text, so a vector's ELEMENT TYPE has to be written down:
;;; BACKUP emits #V(<element-type> ...) and the restore readtable reads it back.
;;; Before the fix, the restore reader coerced every #(...) to (unsigned-byte 8)
;;; -- correct for ids, fatal for a SINGLE-FLOAT embedding.
;;; ---------------------------------------------------------------------------

(def-vertex bk-vec ()
  ((label :type string)
   (fvec))                              ; a (simple-array single-float (*))
  :graph-db-integration-test)

(def-edge bk-link ()
  ((payload))                           ; a specialized vector on an EDGE
  :graph-db-integration-test)

(defun %bk-floats (&rest values)
  "A (simple-array single-float (*)) holding VALUES."
  (make-array (length values) :element-type 'single-float
                              :initial-contents (mapcar (lambda (x)
                                                          (coerce x 'single-float))
                                                        values)))

(defun %bk-bytes (&rest values)
  (coerce values '(simple-array (unsigned-byte 8) (*))))

(test snapshot-replay-preserves-single-float-vector-slot
  "REGRESSION for issue #56.  A node slot holding a (simple-array single-float
(*)) round-trips through snapshot + replay with both its CONTENTS and its
ELEMENT TYPE intact.  Before the fix the replay signalled
  The value 1.0 is not of type (UNSIGNED-BYTE 8)."
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let* ((p1 (namestring dir1)) (p2 (namestring dir2))
             (original (%bk-floats 1.0 1.25 1.5 -2.75))
             (id nil))
        (let ((g (make-graph *integration-graph-name* p1 :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq id (id (make-bk-vec :label "floats" :fvec original))))
            (is (= 1 (graph-db:snapshot g))
                "expected exactly 1 node snapshotted"))
          (close-graph g :snapshot-p nil))
        (let ((g2 (make-graph *integration-graph-name* p2 :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1) :graph-db/test)
                 (let ((v (lookup-vertex id)))
                   (is-true v "the float-vector vertex ~A was not restored at all" id)
                   (when v
                     (is (equalp id (id v)) "restored vertex id differs from ~S" id)
                     (is (typep (id v) '(simple-array (unsigned-byte 8) (*)))
                         "restored vertex id is not an id byte vector: ~S" (type-of (id v)))
                     (let ((back (slot-value v 'fvec)))
                       (is (vectorp back)
                           "restored fvec should be a vector, got ~S" back)
                       (is (= 4 (length back))
                           "restored fvec should have 4 elements, got ~S" back)
                       (is (equalp original back)
                           "restored fvec ~S differs from the original ~S" back original)
                       (is (equal 'single-float (array-element-type back))
                           "restored fvec lost its element type: ~S (type-of ~S)"
                           (array-element-type back) (type-of back))
                       (is (typep back '(simple-array single-float (*)))
                           "restored fvec is not a specialized single-float vector: ~S"
                           (type-of back))
                       ;; element-by-element, so an all-zero or truncated vector
                       ;; cannot slip past the assertions above
                       (is (and (= 1.0 (aref back 0)) (= 1.25 (aref back 1))
                                (= 1.5 (aref back 2)) (= -2.75 (aref back 3)))
                           "restored fvec has the wrong values: ~S" back)))))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

(defun %backup-text-round-trip (plist)
  "Print PLIST with the real snapshot writer, read it back with the real restore
readtable, and return what came out."
  (let ((text (with-output-to-string (out)
                (graph-db::write-backup-plist plist out))))
    (let ((*readtable* graph-db::*restore-readtable*)
          (*package* (find-package :graph-db/test)))
      (values (read-from-string text) text))))

(test snapshot-text-preserves-byte-vector-data
  "The case the old blanket #(...) coercion existed to serve: UNSIGNED-BYTE 8
data still comes back as a byte vector, not as a simple-vector of integers.

This is exercised at the snapshot TEXT layer (real writer + real restore
readtable) rather than through a node slot, because a raw byte vector is not a
storable slot value in the first place: SERIALIZE treats an (unsigned-byte 8)
vector as ALREADY-serialized bytes and splices it in raw, so the surrounding
alist no longer deserializes.  That is a pre-existing property of the binary
codec, unrelated to the snapshot format.  Byte vectors reach a snapshot as node
IDS and as an edge's FROM / TO, and those paths are covered end to end by the
other tests here."
  (let* ((bytes (%bk-bytes 0 1 127 128 255))
         (plist (list :v 'g-person (list (cons :name "b") (cons :blob bytes))
                      :id bytes :revision 0 :deleted-p nil)))
    (multiple-value-bind (back text) (%backup-text-round-trip plist)
      (is (search "#V((UNSIGNED-BYTE 8) 0 1 127 128 255)" text)
          "writer should emit an element-typed #V literal; wrote: ~A" text)
      (let ((blob (cdr (assoc :blob (third back))))
            (id (getf (nthcdr 3 back) :id)))
        (is-true blob "the :BLOB entry did not survive the round trip: ~S" back)
        (is (equalp bytes blob) "round-tripped blob ~S differs from ~S" blob bytes)
        (is (typep blob '(simple-array (unsigned-byte 8) (*)))
            "round-tripped blob is no longer a byte vector: ~S" (type-of blob))
        (is (= 255 (aref blob 4)) "round-tripped blob has wrong values: ~S" blob)
        (is (typep id '(simple-array (unsigned-byte 8) (*)))
            "round-tripped :ID is no longer an id byte vector: ~S" (type-of id))
        (is (equalp bytes id) "round-tripped :ID ~S differs from ~S" id bytes)))))

(test snapshot-vector-element-types-are-implementation-independent
  "A snapshot must be readable by an implementation OTHER than the one that
wrote it -- snapshot+replay is the documented way to move a graph between
implementations, and the ECL field devices back up to an SBCL hub.

ARRAY-ELEMENT-TYPE returns the implementation's own name for the upgraded type,
so printing it directly made snapshots implementation-specific: ECL emitted
#V(EXT:BYTE8 ...), which SBCL cannot even READ (\"Package EXT does not exist\"),
so an ECL-written snapshot could not be restored on SBCL at all.

Asserts the printed specifier is the STANDARD one for each element type
graph-db actually stores -- byte vectors (ids, blobs), single-float embeddings
and double-float packed coordinates -- and, as the property that really
matters, that it carries no package-qualified symbol."
  (flet ((spec-of (vector)
           (graph-db::%backup-element-type-spec vector))
         (printed (vector)
           (with-output-to-string (s)
             (let ((*print-pretty* nil))
               (princ (graph-db::make-backup-vector-literal vector) s)))))
    (let ((bytes   (make-array 3 :element-type (quote (unsigned-byte 8))
                                 :initial-contents (list 0 1 255)))
          (singles (make-array 2 :element-type (quote single-float)
                                 :initial-contents (list 1.0 2.0)))
          (doubles (make-array 2 :element-type (quote double-float)
                                 :initial-contents (list 1d0 2d0))))
      (is (equal (quote (unsigned-byte 8)) (spec-of bytes))
          "byte vector element type printed as ~S, not the standard specifier"
          (spec-of bytes))
      (is (equal (quote single-float) (spec-of singles))
          "single-float element type printed as ~S" (spec-of singles))
      (is (equal (quote double-float) (spec-of doubles))
          "double-float element type printed as ~S" (spec-of doubles))
      ;; THE portability property: no symbol in the literal may be
      ;; package-qualified, or another implementation cannot read it.
      (dolist (v (list bytes singles doubles))
        (let ((text (printed v)))
          (is (not (find #\: text))
              "printed #V literal ~S contains a package marker, so another ~
implementation cannot read this snapshot" text))))))

(test snapshot-replay-preserves-edge-endpoints-and-vector-payload
  "Edges carry TWO bare id byte vectors positionally (FROM and TO) plus their own
data, so they are the case most likely to break.  Round-trip an edge with a
single-float payload: endpoints, weight, payload and traversability all survive."
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let* ((p1 (namestring dir1)) (p2 (namestring dir2))
             (payload (%bk-floats 0.5 -0.25 4.0))
             (aid nil) (bid nil) (eid nil))
        (let ((g (make-graph *integration-graph-name* p1 :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (let* ((a (make-bk-vec :label "from"))
                     (b (make-bk-vec :label "to"))
                     (e (make-bk-link :from a :to b :weight 3.25 :payload payload)))
                (setq aid (id a) bid (id b) eid (id e))))
            (is (= 3 (graph-db:snapshot g))
                "expected 3 nodes snapshotted (2 vertices + 1 edge)"))
          (close-graph g :snapshot-p nil))
        (let ((g2 (make-graph *integration-graph-name* p2 :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1) :graph-db/test)
                 (let ((a (lookup-vertex aid)))
                   (is-true a "source vertex ~A was not restored" aid)
                   (is-true (lookup-vertex bid) "target vertex ~A was not restored" bid)
                   (when a
                     (let ((outs (outgoing-edges a)))
                       (is (= 1 (length outs))
                           "expected exactly 1 restored outgoing edge, got ~S" outs)
                       (when (= 1 (length outs))
                         (let ((e (first outs)))
                           (is (equalp eid (id e)) "restored edge lost its id")
                           (is (equalp aid (from e))
                               "restored edge FROM is ~S, expected ~S" (from e) aid)
                           (is (equalp bid (to e))
                               "restored edge TO is ~S, expected ~S" (to e) bid)
                           (is (typep (from e) '(simple-array (unsigned-byte 8) (*)))
                               "restored edge FROM is not an id byte vector: ~S"
                               (type-of (from e)))
                           (is (typep (to e) '(simple-array (unsigned-byte 8) (*)))
                               "restored edge TO is not an id byte vector: ~S"
                               (type-of (to e)))
                           (is (= 3.25 (weight e))
                               "restored edge weight is ~S, expected 3.25" (weight e))
                           (let ((back (slot-value e 'payload)))
                             (is (equalp payload back)
                                 "restored edge payload ~S differs from ~S" back payload)
                             (is (equal 'single-float (array-element-type back))
                                 "restored edge payload lost its element type: ~S"
                                 (type-of back))
                             (is (= 4.0 (aref back 2))
                                 "restored edge payload has the wrong values: ~S" back))))))))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

(test snapshot-replay-repopulates-vector-index-segment
  "End-to-end for a :VECTOR-INDEX slot (SI-DOC/EMBEDDING, from
segment-integration-tests): after snapshot + replay into a fresh graph, the
restoring transactions repopulate the vector segment, so VECTOR-SEARCH on the
NEW graph finds the node.  This is #56 at the feature level -- an embedding is a
single-float vector, so before the fix the replay could not even parse it."
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let* ((p1 (namestring dir1)) (p2 (namestring dir2))
             (near-vec (%si-embedding 8 1.0))
             (far-vec (%si-embedding 8 50.0))
             (near nil) (far nil))
        (let ((g (make-graph *integration-graph-name* p1 :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq near (id (make-si-doc :title "near" :embedding near-vec)))
              (setq far (id (make-si-doc :title "far" :embedding far-vec))))
            (graph-db:snapshot g))
          (close-graph g :snapshot-p nil))
        (let ((g2 (make-graph *integration-graph-name* p2 :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 ;; the fresh graph has no segment at all before replay
                 (is (null (vector-search g2 'si-doc 'embedding near-vec 5))
                     "fresh graph must have nothing indexed before replay")
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1) :graph-db/test)
                 ;; the slot value itself came back with its element type
                 (let ((v (lookup-vertex near)))
                   (is-true v "the embedded vertex ~A was not restored" near)
                   (when v
                     (let ((back (slot-value v 'embedding)))
                       (is (equalp near-vec back)
                           "restored embedding ~S differs from ~S" back near-vec)
                       (is (equal 'single-float (array-element-type back))
                           "restored embedding lost its element type: ~S" (type-of back)))))
                 ;; and the segment was repopulated by the restoring transactions
                 (let ((hits (vector-search g2 'si-doc 'embedding near-vec 5)))
                   (is (= 2 (length hits))
                       "expected both restored docs in the rebuilt segment, got ~S" hits)
                   (when hits
                     (is (equalp near (cdr (first hits)))
                         "the nearest restored doc should rank first; got ~S"
                         (mapcar #'cdr hits))
                     (is (member far (mapcar #'cdr hits) :test #'equalp)
                         "the far doc ~A is missing from the rebuilt segment" far))))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

(test a-replayed-deleted-node-stays-out-of-the-vector-segment
  "The twin of SNAPSHOT-REPLAY-REPOPULATES-VECTOR-INDEX-SEGMENT for a
snapshot that includes deleted nodes: the replay creates the deleted
document as deleted, and its embedding stays out of the segment
(GH #604)."
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let ((p1 (namestring dir1)) (p2 (namestring dir2))
            (vec (%si-embedding 8 1.0))
            kept gone)
        (let ((g (make-graph *integration-graph-name* p1
                             :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq kept (id (make-si-doc :title "kept" :embedding vec))
                    gone (id (make-si-doc :title "gone" :embedding vec))))
            (with-transaction () (mark-deleted (lookup-vertex gone)))
            (graph-db:snapshot g :include-deleted-p t))
          (close-graph g :snapshot-p nil))
        (let ((g2 (make-graph *integration-graph-name* p2
                              :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1)
                                  :graph-db/test)
                 (let ((restored (graph-db::lookup-node
                                  (graph-db::vertex-table g2) gone g2)))
                   (is-true (and restored (graph-db::deleted-p restored))
                       "the deleted document came back, as deleted"))
                 (let ((hits (mapcar #'cdr (vector-search g2 'si-doc
                                                          'embedding vec 5))))
                   (is (member kept hits :test #'equalp))
                   (is (not (member gone hits :test #'equalp)))))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

(defun %write-old-format-snapshot (path a-id b-id e-id)
  "Hand-write a snapshot in the PRE-#V format: every vector, including the ids
and an edge's FROM / TO, printed as a bare #(...).  This is exactly what
graph-db wrote before the issue-#56 fix, and it must still restore."
  (flet ((bare (id) (format nil "#(~{~D~^ ~})" (coerce id 'list))))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede
                              :if-does-not-exist :create)
      (format out "(:V G-PERSON ((:NAME . \"Old\") (:AGE . 51)) :ID ~A :REVISION 0 :DELETED-P NIL)~%"
              (bare a-id))
      (format out "(:V G-PERSON ((:NAME . \"Format\") (:AGE . 8)) :ID ~A :REVISION 0 :DELETED-P NIL)~%"
              (bare b-id))
      (format out "(:E G-KNOWS ~A ~A 1.5 ((:SINCE . 1999)) :ID ~A :REVISION 0 :DELETED-P NIL)~%"
              (bare a-id) (bare b-id) (bare e-id)))))

(test a-snapshot-holding-a-bit-vector-does-not-replay
  "From before they were refused (#10017): the replay signals, and does
not leave the slot out."
  (with-temp-directory (snapdir)
    (with-open-file (out (merge-pathnames "snap-1" snapdir)
                         :direction :output)
      (let ((*package* (find-package :graph-db/test)))
        (graph-db::write-backup-plist
         (list :v 'g-person '((:name . #*0010))
               :id (graph-db::gen-vertex-id) :revision 0 :deleted-p nil)
         out)))
    (with-test-graph (g)
      (signals error (graph-db:replay g snapdir :graph-db/test)))))

(test old-format-snapshot-still-replays
  "BACKWARD COMPATIBILITY GATE.  A snapshot written by a pre-fix graph-db --
bare #(...) for the vertex ids and for the edge's FROM / TO -- still replays:
those values are repaired back into id byte vectors at the consumption site.
Without that repair the ids come back as SIMPLE-VECTORs and nothing resolves."
  (with-temp-directory (snapdir)
    (let ((a-id (graph-db::gen-vertex-id))
          (b-id (graph-db::gen-vertex-id))
          (e-id (graph-db::gen-edge-id)))
      (%write-old-format-snapshot (merge-pathnames "snap-1" snapdir) a-id b-id e-id)
      (with-temp-directory (dir2)
        (let ((g2 (make-graph *integration-graph-name* (namestring dir2)
                              :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 snapdir :graph-db/test)
                 (let ((a (lookup-vertex a-id))
                       (b (lookup-vertex b-id)))
                   (is-true a "old-format vertex ~A did not restore" a-id)
                   (is-true b "old-format vertex ~A did not restore" b-id)
                   (when (and a b)
                     (is (typep (id a) '(simple-array (unsigned-byte 8) (*)))
                         "old-format id restored as ~S, not an id byte vector"
                         (type-of (id a)))
                     (is (string= "Old" (slot-value a 'name))
                         "old-format slot value lost: ~S" (slot-value a 'name))
                     (is (= 51 (slot-value a 'age)))
                     (is (string= "Format" (slot-value b 'name)))
                     (let ((outs (outgoing-edges a)))
                       (is (= 1 (length outs))
                           "old-format edge did not restore into the adjacency index: ~S"
                           outs)
                       (when (= 1 (length outs))
                         (let ((e (first outs)))
                           (is (equalp e-id (id e)) "old-format edge id lost")
                           (is (equalp a-id (from e))
                               "old-format edge FROM is ~S, expected ~S" (from e) a-id)
                           (is (equalp b-id (to e))
                               "old-format edge TO is ~S, expected ~S" (to e) b-id)
                           (is (typep (from e) '(simple-array (unsigned-byte 8) (*)))
                               "old-format edge FROM restored as ~S, not an id byte vector"
                               (type-of (from e)))
                           (is (= 1.5 (weight e))
                               "old-format edge weight is ~S, expected 1.5" (weight e))
                           (is (= 1999 (slot-value e 'since))))))))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage))))))))

(test snapshot-and-replay-round-trip
  "Snapshot a populated graph, then replay it into a fresh empty graph in a new
directory: vertex count, slot values, edge endpoints/weight and node ids all
survive the round trip."
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let ((p1 (namestring dir1)) (p2 (namestring dir2)) aid bid)
        ;; --- populate the source graph and take a MANUAL snapshot ---
        (let ((g (make-graph *integration-graph-name* p1 :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (let ((a (make-g-person :name "Snap" :age 42))
                    (b (make-g-person :name "Shot" :age 7)))
                (setq aid (id a) bid (id b))
                (make-g-knows :from a :to b :weight 2.5)))
            ;; SNAPSHOT writes <p1>/txn-log/snap-<ts>; it relies on *graph* (the
            ;; backup walk uses map-vertices/map-edges over *graph*).
            (let ((result (graph-db:snapshot g)))
              (is (integerp result)
                  "snapshot should return a node count, not ~S" result)
              (is (= 3 result)
                  "expected 3 nodes snapshotted (2 vertices + 1 edge); got ~A"
                  result)))
          (close-graph g :snapshot-p nil))   ; manual snapshot already on disk
        ;; --- replay into a brand-new EMPTY graph in a different directory ---
        (let ((g2 (make-graph *integration-graph-name* p2 :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1)
                                  :graph-db/test)
                 ;; both vertices restored
                 (is (= 2 (length (map-vertices #'identity g2 :collect-p t
                                                          :vertex-type 'g-person)))
                     "expected 2 restored g-person vertices")
                 ;; ids preserved + slot values intact
                 (let ((a (lookup-vertex aid)))
                   (is-true a "source vertex ~A was not restored" aid)
                   (is (string= "Snap" (slot-value a 'name)))
                   (is (= 42 (slot-value a 'age)))
                   ;; edge + adjacency restored, with endpoints and weight
                   (let ((outs (outgoing-edges a)))
                     (is (= 1 (length outs)) "expected 1 outgoing edge")
                     (is (equalp bid (to (first outs)))
                         "restored edge points to the wrong vertex")
                     (is (= 2.5 (weight (first outs))))))
                 (is-true (lookup-vertex bid) "target vertex ~A was not restored" bid))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

(test snapshot-replay-restores-spatial-index
  "After snapshot + replay into a fresh graph, geometry-bearing nodes are
spatially queryable: replay re-applies them through the transaction path, so the
write-path hook repopulates the spatial index.  (GEO-PLACE / NODE-GEOMETRY come
from spatial-hook-tests.)"
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let ((p1 (namestring dir1)) (p2 (namestring dir2)) near-id far-id)
        ;; populate the source graph with a near and a far place, then snapshot
        (let ((g (make-graph *integration-graph-name* p1 :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq near-id (id (make-geo-place :loc (make-point 12.3424d0
                                                       45.6720d0)))
                    far-id (id (make-geo-place :loc (make-point 2.4683d0
                                                      41.7763d0)))))
            (graph-db:snapshot g))
          (close-graph g :snapshot-p nil))
        ;; replay into a brand-new empty graph
        (let ((g2 (make-graph *integration-graph-name* p2 :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 ;; the fresh graph has no spatial index at all before replay
                 ;; (indexes are created lazily, on the first geometry write)
                 (is (null (all-spatial-indexes g2))
                     "fresh graph has no spatial index yet")
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1) :graph-db/test)
                 ;; after replay the near place is spatially indexed; the far
                 ;; one is elsewhere
                 (let ((cands (spatial-index-query-bbox (spatial-index-for g2 'geo-place nil)
                                                        12.33d0 45.66d0 12.36d0
                                                            45.68d0)))
                   (is (member near-id cands :test 'equalp)
                     "near place re-indexed by replay")
                   (is (not (member far-id cands :test 'equalp))
                     "far place outside the window"))
                 ;; and through the high-level query
                 (is (= 1 (length (find-nodes-near 'geo-place 45.6720d0
                                    12.3424d0 500d0 :graph g2)))))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

(test recovery-from-dirty-marker
  "A leftover .dirty marker (unclean prior shutdown) blocks open-graph; the
recovery procedure -- clear the marker, then reopen -- lets open-graph run
recover-transactions and reopen with all committed data intact."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (dirty (format nil "~A/.dirty" path))
           id)
      ;; commit data, then close cleanly (flushes data, removes .dirty)
      (let ((g (make-graph *integration-graph-name* path :buffer-pool-size 1000)))
        (let ((*graph* g))
          (with-transaction ()
            (setq id (id (make-g-person :name "Survivor" :age 99)))))
        (close-graph g :snapshot-p nil))
      ;; simulate an unclean prior shutdown by re-creating the .dirty marker
      (with-open-file (out dirty :direction :output :if-exists :supersede
                                 :if-does-not-exist :create)
        (format out "~S" (get-universal-time)))
      (is-true (probe-file dirty) ".dirty marker should be present")
      ;; open-graph must refuse a dirty graph
      (signals error (open-graph *integration-graph-name* path))
      ;; recovery: clear the marker, then reopen (open-graph runs recover-transactions)
      (delete-file dirty)
      (let ((g2 (open-graph *integration-graph-name* path)))
        (unwind-protect
             (let ((*graph* g2))
               (let ((v (lookup-vertex id)))
                 (is-true v "committed vertex lost after dirty-marker recovery")
                 (is (string= "Survivor" (slot-value v 'name)))
                 (is (= 99 (slot-value v 'age))))
               (is (= 1 (length (map-vertices #'identity g2 :collect-p t
                                                        :vertex-type 'g-person)))))
          (close-graph g2 :snapshot-p nil)
          (collect-garbage))))))

(test snapshot-excludes-deleted-nodes
  "Snapshot omits deleted nodes by default (backup honors deleted-p); replay
restores only the live nodes."
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let ((p1 (namestring dir1)) (p2 (namestring dir2)) gone-id keep-id)
        (let ((g (make-graph *integration-graph-name* p1 :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq gone-id (id (make-g-person :name "Gone" :age 1)))
              (setq keep-id (id (make-g-person :name "Kept" :age 2))))
            (with-transaction ()
              (mark-deleted (lookup-vertex gone-id)))
            (let ((result (graph-db:snapshot g)))
              (is (= 1 result)
                  "snapshot should write only the 1 live vertex; got ~A" result)))
          (close-graph g :snapshot-p nil))
        (let ((g2 (make-graph *integration-graph-name* p2 :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1)
                                  :graph-db/test)
                 (is (= 1 (length (map-vertices #'identity g2 :collect-p t
                                                          :vertex-type 'g-person)))
                     "only the live vertex should be restored")
                 (is-true (lookup-vertex keep-id) "kept vertex missing after replay")
                 (is (null (lookup-vertex gone-id))
                     "deleted vertex should not have been restored"))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

(defun %snapshot-records (dir)
  "How many vertex and edge records the newest snapshot under DIR holds."
  (with-open-file (in (graph-db::find-newest-snapshot
                       (merge-pathnames "txn-log/" dir)))
    (loop for line = (read-line in nil)
          while line
          count (or (eql 0 (search "(:V " line))
                    (eql 0 (search "(:E " line))))))

(test snapshot-with-deleted-nodes-writes-them
  "The twin of SNAPSHOT-EXCLUDES-DELETED-NODES: with :INCLUDE-DELETED-P
a snapshot writes the deleted vertex and edge, its count is the records
it wrote, and a replay creates both as deleted (GH #643)."
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let ((p1 (namestring dir1)) (p2 (namestring dir2))
            gone-v gone-e)
        (let ((g (make-graph *integration-graph-name* p1
                             :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (let ((a (make-g-person :name "A" :age 1))
                    (b (make-g-person :name "B" :age 2)))
                (setq gone-v (id (make-g-person :name "Gone" :age 3))
                      gone-e (id (make-g-knows :from a :to b)))))
            (with-transaction ()
              (mark-deleted (lookup-vertex gone-v))
              (mark-deleted (lookup-edge gone-e)))
            (is (= 4 (graph-db:snapshot g :include-deleted-p t))
                "three vertices and an edge, two of them deleted")
            (is (= 4 (%snapshot-records dir1))
                "the file holds every node the snapshot counted"))
          (close-graph g :snapshot-p nil))
        (let ((g2 (make-graph *integration-graph-name* p2
                              :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1)
                                  :graph-db/test)
                 (flet ((deleted-in (table id)
                          (let ((node (graph-db::lookup-node table id g2)))
                            (and node (graph-db::deleted-p node)))))
                   (is-true (deleted-in (graph-db::vertex-table g2) gone-v))
                   (is-true (deleted-in (graph-db::edge-table g2) gone-e))))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

;;; ---------------------------------------------------------------------------
;;; GH #100: snapshot filenames must not come from the clock
;;; ---------------------------------------------------------------------------

(test gettimeofday-returns-two-integer-values
  "GH #100: every branch must return (VALUES SECONDS MICROSECONDS).  ECL had no
branch at all, so the whole body was empty and the call returned NIL -- which
then formatted into a snapshot filename as the literal \"NIL\"."
  (multiple-value-bind (sec usec) (graph-db::gettimeofday)
    (is (integerp sec) "seconds must be an integer, got ~S" sec)
    (is (integerp usec) "microseconds must be an integer, got ~S" usec)
    ;; Sanity: seconds since the epoch, not a fraction and not a nanosecond count.
    (is (> sec 1700000000) "seconds looks wrong for a Unix epoch time: ~S" sec)
    (is (<= 0 usec 999999) "microseconds out of range: ~S" usec)))

(test repeated-snapshots-do-not-overwrite-each-other
  "GH #100: the txn-log snapshot name was built from GETTIMEOFDAY, which returns
NIL on ECL -- so every snapshot of a graph wrote to ONE constant filename and
silently replaced its predecessor (ECL's :IF-EXISTS default overwrites).  Two
snapshots must leave two files."
  (with-temp-directory (dir)
    (let ((g (make-graph *integration-graph-name* (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction () (make-bk-vec :label "a"))
             (graph-db::snapshot g :check-data-integrity-p nil)
             (with-transaction () (make-bk-vec :label "b"))
             (graph-db::snapshot g :check-data-integrity-p nil)
             (let ((snaps (directory
                           (merge-pathnames "txn-log/snap-*"
                                            (uiop:ensure-directory-pathname
                                             (namestring dir))))))
               (is (= 2 (length snaps))
                   "expected 2 distinct snapshot files, got ~D: ~S"
                   (length snaps) (mapcar #'file-namestring snaps))))
        (ignore-errors (close-graph g :snapshot-p nil))
        (collect-garbage)))))

;;; ---------------------------------------------------------------------------
;;; Struct slot values must be literalized too (issue #56, second half)
;;;
;;; BACKUP-LITERALIZE walked conses and vectors but returned a STRUCT untouched,
;;; so a GEOMETRY in a node's data alist printed via #S(...) and its packed
;;; coordinate rings printed as bare #(...).  On restore those come back as
;;; element-type T vectors, GEOMETRY-BBOX's WALK-RING matches nothing, and every
;;; caller does arithmetic on the resulting NILs.  Measured on production
;;; snapshots this was 301,569 of the forensics graph's lines.
;;;
;;; The assertions below are on ARRAY-ELEMENT-TYPE, not on the values: EQUALP
;;; compares the two vectors equal either way, which is exactly why the rest of
;;; this file never caught it.
;;; ---------------------------------------------------------------------------

(defun %bk-polygon ()
  "A one-ring :POLYGON whose ring is a (simple-array double-float (*))."
  (make-polygon (list (list '(10.0d0 40.0d0) '(11.0d0 40.0d0)
                            '(11.0d0 41.0d0) '(10.0d0 40.0d0)))))

(defstruct (bk-frozen (:constructor make-bk-frozen (label)))
  (label "" :read-only t))                ; a struct slot with NO setf writer

(test backup-literalize-shares-unchanged-structure
  "GH #119: data holding no specialized vector must come back EQ -- the
literalize walk used to copy every cons of every node's alist purely so
the rare specialized vector could be wrapped.  Structural sharing means
the common case allocates nothing."
  (let ((alist '((:name . "a") (:tags . ("x" "y")) (:n . 42)))
        (vec (vector "p" '(1 2) :q)))
    (is (eq alist (graph-db::backup-literalize alist)))
    (is (eq vec (graph-db::backup-literalize vec)))))

(test backup-literalize-still-wraps-nested-specialized-vectors
  "The sharing shortcut must not skip the one job the walk exists for: a
specialized vector nested in a cons or a general vector is wrapped, the
spine above it is fresh, and the ORIGINAL structure is untouched."
  (let* ((coords (make-array 4 :element-type 'double-float
                               :initial-contents '(1d0 2d0 3d0 4d0)))
         (alist (list (cons :ring coords) (cons :name "r")))
         (out (graph-db::backup-literalize alist)))
    (is (not (eq alist out)))
    (is (typep (cdr (first out)) 'graph-db::backup-vector-literal))
    (is (eq coords (cdr (first alist)))
        "the original alist must be untouched")
    (is (eq (second alist) (second out))
        "the unchanged tail is shared, not copied")))

(test a-long-list-is-written-to-a-snapshot
  "A list as long as a slot may hold is literalized and printed whole: the
walk recursed on each CDR and exhausted the stack."
  (let* ((n 300000)
         (plain (make-list n :initial-element 1))
         (ends (append plain (list (%bk-bytes 1 2))))
         (back (getf (%backup-text-round-trip (list :v ends)) :v)))
    (is (eq plain (graph-db::backup-literalize plain)))
    (is (= (1+ n) (length back)))
    (is (equalp (%bk-bytes 1 2) (car (last back))))
    (is (equal '(unsigned-byte 8)
               (array-element-type (car (last back)))))))

(test literalizing-a-list-copies-no-more-than-it-must
  "The cells up to the last one changed are copied and the rest shared, a
dotted end is literalized too, and the list given is left as it was."
  (flet ((literal-p (x) (typep x 'graph-db::backup-vector-literal)))
    (let* ((bytes (%bk-bytes 1 2))
           (list (list* :a bytes :b bytes (list :c :d)))
           (out (graph-db::backup-literalize list)))
      (is (= 6 (length out)))
      (is (literal-p (second out)))
      (is (literal-p (fourth out)))
      (is (eq (nthcdr 4 list) (nthcdr 4 out)))
      (is (eq bytes (second list)))
      (let ((dotted (graph-db::backup-literalize (list* :a :b bytes))))
        (is (equal '(:a :b) (list (car dotted) (cadr dotted))))
        (is (literal-p (cddr dotted))))
      (let ((dotted (graph-db::backup-literalize (list* bytes :b 7))))
        (is (literal-p (car dotted)))
        (is (equal '(:b . 7) (cdr dotted)))))))

(test literalizing-a-general-vector-wraps-what-it-holds
  "Each specialized vector in a general one is wrapped, in a copy."
  (let* ((bytes (%bk-bytes 1 2))
         (vector (vector 1 bytes "s" bytes))
         (out (graph-db::backup-literalize vector)))
    (is (eq bytes (aref vector 1)))
    (is (typep (aref out 1) 'graph-db::backup-vector-literal))
    (is (typep (aref out 3) 'graph-db::backup-vector-literal))
    (is (eql 1 (aref out 0)))
    (is (eq (aref vector 2) (aref out 2)))))

(defun %bk-damage (node graph)
  "Overwrite the type byte of NODE's stored data in GRAPH's heap."
  (graph-db::set-byte (graph-db::heap graph)
                      (graph-db::data-pointer node) 255))

(test the-integrity-sweep-names-each-damaged-node
  "A vertex and an edge whose data cannot be read are both reported, the
sound ones are not, and a snapshot asked to sweep writes no file."
  (let ((graph-db::*cache-enabled* nil))
    (with-test-graph (g)
      (let (a b e)
        (with-transaction ()
          (setf a (make-g-person :name "a") b (make-g-person :name "b")
                e (make-bk-link :from a :to b :weight 1.0 :payload "x")))
        (flet ((sweep ()
                 (let ((*standard-output* (make-broadcast-stream)))
                   (graph-db:check-data-integrity g))))
          (is (null (sweep)))
          (%bk-damage (lookup-vertex (id a)) g)
          (%bk-damage (lookup-edge (id e)) g)
          (let ((problems (sweep)))
            (is (equal (sort (list (string-id a) (string-id e)) #'string<)
                       (sort (mapcar #'car problems) #'string<)))
            (is (every (lambda (p) (typep (cdr p) 'error)) problems)))
          (let ((*standard-output* (make-broadcast-stream)))
            (is (eq :data-integrity-issues
                    (graph-db:snapshot g :check-data-integrity-p t))))
          (is (null (%bk-snap-files (graph-db::location g)))))))))

(test the-integrity-sweep-shows-its-progress
  "One dot for each thousand nodes, vertices and edges counted together."
  (with-test-graph (g)
    (with-transaction ()
      (let ((a (make-g-person :name "a")))
        (loop repeat 999 do (make-g-person :name "p"))
        (loop repeat 1000
              do (make-bk-link :from a :to a :weight 1.0))))
    (is (equal (format nil "..~%")
               (with-output-to-string (*standard-output*)
                 (graph-db:check-data-integrity g))))))

(test backing-up-one-deleted-node-writes-it-only-when-asked
  "BACKUP of a node given to it directly, not found by a graph's walk."
  (with-test-graph (g)
    (let ((v (with-transaction () (make-g-person :name "gone"))))
      (with-transaction () (mark-deleted v))
      (let ((v (lookup-vertex (id v))))
        (is-true (graph-db::deleted-p v))
        (flet ((text (&rest args)
                 (with-output-to-string (out)
                   (apply #'graph-db::backup v out args))))
          (is (equal "" (text)))
          (is (search "gone" (text :include-deleted-p t))))))))

(test snapshot-integrity-sweep-is-opt-in
  "GH #119: SNAPSHOT's integrity sweep deserializes every node a second
time, so it is opt-in -- the default snapshot must NOT run it, and
:CHECK-DATA-INTEGRITY-P T must.  Stubbed at CHECK-DATA-INTEGRITY, the
same fdefinition idiom CLOSE-GRAPH-REPORTS-DATA-INTEGRITY-ISSUES uses."
  (with-temp-directory (dir)
    (let ((g (make-graph *integration-graph-name* (namestring dir)
                         :buffer-pool-size 1000))
          (orig (fdefinition 'graph-db:check-data-integrity))
          (calls 0))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction () (make-bk-vec :label "sweep"))
             (setf (fdefinition 'graph-db:check-data-integrity)
                   (lambda (graph &rest args)
                     (declare (ignore graph args))
                     (incf calls)
                     nil))
             (graph-db::snapshot g)
             (is (= 0 calls) "the default snapshot must not sweep")
             (graph-db::snapshot g :check-data-integrity-p t)
             (is (= 1 calls) ":check-data-integrity-p t must sweep"))
        (setf (fdefinition 'graph-db:check-data-integrity) orig)
        (let ((*graph* g)) (close-graph g :snapshot-p nil))
        (collect-garbage)))))

(test backup-literalize-passes-unchanged-structs-through
  "A struct no slot of which needs literalizing must come back untouched.
SBCL has no (SETF SLOT-VALUE) writer for a :READ-ONLY struct slot and
type-checks a slot with a declared :TYPE, so writing every slot back
unconditionally would make BACKUP signal on any such struct in node data --
turning a lossy snapshot into no snapshot at all."
  (let ((frozen (make-bk-frozen "cold")))
    (is (eq frozen (graph-db::backup-literalize frozen))
        "an unchanged struct should be passed through, not rebuilt")))

(test snapshot-text-preserves-geometry-struct-coordinate-element-type
  "REGRESSION.  A GEOMETRY reached through a node's data alist keeps the packed
DOUBLE-FLOAT element type of its coordinate ring across the snapshot TEXT round
trip (real writer + real restore readtable), and #V reads correctly nested
inside #S.  Before the fix the ring was written as a bare #(...)."
  (let* ((poly (%bk-polygon))
         (plist (list :v 'geo-place (list (cons :loc poly))
                      :id (graph-db::gen-vertex-id)
                      :revision 0 :deleted-p nil)))
    (multiple-value-bind (back text) (%backup-text-round-trip plist)
      (is (search "#V(DOUBLE-FLOAT" text)
          "writer should emit an element-typed #V ring inside the #S literal; ~
wrote: ~A" text)
      ;; the caller's geometry must not have been mutated into a wrapper
      (is (typep (first (geometry-coordinates poly))
                 '(simple-array double-float (*)))
          "BACKUP-LITERALIZE mutated the caller's geometry: ~S"
          (first (geometry-coordinates poly)))
      (let ((g (cdr (assoc :loc (third back)))))
        (is-true (geometryp g) "the :LOC geometry did not survive: ~S" back)
        (when (geometryp g)
          (is (eq :polygon (geometry-kind g))
              "restored geometry kind is ~S" (geometry-kind g))
          (let ((ring (first (geometry-coordinates g))))
            (is (equal 'double-float (array-element-type ring))
                "restored ring lost its element type: ~S (type-of ~S)"
                (array-element-type ring) (type-of ring))
            (is (typep ring '(simple-array double-float (*)))
                "restored ring is not a packed double-float array: ~S"
                (type-of ring)))
          ;; the consequence the element type actually buys: WALK-RING is
          ;; TYPEP-gated on (simple-array double-float (*)), so an untyped ring
          ;; makes the bbox four NILs and every caller does arithmetic on NIL.
          (multiple-value-bind (min-lon min-lat max-lon max-lat)
              (geometry-bbox g)
            (is (equal (list 10.0d0 40.0d0 11.0d0 41.0d0)
                       (list min-lon min-lat max-lon max-lat))
                "restored geometry bbox is ~S, expected (10 40 11 41)"
                (list min-lon min-lat max-lon max-lat))))))))

(test snapshot-replay-preserves-geometry-slot-element-type
  "REGRESSION, end to end.  A GEO-PLACE holding a POLYGON survives snapshot +
replay into a fresh graph with the ring's DOUBLE-FLOAT element type intact, so
GEOMETRY-BBOX on the restored node still answers.  Snapshot replay is the only
recovery route for graphs with no rebuild path, so this is the recovery gate."
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let* ((p1 (namestring dir1)) (p2 (namestring dir2))
             (id nil))
        (let ((g (make-graph *integration-graph-name* p1
                             :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq id (id (make-geo-place :loc (%bk-polygon)))))
            (graph-db:snapshot g))
          (close-graph g :snapshot-p nil))
        (let ((g2 (make-graph *integration-graph-name* p2
                              :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1)
                                  :graph-db/test)
                 (let ((v (lookup-vertex id)))
                   (is-true v "the polygon vertex ~A was not restored" id)
                   (when v
                     (let* ((geom (slot-value v 'loc))
                            (ring (and (geometryp geom)
                                       (first (geometry-coordinates geom)))))
                       (is-true (geometryp geom)
                                "restored LOC is not a geometry: ~S" geom)
                       (when ring
                         (is (equal 'double-float
                                    (array-element-type ring))
                             "restored ring lost its element type: ~S"
                             (type-of ring))
                         (is (typep ring '(simple-array double-float (*)))
                             "restored ring is not packed double-float: ~S"
                             (type-of ring))
                         (multiple-value-bind (min-lon min-lat max-lon max-lat)
                             (geometry-bbox geom)
                           (is (equal (list 10.0d0 40.0d0 11.0d0 41.0d0)
                                      (list min-lon min-lat max-lon max-lat))
                               "restored bbox is ~S, expected (10 40 11 41)"
                               (list min-lon min-lat max-lon max-lat))))))))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

;;; --- Verifiable snapshots (GH #127) --------------------------------------

(defun %bk-latest-snap (dir)
  (graph-db::find-newest-snapshot (format nil "~A/txn-log/" dir)))

(defun %bk-truncate-file (file fraction)
  "Cut FILE to FRACTION of its bytes -- what a heap-exhausted writer
leaves, except that since GH #127 the real writer's partials never bear
the snap- name; this simulates a bad copy or a pre-fix remnant."
  (let (bytes)
    (with-open-file (in file :element-type '(unsigned-byte 8))
      (setq bytes (make-array (floor (* (file-length in) fraction))
                              :element-type '(unsigned-byte 8)))
      (read-sequence bytes in))
    (with-open-file (out file :direction :output
                              :element-type '(unsigned-byte 8)
                              :if-exists :supersede)
      (write-sequence bytes out))))

(defmacro %bk-with-graph ((g dir) &body body)
  "A fresh integration graph in DIR, closed on EVERY exit -- an errored
test must not leak an open store into the image (store-id collision for
every test after it)."
  `(let ((,g (make-graph *integration-graph-name* (namestring ,dir)
                         :buffer-pool-size 1000)))
     (unwind-protect (progn ,@body)
       (ignore-errors (close-graph ,g :snapshot-p nil))
       (collect-garbage))))

(defun %bk-refusals (thunk)
  "(values THUNK-RESULT REFUSAL-REASONS), warnings muffled."
  (let ((reasons '()))
    (handler-bind ((snapshot-refused-warning
                     (lambda (w)
                       (push (graph-db::snapshot-refused-reason w) reasons)
                       (muffle-warning w))))
      (values (funcall thunk) reasons))))

(test a-truncated-snapshot-is-refused-and-the-previous-one-wins
  "GH #127, the #146 chain-breaker.  FIND-NEWEST-SNAPSHOT picked by
FILE-WRITE-DATE alone, so a truncated file won PRECISELY because it was
newest, and REPLAY reported a clean restore of half a graph.  Now a
modern file with the header but no completion trailer is refused with a
warning and the next newest complete one is chosen."
  (with-temp-directory (dir)
    (%bk-with-graph (g dir)
      (let ((*graph* g))
        (with-transaction () (make-g-person :name "First"))
        (graph-db:snapshot g)
        (sleep 1)                       ; distinct FILE-WRITE-DATEs
        (with-transaction () (make-g-person :name "Second"))
        (graph-db:snapshot g))
      (multiple-value-bind (newest) (%bk-latest-snap (namestring dir))
        (is-true newest)
        (%bk-truncate-file newest 0.5)
        (multiple-value-bind (chosen reasons)
            (%bk-refusals (lambda () (%bk-latest-snap (namestring dir))))
          (is (member :truncated reasons)
              "the refusal is loud, not a silent skip")
          (is-true chosen "the previous complete snapshot is chosen")
          (when chosen
            (is (not (equal (namestring chosen) (namestring newest)))
                "and it is not the truncated one")))))))

(test a-legacy-snapshot-without-a-header-restores-with-a-warning
  "GH #127.  Every snapshot in the field predates the header; refusing
them all would break every existing store's replay.  Unverifiable is
accepted -- loudly."
  (with-temp-directory (dir)
    (%bk-with-graph (g dir)
      (let ((*graph* g))
        (with-transaction () (make-g-person :name "Elder"))
        (graph-db:snapshot g))
      (multiple-value-bind (file) (%bk-latest-snap (namestring dir))
        ;; Strip the markers: exactly what a pre-#127 writer produced.
        (let ((lines (uiop:read-file-lines file)))
          (with-open-file (out file :direction :output
                                    :if-exists :supersede)
            (dolist (line lines)
              (unless (or (uiop:string-prefix-p "(:SNAPSHOT-HEADER" line)
                          (uiop:string-prefix-p "(:SNAPSHOT-COMPLETE"
                                                line))
                (write-line line out)))))
        (multiple-value-bind (chosen reasons)
            (%bk-refusals (lambda () (%bk-latest-snap (namestring dir))))
          (is (equal '(:legacy) reasons))
          (is (equal (namestring file) (namestring chosen))))))))

(test the-newest-snapshot-is-found-from-a-txn-dir-without-a-slash
  "REPLAY's TXN-DIR is public, and \"/x/txn-log\" names the directory as
well as \"/x/txn-log/\" does.  cl-fad listed either; some UIOPs list
/x/ for the first, which holds no snapshot (GH #461)."
  (with-temp-directory (dir)
    (%bk-with-graph (g dir)
      (let ((*graph* g))
        (with-transaction () (make-g-person :name "Slashless"))
        (graph-db:snapshot g)))
    (let ((with-slash (%bk-latest-snap (namestring dir)))
          (without (graph-db::find-newest-snapshot
                    (namestring (merge-pathnames "txn-log" dir)))))
      (is-true with-slash)
      (is (equal (and with-slash (namestring with-slash))
                 (and without (namestring without)))))))

(test an-interrupted-snapshot-never-bears-the-snap-name
  "GH #127.  The writer works under in-progress.* -- a name the ^snap-
scan can never match -- and renames only after the completion trailer is
written, so however the writer dies, no snap- file appears and the
partial is deleted on the way out."
  (with-temp-directory (dir)
    (%bk-with-graph (g dir)
      (let ((orig (fdefinition 'graph-db::backup)))
        (let ((*graph* g))
          (with-transaction () (make-g-person :name "Doomed")))
        (unwind-protect
             (progn
               (setf (fdefinition 'graph-db::backup)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (error "mid-snapshot failure (fixture)")))
               (let ((*graph* g))
                 (signals error
                   (graph-db:snapshot g :check-data-integrity-p nil))))
          (setf (fdefinition 'graph-db::backup) orig)))
      (let ((leftovers (append
                        ;; nothing bearing the snap- name in txn-log/
                        (remove-if-not
                         (lambda (f)
                           (cl-ppcre:scan "^snap-" (file-namestring f)))
                         (uiop:directory-files
                          (format nil "~A/txn-log/" (namestring dir))))
                        ;; and no stranded partial in in-progress/
                        (directory
                         (format nil "~A/txn-log/in-progress/*"
                                 (namestring dir))))))
        (is (null leftovers)
            "no snap- file and no stranded partial: ~S" leftovers)))))

(test a-verified-snapshot-round-trips
  "The markers are content-free to the reader: a modern snapshot replays
exactly as before, and the file self-identifies as :COMPLETE."
  (with-temp-directory (dir)
    (with-temp-directory (dir2)
      (%bk-with-graph (g dir)
        (let ((*graph* g))
          (with-transaction () (make-g-person :name "Round" :age 42))
          (graph-db:snapshot g))
        (multiple-value-bind (file) (%bk-latest-snap (namestring dir))
          (is (eq :complete (graph-db::%snapshot-completeness file)))))
      ;; Same NAME, fresh directory: the schema's types are registered
      ;; under the graph NAME, so a differently named target would refuse
      ;; every vertex as an unknown type (as the older round-trip tests).
      (let ((g2 (make-graph *integration-graph-name* (namestring dir2)
                            :buffer-pool-size 1000)))
        (unwind-protect
             (progn
               (let ((*graph* g2))
                 (graph-db:replay g2 (format nil "~A/txn-log/" (namestring dir))
                         :graph-db/test))
               (let ((people (map-vertices 'identity g2
                                           :vertex-type 'g-person
                                           :collect-p t)))
                 (is (= 1 (length people)))
                 (is (string= "Round" (name (first people))))))
          (ignore-errors (close-graph g2 :snapshot-p nil))
          (collect-garbage))))))


;;; ---------------------------------------------------------------------------
;;; GH #354: the snapshot file must not depend on the caller's printer or
;;; reader state.  A caller that binds print limits (a SWANK client, cl-mcp's
;;; remote-eval) used to get a file full of # and ... that REPLAY cannot read.
;;; ---------------------------------------------------------------------------

(def-vertex bk-deep ()
  ((nested)                             ; a list nested past any print level
   (longvec)                            ; a general vector past any print length
   (dbl :type double-float))
  :graph-db-integration-test)

(defparameter *bk-deep-nested*
  '(1 (2 (3 (4 (5 (6 (7 (8 (9 (10)))))))))))

(defparameter *bk-deep-longvec*
  (coerce (loop for i from 1 to 12 collect i) 'simple-vector))

(test snapshot-is-independent-of-caller-printer-state
  "Snapshot under hostile printer and reader bindings -- print level 2,
print length 3, downcase, double-float as the default float format --
then replay under the standard ones: the deep list, the long vector and
the double survive unchanged (GH #354)."
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let ((p1 (namestring dir1)) (p2 (namestring dir2)) vid)
        (let ((g (make-graph *integration-graph-name* p1
                             :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq vid (id (make-bk-deep :nested *bk-deep-nested*
                                          :longvec *bk-deep-longvec*
                                          :dbl 1.0000000001d0))))
            (let ((*print-level* 2)
                  (*print-length* 3)
                  (*print-case* :downcase)
                  (*read-default-float-format* 'double-float))
              (is (= 1 (graph-db:snapshot g)))))
          (close-graph g :snapshot-p nil))
        (let ((g2 (make-graph *integration-graph-name* p2
                              :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1)
                                  :graph-db/test)
                 (let ((v (lookup-vertex vid)))
                   (is-true v "the bk-deep vertex was not restored")
                   (when v
                     (is (equal *bk-deep-nested* (slot-value v 'nested))
                         "nested list came back as ~S" (slot-value v 'nested))
                     (is (equalp *bk-deep-longvec* (slot-value v 'longvec))
                         "long vector came back as ~S" (slot-value v 'longvec))
                     (is (eql 1.0000000001d0 (slot-value v 'dbl))
                         "double came back as ~S" (slot-value v 'dbl)))))
            (close-graph g2 :snapshot-p nil)
            (collect-garbage)))))))

;;; --- Snapshot retention (GH #441) ------------------------------------------

(defun %bk-snap-files (dir)
  "The snap- files under DIR/txn-log/, oldest first by FILE-WRITE-DATE."
  (sort (directory (merge-pathnames "txn-log/snap-*"
                                    (uiop:ensure-directory-pathname
                                     (namestring dir))))
        #'< :key #'file-write-date))

(test snapshot-keep-prunes-the-complete-files-beyond-the-newest-n
  "GH #441: nothing ever deleted a snapshot, so a store that closed often
kept one full copy of itself per close.  :KEEP N leaves the N newest
complete files; the default, NIL, keeps every one as before."
  (with-temp-directory (dir)
    (%bk-with-graph (g dir)
      (let ((*graph* g))
        (with-transaction () (make-g-person :name "One"))
        (graph-db:snapshot g)
        (sleep 1)                       ; distinct FILE-WRITE-DATEs
        (graph-db:snapshot g)
        (sleep 1)
        (let ((before (%bk-snap-files dir)))
          (is (= 2 (length before)) "the default keeps every snapshot")
          (multiple-value-bind (count pruned) (graph-db:snapshot g :keep 2)
            (is (integerp count))
            ;; File names, not namestrings: the engine lists with
            ;; UIOP:DIRECTORY-FILES and %BK-SNAP-FILES with DIRECTORY,
            ;; which resolves a symlinked scratch root (macOS /var, #501).
            (is (equal (mapcar #'file-namestring pruned)
                       (list (file-namestring (first before))))
                "the one file beyond the newest two is the oldest: ~S"
                pruned)
            (let ((left (%bk-snap-files dir)))
              (is (= 2 (length left)))
              (is-false (probe-file (first before)))
              (is (string= (file-namestring
                            (graph-db::find-newest-snapshot
                             (format nil "~A/txn-log/" dir)))
                           (file-namestring (second left)))
                  "the newest complete file is the one REPLAY would read"))))
        (signals error (graph-db:snapshot g :keep 0))))))

(test snapshot-keep-counts-only-complete-files-and-leaves-the-rest
  "GH #441: a truncated file is neither counted toward :KEEP nor deleted,
so it can never push a good snapshot out, and the evidence of a cut
stays on disk."
  (with-temp-directory (dir)
    (%bk-with-graph (g dir)
      (let ((*graph* g))
        (with-transaction () (make-g-person :name "Old"))
        (graph-db:snapshot g)
        (sleep 1)
        (graph-db:snapshot g)
        (sleep 1)
        (destructuring-bind (old cut) (%bk-snap-files dir)
          (%bk-truncate-file cut 0.5)
          (graph-db:snapshot g :keep 1)
          (let ((left (%bk-snap-files dir)))
            (is (= 2 (length left)))
            (is-false (probe-file old) "the older complete file is gone")
            (is-true (probe-file cut) "the truncated file is left alone")))))))

(test close-graph-prunes-snapshots-by-*snapshot-keep*
  "GH #441: CLOSE-GRAPH's own snapshot honours the graph-wide default."
  (with-temp-directory (dir)
    (let ((g (make-graph *integration-graph-name* (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction () (make-g-person :name "Only"))
             (graph-db:snapshot g)
             (sleep 1)
             (let ((graph-db:*snapshot-keep* 1))
               (close-graph g))
             (is (= 1 (length (%bk-snap-files dir)))))
        (ignore-errors (close-graph g :snapshot-p nil))
        (collect-garbage)))))
