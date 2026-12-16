;;;; SCOPE-NODE-SET: reference-class vertices are TERMINAL in the walk.
;;;;
;;;; The reference-set ships global reference data BY CLASS (e.g. a whole parts
;;;; catalogue) so a device can classify items locally, while that data's
;;;; hub-only neighbours (part-detail) stay behind. It did that by adding those
;;;; vertices to the result WITHOUT enqueueing them -- so "don't walk out of the
;;;; catalogue" was a property of HOW they were added, not of WHAT they are.
;;;;
;;;; That distinction is invisible until an edge points INTO the catalogue.  The moment
;;;; a device's edge-type bound includes one (an ITEM-OF-TYPE-style reference
;;;; edge,
;;;; which carries an item's type reference to the field), the walk reaches the
;;;; catalogue vertex
;;;; through the front door, enqueues it, and fans back out along its INCOMING edges --
;;;; touching EVERY item in the database that shares that type, paying a
;;;; DISCLOSABLE-P (and its parent-chain traversal) on each before
;;;; rejecting it.  The result is still correct; it is just O(all items)
;;;; per device sync.
;;;;
;;;; So the rule is now a property of the vertex: a reference-class vertex is shipped and
;;;; never traversed out of, however it was reached.  These tests pin that, because
;;;; nothing else in the unit suite covers SCOPE-NODE-SET at all.

(in-package #:graph-db/test)

(def-suite peer-scope-suite
  :description "SCOPE-NODE-SET: the closed disclosable subgraph; reference vertices are terminal."
  :in graph-db-suite)

(in-suite peer-scope-suite)

(defparameter *scope-origin*
  (make-array 16 :element-type '(unsigned-byte 8) :initial-element 11)
  "A fixed device origin for the scope tests.")

(defmacro with-scope-graph ((g &key reference-classes) &body body)
  "A peer-graph (device role: no socket, no accept loop) carrying the g-* schema.
REFERENCE-CLASSES is the ship-by-class set SCOPE-NODE-SET treats as terminal."
  `(with-temp-directory (dir)
     (let ((,g (make-graph *integration-graph-name* (namestring dir)
                           :peer-role :device :origin-id *scope-origin*
                           :peer-host "localhost" :replication-port 0
                           :reference-classes ,reference-classes
                           :buffer-pool-size 1000)))
       (unwind-protect (let ((*graph* ,g)) ,@body)
         (ignore-errors (close-graph ,g :snapshot-p nil))))))

(test reference-vertices-are-terminal-in-the-walk
  "An edge INTO a reference-class vertex ships, but the walk must NOT continue out of that
vertex -- not even to ask whether its other neighbours are disclosable.  Without this, one
in-scope edge into a shared catalogue entry drags the entire corpus of that entry's other
neighbours through DISCLOSABLE-P on every sync."
  (with-scope-graph (g :reference-classes '(g-employee))
    (let (root catalogue stranger asked)
      (with-transaction ()
        (setq root      (make-g-person :name "root")           ; the scope root
              stranger  (make-g-person :name "stranger")       ; OUT of scope
              catalogue (make-g-employee :name "catalogue" :title "reference")))
      (with-transaction ()
        (make-g-knows :from root :to catalogue)                ; the edge INTO the catalogue
        (make-g-knows :from stranger :to catalogue))           ; ...and someone else's
      ;; Ship everything except the stranger, and record every vertex we are asked about.
      (setf (graph-db::export-predicate g)
            (lambda (vertex graph scope)
              (declare (ignore graph scope))
              (push (name vertex) asked)
              (not (string= (name vertex) "stranger"))))
      (multiple-value-bind (vset eset)
          (graph-db::scope-node-set g (list (id root)) '("any") :edge-types '(g-knows))
        ;; the root, the catalogue entry, and the edge between them all ship
        (is (gethash (id root) vset)      "the scope root ships")
        (is (gethash (id catalogue) vset) "the reference vertex ships")
        (is (= 1 (hash-table-count eset)) "exactly the root->catalogue edge ships")
        ;; the stranger does not
        (is (not (gethash (id stranger) vset)) "an out-of-scope vertex never ships")
        ;; ...AND WAS NEVER EVEN CONSIDERED.  This is the actual regression guard: without
        ;; the terminal rule the walk enqueues the catalogue vertex, follows its INCOMING
        ;; g-knows edge, and calls DISCLOSABLE-P on the stranger to reject it.  Correct, but
        ;; it is the O(all finds) blow-up.
        (is (not (member "stranger" asked :test #'string=))
            "the walk must not traverse OUT of a reference vertex (it asked about the stranger)")))))

(test a-non-reference-vertex-is-still-traversed
  "The terminal rule must apply ONLY to reference classes -- an ordinary vertex still
propagates the walk, or the closed subgraph would collapse to the roots."
  (with-scope-graph (g :reference-classes '(g-employee))
    (let (a b c)
      (with-transaction ()
        (setq a (make-g-person :name "a")
              b (make-g-person :name "b")
              c (make-g-person :name "c")))
      (with-transaction ()
        (make-g-knows :from a :to b)
        (make-g-knows :from b :to c))                    ; two hops from the root
      (multiple-value-bind (vset eset)
          (graph-db::scope-node-set g (list (id a)) '("any") :edge-types '(g-knows))
        (is (gethash (id b) vset) "one hop out")
        (is (gethash (id c) vset) "TWO hops out -- ordinary vertices still propagate")
        (is (= 2 (hash-table-count eset)) "both edges ship")))))

(test the-reference-set-still-ships-by-class
  "A reference-class vertex ships even when NOTHING points at it -- that is the whole point
of the reference set (the device gets the entire catalogue so it can classify locally)."
  (with-scope-graph (g :reference-classes '(g-employee))
    (let (root orphan)
      (with-transaction ()
        (setq root   (make-g-person :name "root")
              orphan (make-g-employee :name "orphan" :title "unreferenced")))
      (multiple-value-bind (vset eset)
          (graph-db::scope-node-set g (list (id root)) '("any") :edge-types '(g-knows))
        (declare (ignore eset))
        (is (gethash (id orphan) vset)
            "an unreferenced reference-class vertex still ships (by class, not by reachability)")))))

;;; The ways no test took (GH #604).

(defun %scope-string-ids (nodes-or-ids)
  "NODES-OR-IDS, a hash table's keys or a list, as sorted string ids."
  (sort (mapcar #'graph-db::string-id
                (if (hash-table-p nodes-or-ids)
                    (loop for id being the hash-keys of nodes-or-ids
                          collect id)
                    nodes-or-ids))
        #'string<))

(test a-plain-graph-scopes-its-whole-component
  "On a graph that is not a peer graph every vertex is disclosable and no
reference set ships: the walk returns what the roots reach (GH #604)."
  (with-test-graph (g)
    (let (a b c lone)
      (with-transaction ()
        (setq a (make-g-person :name "a")
              b (make-g-person :name "b")
              c (make-g-person :name "c")
              lone (make-g-employee :name "lone" :title "unreached")))
      (with-transaction ()
        (make-g-knows :from a :to b)
        (make-g-knows :from c :to b))
      (multiple-value-bind (vset eset)
          (graph-db::scope-node-set g (list (id a)) '("any")
                                    :edge-types '(g-knows))
        (is (equal (%scope-string-ids (list (id a) (id b) (id c)))
                   (%scope-string-ids vset)))
        (is (= 2 (hash-table-count eset)))
        (is (not (gethash (id lone) vset)))))))

(test a-root-may-be-a-vertex-or-its-id
  "ROOTS takes vertices as well as ids, to the same scope (GH #604)."
  (with-scope-graph (g)
    (let (a b)
      (with-transaction ()
        (setq a (make-g-person :name "a")
              b (make-g-person :name "b")))
      (with-transaction ()
        (make-g-knows :from a :to b))
      (let ((by-vertex (graph-db::scope-node-set g (list a) '("any")
                                                 :edge-types '(g-knows)))
            (by-id (graph-db::scope-node-set g (list (id a)) '("any")
                                             :edge-types '(g-knows))))
        (is (equal (%scope-string-ids (list (id a) (id b)))
                   (%scope-string-ids by-vertex)))
        (is (equal (%scope-string-ids by-id)
                   (%scope-string-ids by-vertex)))))))

(test an-undisclosed-vertex-is-judged-once
  "A vertex the predicate refuses is asked about once, however many
disclosed neighbours reach it, and no edge to it ships (GH #604)."
  (with-scope-graph (g)
    (let (a b stranger (asked 0))
      (with-transaction ()
        (setq a (make-g-person :name "a")
              b (make-g-person :name "b")
              stranger (make-g-person :name "stranger")))
      (with-transaction ()
        (make-g-knows :from a :to b)
        (make-g-knows :from a :to stranger)
        (make-g-knows :from b :to stranger))
      (setf (graph-db::export-predicate g)
            (lambda (vertex graph scope)
              (declare (ignore graph scope))
              (cond ((string= (name vertex) "stranger") (incf asked) nil)
                    (t t))))
      (multiple-value-bind (vset eset)
          (graph-db::scope-node-set g (list (id a)) '("any")
                                    :edge-types '(g-knows))
        (is (= 1 asked))
        (is (not (gethash (id stranger) vset)))
        (is (= 1 (hash-table-count eset)) "only a->b ships")))))

(test an-edge-whose-far-end-is-gone-does-not-ship
  "A device's purge can take a vertex and leave an edge the device made
to it.  That edge does not ship: the edge reads drop an edge whose far
end is not live (GH #373), so the walk never meets it (GH #604)."
  (with-scope-graph (g)
    (let (a gone)
      (with-transaction ()
        (setq a (make-g-person :name "a")
              gone (make-g-person :name "gone")))
      (with-transaction ()
        (make-g-knows :from a :to gone))
      (graph-db::apply-peer-purge g (list (id gone)))
      (is (null (lookup-vertex (id gone) :graph g)) "the vertex is gone")
      (multiple-value-bind (vset eset)
          (graph-db::scope-node-set g (list (id a)) '("any")
                                    :edge-types '(g-knows))
        (is (equal (%scope-string-ids (list (id a)))
                   (%scope-string-ids vset)))
        (is (= 0 (hash-table-count eset)))))))

(test scope-walk-excluded-types
  "With no EDGE-TYPES the walk skips *SCOPE-WALK-EXCLUDED-EDGE-TYPES*,
both ways; naming a type in EDGE-TYPES follows it (GH #646)."
  (with-scope-graph (g)
    (let (a b c d a-b a-c d-a)
      (with-transaction ()
        (setq a (make-g-person :name "a")
              b (make-g-person :name "b")
              c (make-g-person :name "c")
              d (make-g-person :name "d")))
      (with-transaction ()
        (setq a-b (make-g-knows :from a :to b)
              a-c (make-g-likes :from a :to c)
              d-a (make-g-knows :from d :to a)))
      (let ((graph-db::*scope-walk-excluded-edge-types* '(g-knows)))
        (multiple-value-bind (vset eset)
            (graph-db::scope-node-set g (list (id a)) '("any"))
          (is (equal (%scope-string-ids (list (id a) (id c)))
                     (%scope-string-ids vset)))
          (is (equal (%scope-string-ids (list (id a-c)))
                     (%scope-string-ids eset))))
        (multiple-value-bind (vset eset)
            (graph-db::scope-node-set g (list (id a)) '("any")
                                      :edge-types '(g-knows))
          (is (equal (%scope-string-ids (list (id a) (id b) (id d)))
                     (%scope-string-ids vset)))
          (is (equal (%scope-string-ids (list (id a-b) (id d-a)))
                     (%scope-string-ids eset)))))
      (let ((graph-db::*scope-walk-excluded-edge-types* '()))
        (is (= 4 (hash-table-count
                  (graph-db::scope-node-set g (list (id a)) '("any")))))))))

(test reconcile-manifest-ships-what-entered-and-purges-what-left
  "Against a manifest, CREATES are the scope's nodes the device lacks and
PURGES the manifest's ids now out of scope; what the device holds and
is still in scope is neither (GH #604)."
  (with-scope-graph (g)
    (let (a b left a-b a-left)
      (with-transaction ()
        (setq a (make-g-person :name "a")
              b (make-g-person :name "b")
              left (make-g-person :name "left")))
      (with-transaction ()
        (setq a-b (make-g-knows :from a :to b)
              a-left (make-g-knows :from a :to left)))
      (setf (graph-db::export-predicate g)
            (lambda (vertex graph scope)
              (declare (ignore graph scope))
              (not (string= (name vertex) "left"))))
      ;; The device holds A, LEFT and A's edge to LEFT.  LEFT has since
      ;; left the scope, and B and A's edge to B are new to it.
      (multiple-value-bind (creates purges)
          (graph-db::reconcile-manifest g (list (id a)) '("any")
                                        (list (id a) (id left) (id a-left))
                                        :edge-types '(g-knows))
        (is (equal (%scope-string-ids (list (id b) (id a-b)))
                   (%scope-string-ids (mapcar #'id creates))))
        (is (equal (%scope-string-ids (list (id left) (id a-left)))
                   (%scope-string-ids purges)))))))
