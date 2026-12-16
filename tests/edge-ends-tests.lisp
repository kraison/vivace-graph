;;;; tests/edge-ends-tests.lisp -- an edge whose end is an edge: made,
;;;; read, ranked and removed like any other (GH #632; design:
;;;; docs/superpowers/specs/2026-12-16-edge-ends-design.md).

(in-package #:graph-db/test)

(defparameter *een-graph-name* :graph-db-edge-ends-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *een-graph-name* graph-db::*schema-node-metadata*) nil))

(def-vertex een-thing () ((een-name :initarg :een-name))
  :graph-db-edge-ends-test)
(def-edge een-joins () () :graph-db-edge-ends-test)
(def-edge een-notes () ((een-text :initarg :een-text))
  :graph-db-edge-ends-test)

(defparameter *een-far-name* :graph-db-edge-ends-far)

(eval-when (:load-toplevel :execute)
  (setf (gethash *een-far-name* graph-db::*schema-node-metadata*) nil))

(def-vertex een-far-thing () ((een-name :initarg :een-name))
  :graph-db-edge-ends-far)
(def-edge een-far-joins () () :graph-db-edge-ends-far)

(def-suite edge-ends-suite
  :description "An edge whose end is an edge (GH #632)."
  :in graph-db-suite)

(in-suite edge-ends-suite)

(defmacro with-een-graph ((g) &body body)
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (make-graph *een-graph-name* (namestring ,dir)
                             :buffer-pool-size 1000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun %een-base ()
  "Two things and a JOINS between them, committed.  => (A B E) ids."
  (with-transaction ()
    (let* ((a (make-een-thing :een-name "a"))
           (b (make-een-thing :een-name "b"))
           (e (make-een-joins :from a :to b)))
      (list (id a) (id b) (id e)))))

(defun %een-note (from to &optional (text "n"))
  "A committed NOTES from FROM to TO, nodes or ids.  => its id."
  (with-transaction ()
    (id (make-een-notes :from from :to to :een-text text))))

(defmacro een-both-caches (&body body)
  "BODY with the node cache on, then off: the cache is keyed by id
alone, so a lookup of the wrong kind behaves differently under it."
  `(dolist (cached '(t nil))
     (let ((graph-db::*cache-enabled* cached)) ,@body)))

(defun %een-ids (edges)
  (mapcar (lambda (e) (string-id (id e))) edges))

(defun %een-has (id edges)
  (member (string-id id) (%een-ids edges) :test #'string=))

(defun %een-scan (g &rest keys)
  "The NOTES edges MAP-EDGES returns in G under KEYS."
  (apply #'map-edges #'identity g :edge-type 'een-notes :collect-p t
         keys))

;;; Task 1: liveness, making, LOOKUP-EDGE-END

(test an-edge-to-an-edge-is-active
  (een-both-caches
    (with-een-graph (g)
      (destructuring-bind (a b e) (%een-base)
        (declare (ignore b))
        (let ((n (%een-note (lookup-vertex a) (lookup-edge e))))
          (is-true (graph-db::active-edge-p (lookup-edge n) :graph g))
          (is-true (%een-has n (%een-scan g)))
          (is-true (%een-has n (%een-scan g :vertex (lookup-vertex a)
                                            :direction :out))))))))

(test an-edge-from-an-edge-is-active
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore a))
      (let ((n (%een-note (lookup-edge e) (lookup-vertex b))))
        (is-true (graph-db::active-edge-p (lookup-edge n) :graph g))
        (is-true (%een-has n (%een-scan g)))
        (is-true (%een-has n (%een-scan g :vertex (lookup-vertex b)
                                          :direction :in)))))))

(test an-edge-between-edges-is-active
  (een-both-caches
    (with-een-graph (g)
      (destructuring-bind (a b e) (%een-base)
        (let* ((e2 (with-transaction ()
                     (id (make-een-joins :from (lookup-vertex b)
                                         :to (lookup-vertex a)))))
               (n (%een-note (lookup-edge e) (lookup-edge e2))))
          (is-true (graph-db::active-edge-p (lookup-edge n) :graph g))
          (is-true (%een-has n (%een-scan g :vertex (lookup-edge e)
                                            :direction :out)))
          (is-true (%een-has n (%een-scan g :vertex (lookup-edge e2)
                                            :direction :in)))
          (is (graph-db::id-equal e (from (lookup-edge n))))
          (is (graph-db::id-equal e2 (to (lookup-edge n)))))))))

(test an-edge-given-an-id-that-names-an-edge-is-active
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b))
      (let ((n (%een-note a e)))
        (is-true (graph-db::active-edge-p (lookup-edge n) :graph g))))))

(test an-edge-to-a-missing-end-is-as-before
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b e))
      (let ((n (%een-note (lookup-vertex a)
                          (graph-db::gen-edge-id
                           (graph-db::store-id g)))))
        (is-false (graph-db::active-edge-p (lookup-edge n) :graph g))
        (is-false (%een-has n (%een-scan g)))
        (is-true (%een-has n (%een-scan g :include-deleted-p t)))))))

(test lookup-edge-end-finds-either
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b))
      (is (typep (graph-db:lookup-edge-end a :graph g) 'een-thing))
      (is (typep (graph-db:lookup-edge-end e :graph g) 'een-joins))
      (is (typep (graph-db:lookup-edge-end (string-id e) :graph g) 'een-joins))
      (is (null (graph-db:lookup-edge-end (graph-db::gen-edge-id
                              (graph-db::store-id g))
                             :graph g))))))

(test an-edge-to-an-edge-is-seen-in-its-own-transaction
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b))
      (with-transaction ()
        ;; An end committed earlier.
        (let ((n (make-een-notes :from (lookup-vertex a)
                                 :to (lookup-edge e) :een-text "n")))
          (is-true (%een-has (id n) (%een-scan g)))
          (is-true (%een-has (id n) (%een-scan g :vertex (lookup-edge e)
                                                 :direction :in))))
        ;; An end this transaction makes.
        (let* ((c (make-een-thing :een-name "c"))
               (e2 (make-een-joins :from (lookup-vertex a) :to c))
               (n2 (make-een-notes :from c :to e2 :een-text "n2")))
          (is-true (%een-has (id n2) (%een-scan g)))
          (is-true (%een-has (id n2) (%een-scan g :vertex e2
                                                  :direction :in))))))))

;;; Task 2: a node's edges, the pair read, deleting an end

(test the-edges-out-of-and-into-an-edge
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (let ((out (%een-note (lookup-edge e) (lookup-vertex b) "out"))
            (in (%een-note (lookup-vertex a) (lookup-edge e) "in")))
        (let ((edge (lookup-edge e)))
          (is (equal (list (string-id out))
                     (%een-ids (outgoing-edges edge :graph g))))
          (is (equal (list (string-id in))
                     (%een-ids (incoming-edges edge :graph g))))
          (is (equal (list (string-id in))
                     (%een-ids (incoming-edges edge :graph g
                                               :edge-type 'een-notes))))
          (is (null (incoming-edges edge :graph g
                                    :edge-type 'een-joins))))))))

(test the-pair-read-takes-an-edge
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (let ((n (%een-note (lookup-vertex a) (lookup-edge e))))
        (is (equal (list (string-id n))
                   (%een-ids (%een-scan g :from-vertex (lookup-vertex a)
                                          :to-vertex (lookup-edge e)))))
        (is (null (%een-scan g :from-vertex (lookup-vertex b)
                               :to-vertex (lookup-edge e))))))))

(test edge-exists-p-takes-an-edge
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (%een-note (lookup-vertex a) (lookup-edge e))
      (is-true (graph-db::edge-exists-p 'een-notes (lookup-vertex a)
                                        (lookup-edge e) :graph g))
      (is-false (graph-db::edge-exists-p 'een-notes (lookup-vertex b)
                                         (lookup-edge e) :graph g)))))

(test deleting-an-end-edge-hides-what-ends-at-it
  (een-both-caches
    (with-een-graph (g)
      (destructuring-bind (a b e) (%een-base)
        (declare (ignore b))
        (let ((n (%een-note (lookup-vertex a) (lookup-edge e))))
          (is-true (%een-has n (%een-scan g)))
          (with-transaction () (mark-deleted (lookup-edge e)))
          (is-false (graph-db::active-edge-p (lookup-edge n) :graph g))
          (is-false (%een-has n (%een-scan g)))
          (is-false (%een-has n (outgoing-edges (lookup-vertex a)
                                                :graph g))))))))

(test compact-edges-collects-what-ended-at-a-deleted-edge
  (een-both-caches
    (with-een-graph (g)
      (destructuring-bind (a b e) (%een-base)
        (declare (ignore b))
        (let ((n (%een-note (lookup-vertex a) (lookup-edge e)))
              (kept (%een-note (lookup-vertex a) (lookup-vertex a))))
          (graph-db::compact-edges g)
          (is-true (%een-has n (%een-scan g)))
          (with-transaction () (mark-deleted (lookup-edge e)))
          (graph-db::compact-edges g)
          (is-false (%een-has n (%een-scan g :include-deleted-p t)))
          (is-true (%een-has kept (%een-scan g))))))))

;;; Task 3: NODE-RANK

(test node-rank-counts-the-nesting
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b))
      (let* ((n2 (%een-note (lookup-vertex a) (lookup-edge e)))
             (n3 (%een-note (lookup-edge n2) (lookup-edge e))))
        (is (= 0 (graph-db:node-rank (lookup-vertex a) :graph g)))
        (is (= 1 (graph-db:node-rank (lookup-edge e) :graph g)))
        (is (= 2 (graph-db:node-rank (lookup-edge n2) :graph g)))
        (is (= 3 (graph-db:node-rank (lookup-edge n3) :graph g)))))))

(test node-rank-of-a-missing-end-is-as-a-vertex
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b e))
      (let ((n (%een-note (lookup-vertex a)
                          (graph-db::gen-edge-id
                           (graph-db::store-id g)))))
        (is (= 1 (graph-db:node-rank (lookup-edge n) :graph g)))))))

(test a-cycle-of-ends-is-reported-and-loops-no-reader
  ;; Only a caller's own ids can make one (design section 5).
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b e))
      (let ((x1 (graph-db::gen-edge-id (graph-db::store-id g)))
            (x2 (graph-db::gen-edge-id (graph-db::store-id g))))
        (with-transaction ()
          (make-een-notes :id x1 :from a :to x2 :een-text "1")
          (make-een-notes :id x2 :from a :to x1 :een-text "2"))
        (signals graph-db:edge-rank-cycle
          (graph-db:node-rank (lookup-edge x1) :graph g))
        (is (search "its own end"
                    (princ-to-string
                     (handler-case
                         (graph-db:node-rank (lookup-edge x1) :graph g)
                       (graph-db:edge-rank-cycle (c) c)))))
        (is (graph-db::id-equal
             x1 (id (graph-db:edge-rank-cycle-node
                     (handler-case
                         (graph-db:node-rank (lookup-edge x1) :graph g)
                       (graph-db:edge-rank-cycle (c) c))))))
        (is-true (graph-db::active-edge-p (lookup-edge x1) :graph g))
        (is (= 2 (length (%een-scan g))))
        (is (= 1 (length (incoming-edges (lookup-edge x1) :graph g))))))))

;;; The lookups say what kind they found; liveness is recursive

(test a-vertex-lookup-never-answers-an-edge
  ;; The node cache is keyed by id alone (GH #271).
  (dolist (cached '(t nil))
    (let ((graph-db::*cache-enabled* cached))
      (with-een-graph (g)
        (destructuring-bind (a b e) (%een-base)
          (declare (ignore b))
          (is (typep (lookup-edge e :graph g) 'een-joins))
          (is (null (lookup-vertex e :graph g)))
          (is (typep (lookup-vertex a :graph g) 'een-thing))
          (is (null (lookup-edge a :graph g)))
          (is (typep (graph-db:lookup-edge-end e :graph g)
                     'een-joins)))))))

(test an-edge-about-an-edge-whose-end-is-gone-is-hidden
  ;; So a read, a compaction and a snapshot agree (design 5).
  (een-both-caches
    (with-een-graph (g)
      (destructuring-bind (a b e) (%een-base)
        (let* ((c (with-transaction ()
                    (id (make-een-thing :een-name "c"))))
               (n (%een-note (lookup-vertex c) (lookup-edge e)))
               (n2 (%een-note (lookup-vertex c) (lookup-edge n)))
               (kept (%een-note (lookup-vertex c) (lookup-vertex a))))
          (is-true (%een-has n2 (%een-scan g)))
          (with-transaction () (mark-deleted (lookup-vertex b)))
          (is-false (graph-db::active-edge-p (lookup-edge e) :graph g))
          (is-false (%een-has n (%een-scan g)))
          (is-false (%een-has n2 (%een-scan g)))
          (is-true (%een-has kept (%een-scan g)))
          ;; One pass collects the whole chain, whatever its order.
          (graph-db::compact-edges g)
          (let ((left (%een-scan g :include-deleted-p t)))
            (is-false (%een-has n left))
            (is-false (%een-has n2 left))
            (is-true (%een-has kept left))))))))

;;; Task 4: the readers.  A general walk stays on the base graph; the
;;; adjacency functors take and bind a node of either kind.

(defun %een-sids (nodes)
  (sort (mapcar #'string-id nodes) #'string<))

(test traverse-neither-follows-nor-reports-an-edge-end
  ;; The cache on only: with it off TRAVERSE never ends on a cycle
  ;; (GH #645).
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (let ((c (with-transaction ()
                 (id (make-een-thing :een-name "c")))))
        ;; a -> e, and e -> c: C is reached only through an edge.
        (%een-note (lookup-vertex a) (lookup-edge e))
        (%een-note (lookup-edge e) (lookup-vertex c))
        (is (equal (list (string-id b))
                   (%een-sids (traverse (lookup-vertex a) :graph g
                                        :direction :out
                                        :edge-type 'graph-db::edge))))
        (is (null (traverse (lookup-vertex c) :graph g :direction :in
                            :edge-type 'graph-db::edge)))
        (let ((paths (traverse (lookup-vertex a) :graph g
                               :direction :both :return-paths t
                               :edge-type 'graph-db::edge)))
          (is-true paths)
          (is (every (lambda (tr)
                       (typep (graph-db::end-vertex tr) 'een-thing))
                     paths)))))))

(test the-adjacency-functors-take-and-bind-an-edge-end
  (een-both-caches
    (with-een-graph (g)
      (destructuring-bind (a b e) (%een-base)
        (declare (ignore b))
        (let ((n (%een-note (lookup-vertex a) (lookup-edge e))))
          (with-pfp-params (:a (lookup-vertex a) :e (lookup-edge e))
            ;; The far end of an edge out of A is the edge E.
            (is (equal (list (string-id e))
                       (%een-sids
                        (select-flat (?x) (param ?a :a)
                          (outgoing-edges ?a een-notes ?n ?x)))))
            (is (equal (list (string-id e))
                       (%een-sids (select-flat (?x) (param ?a :a)
                                    (een-notes ?a ?x)))))
            ;; An edge as the bound end.
            (is (equal (list (string-id n))
                       (%een-sids (select-flat (?n) (param ?e :e)
                                    (incoming-edges ?e ?n)))))
            (is (equal (list (string-id a))
                       (%een-sids
                        (select-flat (?x) (param ?e :e)
                          (incoming-edges ?e een-notes ?n ?x)))))
            (is (equal (list (string-id a))
                       (%een-sids (select-flat (?x) (param ?e :e)
                                    (een-notes ?x ?e)))))
            (is (equal (list (string-id n))
                       (%een-sids
                        (select-flat (?n) (param ?a :a) (param ?e :e)
                          (outgoing-edges ?a een-notes ?n ?e)))))
            ;; Both ends unbound: every edge of the type, each end bound.
            (is (equal (list (list (string-id a) (string-id e)))
                       (mapcar (lambda (row) (mapcar #'string-id row))
                               (select () (?x ?y)
                                 (een-notes ?x ?y)))))))))))

(test k-hop-stays-on-vertices
  (een-both-caches
    (with-een-graph (g)
      (destructuring-bind (a b e) (%een-base)
        (declare (ignore b))
        (let ((c (with-transaction ()
                   (id (make-een-thing :een-name "c")))))
          ;; From A: one NOTES to an edge, one to the vertex C.
          (%een-note (lookup-vertex a) (lookup-edge e))
          (%een-note (lookup-vertex a) (lookup-vertex c))
          (with-pfp-params (:a (lookup-vertex a))
            (is (equal (list (string-id c))
                       (%een-sids (select-flat (?x) (param ?a :a)
                                    (k-hop ?a 1 ?x een-notes)))))
            (is (null (select-flat (?x) (param ?a :a)
                        (k-hop ?a 2 ?x een-notes))))))))))

(test retract-binds-an-edge-end
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b))
      (let ((n (%een-note (lookup-vertex a) (lookup-edge e))))
        (with-pfp-params (:a (lookup-vertex a))
          (with-transaction ()
            (is (equal (list (string-id e))
                       (%een-sids
                        (let ((graph-db::*allowed-effects* t))
                          (select-flat (?x) (param ?a :a)
                            (retract een-notes ?a ?x))))))))
        (is-true (deleted-p (lookup-edge n)))))))

;;; Task 5: the same after a reopen, a snapshot and replay, and on the
;;; memory backend

(defun %een-tower ()
  "The base, a NOTES at its JOINS and a NOTES at that NOTES.
=> (A E N N2) ids."
  (destructuring-bind (a b e) (%een-base)
    (declare (ignore b))
    (let* ((n (%een-note (lookup-vertex a) (lookup-edge e)))
           (n2 (%een-note (lookup-edge n) (lookup-edge e))))
      (list a e n n2))))

(defun %een-check-tower (g a e n n2)
  (is (typep (lookup-vertex a :graph g) 'een-thing))
  (is-true (graph-db::active-edge-p (lookup-edge n2 :graph g) :graph g))
  (is (graph-db::id-equal n (from (lookup-edge n2 :graph g))))
  (is (graph-db::id-equal e (to (lookup-edge n2 :graph g))))
  (is (= 3 (graph-db:node-rank (lookup-edge n2 :graph g) :graph g)))
  (is (equal (%een-sids (list (lookup-edge n :graph g)
                              (lookup-edge n2 :graph g)))
             (%een-sids (incoming-edges (lookup-edge e :graph g)
                                        :graph g))))
  (is (= 2 (length (%een-scan g)))))

(test an-edge-to-an-edge-survives-a-reopen
  (with-temp-directory (dir)
    (let ((g (make-graph *een-graph-name* (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (destructuring-bind (a e n n2)
               (let ((*graph* g)) (%een-tower))
             (close-graph g :snapshot-p nil)
             (setf g (open-graph *een-graph-name* (namestring dir)
                                 :buffer-pool-size 1000))
             (let ((*graph* g))
               (%een-check-tower g a e n n2)))
        (ignore-errors (close-graph g :snapshot-p nil))
        (collect-garbage)))))

(test an-edge-to-an-edge-survives-snapshot-and-replay
  (with-temp-directory (dir1)
    (with-temp-directory (dir2)
      (let ((ids nil))
        (let ((g (make-graph *een-graph-name* (namestring dir1)
                             :buffer-pool-size 1000)))
          (let ((*graph* g))
            (setf ids (%een-tower))
            ;; Two things and three edges.
            (is (= 5 (graph-db:snapshot g))))
          (close-graph g :snapshot-p nil))
        (let ((g2 (make-graph *een-graph-name* (namestring dir2)
                              :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (graph-db:replay g2 (merge-pathnames "txn-log/" dir1)
                                  :graph-db/test)
                 (apply #'%een-check-tower g2 ids)
                 ;; The replayed ids may carry the first store's tag:
                 ;; an end that is an edge is still this store's own,
                 ;; and its deletion still hides what ends at it.
                 (destructuring-bind (a e n n2) ids
                   (declare (ignore a n n2))
                   (with-transaction ()
                     (mark-deleted (lookup-edge e :graph g2)))
                   (is (null (%een-scan g2)))
                   (graph-db::compact-edges g2)
                   (is (null (%een-scan g2 :include-deleted-p t)))))
            (ignore-errors (close-graph g2 :snapshot-p nil))
            (collect-garbage)))))))

(test an-edge-to-an-edge-on-the-memory-backend
  (with-temp-directory (dir)
    (let ((g (graph-db::make-memory-graph *een-graph-name*
                                          (namestring dir))))
      (unwind-protect
           (let ((*graph* g))
             (destructuring-bind (a e n n2) (%een-tower)
               (%een-check-tower g a e n n2)
               (with-transaction () (mark-deleted (lookup-edge e)))
               (is (null (%een-scan g)))
               (is (null (outgoing-edges (lookup-vertex a) :graph g)))))
        (ignore-errors (close-graph g :snapshot-p nil))
        (collect-garbage)))))

;;; The whole-table scan and its own table's lock

#+sbcl
(test an-untyped-scan-does-not-wait-on-its-own-table-lock
  "The untyped scan holds the edge table's split lock for reading, and
the liveness of an end that is an edge reads that table.  With a
split queued between the two, a second acquire would never return."
  (let ((graph-db::*cache-enabled* nil))
    (with-een-graph (g)
      (destructuring-bind (a b e) (%een-base)
        (declare (ignore b))
        (dotimes (i 40)
          (%een-note (lookup-vertex a) (lookup-edge e)))
        (let ((lock (graph-db::%lhash-split-lock
                     (graph-db::edge-table g)))
              (writer nil)
              (seen 0))
          (unwind-protect
               (handler-case
                   (sb-ext:with-timeout 30
                     (map-edges
                      (lambda (edge)
                        (declare (ignore edge))
                        (incf seen)
                        ;; Queue a writer, as a split does, and wait
                        ;; until it waits for this reader to leave.
                        (unless writer
                          (setf writer
                                (bt:make-thread
                                 (lambda ()
                                   (graph-db::with-write-lock (lock)
                                     nil))
                                 :name "een split"))
                          (loop until (graph-db::lock-writer lock)
                                do (sleep 0.01))))
                      g)
                     (is (= 41 seen)))
                 (sb-ext:timeout ()
                   (fail "the scan waited on its own table's lock")))
            (when writer (bt:join-thread writer))))))))

(test an-end-edge-whose-id-carries-another-stores-tag
  "A store holds ids minted elsewhere (a replay into a store of another
name, a restore across systems).  One that is this store's own edge is
found here, so deleting it hides what ends at it."
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore e))
      (let* ((own (graph-db::store-id g))
             (foreign (graph-db::gen-edge-id (if (< own 4000)
                                                 (1+ own)
                                                 (1- own)))))
        (with-transaction ()
          (make-een-joins :id foreign :from a :to b))
        (let ((n (%een-note (lookup-vertex a) foreign)))
          (is-true (%een-has n (%een-scan g)))
          (is (= 2 (graph-db:node-rank (lookup-edge n) :graph g)))
          (with-transaction () (mark-deleted (lookup-edge foreign)))
          (is-false (%een-has n (%een-scan g)))
          (graph-db::compact-edges g)
          (is-false (%een-has n (%een-scan g :include-deleted-p t))))))))

;;; More ways in: the open transaction, a past epoch, another store,
;;; trusted tags, a migration

(test an-end-deleted-in-the-open-transaction-hides-at-once
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b))
      (let ((n (%een-note (lookup-vertex a) (lookup-edge e))))
        (with-transaction ()
          (is-true (%een-has n (%een-scan g)))
          (mark-deleted (lookup-edge e))
          (is-false (%een-has n (%een-scan g)))
          (is-false (%een-has n (outgoing-edges (lookup-vertex a)
                                                :graph g))))))))

(test an-edge-to-an-edge-is-read-as-of-a-past-epoch
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b))
      (let* ((before (graph-db::latest-epoch g))
             (n (%een-note (lookup-vertex a) (lookup-edge e)))
             (after (graph-db::latest-epoch g)))
        (is (null (%een-scan g :as-of before)))
        (is-true (%een-has n (%een-scan g :as-of after)))
        (is-true (%een-has n (%een-scan g :vertex (lookup-edge e)
                                          :direction :in
                                          :as-of after)))))))

(test an-edge-that-ends-at-an-edge-of-another-store
  (with-temp-directory (dir)
    (with-temp-directory (far-dir)
      (let ((g (make-graph *een-graph-name* (namestring dir)
                           :buffer-pool-size 1000))
            (far (make-graph *een-far-name* (namestring far-dir)
                             :buffer-pool-size 1000)))
        (unwind-protect
             (let* ((fe (let ((*graph* far))
                          (with-transaction ()
                            (id (make-een-far-joins
                                 :from (make-een-far-thing :een-name "x")
                                 :to (make-een-far-thing
                                      :een-name "y"))))))
                    (*graph* g)
                    (a (with-transaction ()
                         (id (make-een-thing :een-name "a"))))
                    (n (%een-note (lookup-vertex a) fe)))
               (is-true (%een-has n (%een-scan g)))
               (let ((*graph* far))
                 (with-transaction ()
                   (mark-deleted (lookup-edge fe :graph far))))
               (is-false (%een-has n (%een-scan g))))
          (ignore-errors (close-graph g :snapshot-p nil))
          (ignore-errors (close-graph far :snapshot-p nil))
          (collect-garbage))))))

(test compact-edges-trusting-tags-collects-a-chain
  "An end whose tag no store has counts as live until tags are
trusted; a chain at it may then take a second pass."
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b e))
      (let* ((n1 (%een-note (lookup-vertex a)
                            (graph-db::gen-vertex-id 4000)))
             (n2 (%een-note (lookup-vertex a) (lookup-edge n1))))
        (graph-db::compact-edges g)
        (is-true (%een-has n2 (%een-scan g)))
        (graph-db::compact-edges g :policy :trust-tags)
        (is-false (%een-has n1 (%een-scan g :include-deleted-p t)))
        (graph-db::compact-edges g :policy :trust-tags)
        (is-false (%een-has n2 (%een-scan g :include-deleted-p t)))))))

(test an-edge-to-an-edge-survives-a-migration
  (with-temp-directory (root)
    (let ((old-dir (namestring (merge-pathnames "een-old/" root)))
          (new-dir (namestring (merge-pathnames "een-new/" root)))
          (ids nil))
      (let ((g (make-graph *een-graph-name* old-dir
                           :buffer-pool-size 1000)))
        (let ((*graph* g)) (setf ids (%een-tower)))
        (close-graph g :snapshot-p nil))
      (let ((g (graph-db::migrate-graph
                *een-graph-name* old-dir new-dir
                :package :graph-db/test
                :snapshot-file (namestring
                                (merge-pathnames "een.snapshot" root)))))
        (unwind-protect
             (let ((*graph* g)) (apply #'%een-check-tower g ids))
          (ignore-errors (close-graph g :snapshot-p nil))
          (collect-garbage))))))

;;; What the coverage of the changed lines listed

(test an-edge-about-an-edge-whose-near-end-is-gone-is-hidden
  "The end edge's FROM, where the other test deletes its TO."
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b))
      (let* ((c (with-transaction ()
                  (id (make-een-thing :een-name "c"))))
             (n (%een-note (lookup-vertex c) (lookup-edge e))))
        (is-true (%een-has n (%een-scan g)))
        (with-transaction () (mark-deleted (lookup-vertex a)))
        (is-false (%een-has n (%een-scan g)))))))

(test node-rank-reads-the-nodes-own-store
  (with-een-graph (g)
    (destructuring-bind (a b e) (%een-base)
      (declare (ignore b))
      (let ((n (%een-note (lookup-vertex a) (lookup-edge e))))
        (let ((*graph* nil))
          (is (= 2 (graph-db:node-rank (lookup-edge n :graph g)))))))))

(test the-adjacency-reads-refuse-what-is-no-node
  (with-een-graph (g)
    (dolist (read (list #'outgoing-edges #'incoming-edges))
      (let ((c (handler-case (funcall read 42 :graph g)
                 (graph-db:query-precondition-error (c) c))))
        (is (typep c 'graph-db:query-precondition-error))
        (is (search "a vertex or an edge" (princ-to-string c)))))))
