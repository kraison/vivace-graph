;;;; Edge counting and walk tests over real HTTP (GH #553, design 5.2, 5.4).

(in-package #:graph-db/gui-test)

(in-suite gui-suite)

(test node-counts-edges-by-kind
  "Alice has 2 out gui-visited edges; Paris has 2 in gui-visited edges."
  (with-gui-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (gui-request (node-path (getf *fixture* :alice)))
        (is (= 200 status))
        (is (= 2 (jref json :out-edge-count)))
        (is (= 0 (jref json :in-edge-count)))
        (let ((edges (jref json :edges)))
          (is (= 1 (length edges)))
          (let ((entry (first edges)))
            (is (string= "out" (jref entry :direction)))
            (is (string= "gui-visited" (jref entry :type)))
            (is (= 2 (jref entry :count))))))
      (multiple-value-bind (json status)
          (gui-request (node-path (getf *fixture* :paris)))
        (is (= 200 status))
        (is (= 0 (jref json :out-edge-count)))
        (is (= 2 (jref json :in-edge-count)))
        (let ((edges (jref json :edges)))
          (is (= 1 (length edges)))
          (let ((entry (first edges)))
            (is (string= "in" (jref entry :direction)))
            (is (string= "gui-visited" (jref entry :type)))
            (is (= 2 (jref entry :count)))))))))

(test node-counts-follow-a-delete
  "Deleting Alice's edge to Tokyo updates edges count and outEdgeCount to 1."
  (with-gui-fixture ()
    (let* ((graph (getf *fixture* :graph))
           (*graph* graph)
           (alice (getf *fixture* :alice))
           (tokyo (getf *fixture* :tokyo))
           (edge (find-if (lambda (e)
                            (equalp (id tokyo) (graph-db::to e)))
                          (outgoing-edges alice :graph graph))))
      (is-true edge)
      (with-transaction ()
        (mark-deleted (lookup-edge (id edge))))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request (node-path alice))
          (is (= 200 status))
          (is (= 1 (jref json :out-edge-count)))
          (let ((edges (jref json :edges)))
            (is (= 1 (length edges)))
            (is (= 1 (jref (first edges) :count)))))))))

(test node-has-a-name
  "Alice's node carries name Alice, and ?names=gui-person:age overrides it."
  (with-gui-fixture ()
    (with-gui-server ()
      (multiple-value-bind (json status)
          (gui-request (node-path (getf *fixture* :alice)))
        (is (= 200 status))
        (is (string= "Alice" (jref json :name))))
      (multiple-value-bind (json status)
          (gui-request (format nil "~A?names=gui-person:age"
                               (node-path (getf *fixture* :alice))))
        (is (= 200 status))
        (is (string= "34" (jref json :name)))))))

(test edge-ends-are-briefs
  "An edge carries fromNode and toNode briefs while keeping from and to ids."
  (with-gui-fixture ()
    (let* ((graph (getf *fixture* :graph))
           (alice (getf *fixture* :alice))
           (paris (getf *fixture* :paris))
           (edge (find-if (lambda (e)
                            (equalp (id paris) (graph-db::to e)))
                          (outgoing-edges alice :graph graph))))
      (is-true edge)
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request (node-path edge))
          (is (= 200 status))
          (is (string= (string-id alice) (jref json :from)))
          (is (string= (string-id paris) (jref json :to)))
          (let ((from-node (jref json :from-node))
                (to-node (jref json :to-node)))
            (is-true from-node)
            (is-true to-node)
            (is (string= (string-id alice) (jref from-node :id)))
            (is (string= "gui-person" (jref from-node :type)))
            (is (string= "Alice" (jref from-node :name)))
            (is (string= (string-id paris) (jref to-node :id)))
            (is (string= "gui-city" (jref to-node :type)))
            (is (string= "Paris" (jref to-node :name)))))))))

(test neighborhood-says-its-total
  "Alice's neighborhood reports total 2; limit=1 truncates, default does not."
  (with-gui-fixture ()
    (let ((alice (getf *fixture* :alice)))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request (format nil "~A?limit=1"
                                 (node-path alice "neighborhood")))
          (is (= 200 status))
          (is (= 1 (length (jref json :edges))))
          (is-true (jref json :truncated))
          (is (= 2 (jref json :total))))
        (multiple-value-bind (json status)
            (gui-request (node-path alice "neighborhood"))
          (is (= 200 status))
          (is (= 2 (length (jref json :edges))))
          (is-false (jref json :truncated))
          (is (= 2 (jref json :total))))))))

(defun make-hub-fixture (graph &optional (count 45))
  "Create a gui-city Hub and COUNT gui-person nodes with gui-visited
edges to Hub.  Returns (VALUES HUB PEOPLE EDGES)."
  (let ((*graph* graph)
        hub
        (people '())
        (edges '()))
    (with-transaction ()
      (setf hub (make-gui-city :name "Hub" :country "Test"))
      (dotimes (i count)
        (let* ((person (make-gui-person
                        :name (format nil "V~2,'0D" i)
                        :age (+ 20 i)))
               (edge (make-gui-visited :from person :to hub :year 2024)))
          (push person people)
          (push edge edges))))
    (values hub (nreverse people) (nreverse edges))))

(test neighbors-page-by-page
  "Neighbors pages through 45 incoming gui-visited edges, 20 per page."
  (with-gui-fixture ()
    (multiple-value-bind (hub people)
        (make-hub-fixture (getf *fixture* :graph))
      (declare (ignore people))
      (with-gui-server ()
        (let ((hub-id (string-id hub))
              (seen-people (make-hash-table :test 'equal))
              (after nil)
              (pages 0))
          (loop
            (incf pages)
            (let ((path (format nil
                                (concatenate 'string
                                             "~A?type=gui-visited&direction=in"
                                             "~@[&after=~A~]")
                                (node-path hub "neighbors") after)))
              (multiple-value-bind (json status)
                  (gui-request path)
                (is (= 200 status))
                (is-false (assoc :count json))
                (let ((nodes (jref json :nodes))
                      (edges (jref json :edges)))
                  (if (< pages 3)
                      (progn
                        (is (= 20 (length nodes)))
                        (is (= 20 (length edges)))
                        (is-true (jref json :next)))
                      (progn
                        (is (= 5 (length nodes)))
                        (is (= 5 (length edges)))
                        (is-false (jref json :next))))
                  (dolist (n nodes)
                    (setf (gethash (jref n :id) seen-people) t))
                  (dolist (e edges)
                    (is (string= hub-id (jref e :to)))
                    (is-true (gethash (jref e :from) seen-people))))
                (setf after (jref json :next))
                (unless after (return)))))
          (is (= 3 pages))
          (is (= 45 (hash-table-count seen-people))))))))

(test neighbors-other-direction-is-empty
  "Hub has no outgoing gui-visited edges: empty nodes, count 0, no next."
  (with-gui-fixture ()
    (multiple-value-bind (hub)
        (make-hub-fixture (getf *fixture* :graph))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request (format nil "~A?type=gui-visited&direction=out"
                                 (node-path hub "neighbors")))
          (is (= 200 status))
          (is (null (jref json :nodes)))
          (is (null (jref json :edges)))
          (is-false (jref json :next)))))))

(test neighbors-names-and-more
  "Neighbors honors ?names= and includes more on each node brief."
  (with-gui-fixture ()
    (multiple-value-bind (hub)
        (make-hub-fixture (getf *fixture* :graph))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request
             (format nil "~A?type=gui-visited&direction=in&names=gui-person:age"
                     (node-path hub "neighbors")))
          (is (= 200 status))
          (let ((row (first (jref json :nodes))))
            (is-true row)
            (is-true (every #'digit-char-p (jref row :name)))
            (is-true (jref row :more))))))))

(test neighbors-skip-a-deleted-edge
  "Deleting one edge reduces neighbors count to 44 and skips it."
  (with-gui-fixture ()
    (let ((graph (getf *fixture* :graph)))
      (multiple-value-bind (hub people edges)
          (make-hub-fixture graph)
        (declare (ignore people))
        (let ((*graph* graph))
          (with-transaction ()
            (mark-deleted (lookup-edge (id (first edges))))))
        (with-gui-server ()
          (let ((seen 0)
                (after nil))
            (loop
              (let ((path (format nil
                                  (concatenate
                                   'string
                                   "~A?type=gui-visited&direction=in"
                                   "~@[&after=~A~]")
                                  (node-path hub "neighbors") after)))
                (multiple-value-bind (json status)
                    (gui-request path)
                  (is (= 200 status))
                  (incf seen (length (jref json :edges)))
                  (setf after (jref json :next))
                  (unless after (return)))))
            (is (= 44 seen))))))))

(test neighbors-error-contract
  "Neighbors enforces 400/404 error contract for ids, types, direction, after."
  (with-gui-fixture ()
    (let* ((graph (getf *fixture* :graph))
           (alice (getf *fixture* :alice))
           (edge (first (outgoing-edges alice :graph graph))))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request
             (format nil
                     (concatenate 'string
                                  "/api/graphs/~A/neighbors/not-an-id"
                                  "?type=gui-visited&direction=in")
                     "gui-test-graph"))
          (is (= 400 status))
          (is (string= "malformed-id" (jref json :error))))
        (multiple-value-bind (json status)
            (gui-request
             (format nil
                     "/api/graphs/~A/neighbors/~A?type=gui-visited&direction=in"
                     "gui-test-graph"
                     "00000000000000000000000000000000"))
          (is (= 404 status))
          (is (string= "unknown-node" (jref json :error))))
        (multiple-value-bind (json status)
            (gui-request (format nil "~A?type=gui-visited&direction=in"
                                 (node-path edge "neighbors")))
          (is (= 404 status))
          (is (string= "unknown-node" (jref json :error))))
        (multiple-value-bind (json status)
            (gui-request (format nil "~A?direction=in"
                                 (node-path alice "neighbors")))
          (is (= 400 status))
          (is (string= "missing-type" (jref json :error))))
        (multiple-value-bind (json status)
            (gui-request (format nil "~A?type=gui-person&direction=in"
                                 (node-path alice "neighbors")))
          (is (= 404 status))
          (is (string= "unknown-type" (jref json :error))))
        (multiple-value-bind (json status)
            (gui-request (format nil "~A?type=gui-visited&direction=sideways"
                                 (node-path alice "neighbors")))
          (is (= 400 status))
          (is (string= "bad-direction" (jref json :error))))
        (multiple-value-bind (json status)
            (gui-request
             (format nil "~A?type=gui-visited&direction=out&after=bogus"
                     (node-path alice "neighbors")))
          (is (= 400 status))
          (is (string= "malformed-after" (jref json :error))))))))

(test neighbors-limit-is-capped
  "Neighbors caps limit=500 to 100 and returns next."
  (with-gui-fixture ()
    (multiple-value-bind (hub)
        (make-hub-fixture (getf *fixture* :graph) 120)
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request
             (format nil "~A?type=gui-visited&direction=in&limit=500"
                     (node-path hub "neighbors")))
          (is (= 200 status))
          (is (= 100 (length (jref json :nodes))))
          (is (= 100 (length (jref json :edges))))
          (is-true (jref json :next)))))))

(test briefs-in-the-order-asked
  "Briefs returns nodes in the exact order requested."
  (with-gui-fixture ()
    (let ((alice (getf *fixture* :alice))
          (bob (getf *fixture* :bob))
          (paris (getf *fixture* :paris)))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request
             (format nil "/api/graphs/~A/briefs?ids=~A,~A,~A"
                     "gui-test-graph"
                     (string-id bob) (string-id paris) (string-id alice)))
          (is (= 200 status))
          (let ((nodes (jref json :nodes)))
            (is (= 3 (length nodes)))
            (is (string= "Bob" (jref (first nodes) :name)))
            (is (string= "Paris" (jref (second nodes) :name)))
            (is (string= "Alice" (jref (third nodes) :name)))))))))

(test briefs-leave-out-what-is-not-a-vertex
  "Briefs omits edge ids and unknown ids without error."
  (with-gui-fixture ()
    (let* ((graph (getf *fixture* :graph))
           (alice (getf *fixture* :alice))
           (edge (first (outgoing-edges alice :graph graph))))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request
             (format nil "/api/graphs/~A/briefs?ids=~A,~A,~A"
                     "gui-test-graph"
                     (string-id edge)
                     "00000000000000000000000000000000"
                     (string-id alice)))
          (is (= 200 status))
          (let ((nodes (jref json :nodes)))
            (is (= 1 (length nodes)))
            (is (string= (string-id alice) (jref (first nodes) :id)))))))))

(test briefs-error-contract
  "Briefs returns 400 for missing-ids, malformed-id, and too-many-ids."
  (with-gui-fixture ()
    (let ((alice (getf *fixture* :alice)))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request (format nil "/api/graphs/~A/briefs"
                                 "gui-test-graph"))
          (is (= 400 status))
          (is (string= "missing-ids" (jref json :error))))
        (multiple-value-bind (json status)
            (gui-request (format nil "/api/graphs/~A/briefs?ids=bad"
                                 "gui-test-graph"))
          (is (= 400 status))
          (is (string= "malformed-id" (jref json :error))))
        (let ((ids (format nil "~{~A~^,~}"
                           (loop repeat 101 collect (string-id alice)))))
          (multiple-value-bind (json status)
              (gui-request (format nil "/api/graphs/~A/briefs?ids=~A"
                                   "gui-test-graph" ids))
            (is (= 400 status))
            (is (string= "too-many-ids" (jref json :error)))))))))

(test new-routes-pass-the-read-only-rail
  "Both neighbors and briefs answer 200 on a read-only server."
  (with-gui-fixture ()
    (let ((alice (getf *fixture* :alice)))
      (with-gui-server (:read-only t)
        (multiple-value-bind (json status)
            (gui-request (format nil "~A?type=gui-visited&direction=out"
                                 (node-path alice "neighbors")))
          (declare (ignore json))
          (is (= 200 status)))
        (multiple-value-bind (json status)
            (gui-request (format nil "/api/graphs/~A/briefs?ids=~A"
                                 "gui-test-graph" (string-id alice)))
          (declare (ignore json))
          (is (= 200 status)))))))

(def-edge gui-cites ()
  ()
  :gui-find-graph)

(def-edge gui-quotes (gui-cites)
  ()
  :gui-find-graph)

(test neighbors-page-ends-between-edge-types
  "A page ending at one edge type's list resumes at the next subtype."
  (with-find-fixture ()
    (let* ((graph (getf *fixture* :graph))
           (*graph* graph)
           hub
           (targets '()))
      (with-transaction ()
        (setf hub (make-gui-doc :title "Hub"))
        (dotimes (i 20)
          (let ((doc (make-gui-doc :title (format nil "C~2,'0D" i))))
            (push doc targets)
            (make-gui-cites :from hub :to doc)))
        (let ((qdoc (make-gui-doc :title "Q00")))
          (push qdoc targets)
          (make-gui-quotes :from hub :to qdoc)))
      (with-gui-server ()
        (let ((seen (make-hash-table :test 'equal))
              (base (format nil "/api/graphs/~A/neighbors/~A"
                            "gui-find-graph" (string-id hub))))
          (multiple-value-bind (json status)
              (gui-request
               (format nil "~A?type=gui-cites&direction=out&limit=20" base))
            (is (= 200 status))
            (is (= 20 (length (jref json :nodes))))
            (is (= 20 (length (jref json :edges))))
            (is-true (jref json :next))
            (dolist (n (jref json :nodes))
              (setf (gethash (jref n :id) seen) t))
            (multiple-value-bind (json2 status2)
                (gui-request
                 (format nil "~A?type=gui-cites&direction=out&limit=20&after=~A"
                         base (jref json :next)))
              (is (= 200 status2))
              (is (= 1 (length (jref json2 :nodes))))
              (is (= 1 (length (jref json2 :edges))))
              (is-false (jref json2 :next))
              (dolist (n (jref json2 :nodes))
                (setf (gethash (jref n :id) seen) t))))
          (is (= 21 (hash-table-count seen))))))))

(test neighbors-skip-an-edge-to-a-deleted-vertex
  "Neighbors omits an edge whose far vertex is soft-deleted."
  (with-gui-fixture ()
    (let* ((graph (getf *fixture* :graph))
           (*graph* graph)
           (alice (getf *fixture* :alice))
           (tokyo (getf *fixture* :tokyo)))
      (with-transaction ()
        (mark-deleted (lookup-vertex (id tokyo))))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request
             (format nil "~A?type=gui-visited&direction=out"
                     (node-path alice "neighbors")))
          (is (= 200 status))
          (is (= 1 (length (jref json :nodes))))
          (is (= 1 (length (jref json :edges))))
          (is (string= "Paris" (jref (first (jref json :nodes)) :name))))))))

(test briefs-leave-out-a-deleted-vertex
  "Briefs omits a soft-deleted vertex."
  (with-gui-fixture ()
    (let* ((graph (getf *fixture* :graph))
           (*graph* graph)
           (alice (getf *fixture* :alice))
           (bob (getf *fixture* :bob)))
      (with-transaction ()
        (mark-deleted (lookup-vertex (id bob))))
      (with-gui-server ()
        (multiple-value-bind (json status)
            (gui-request
             (format nil "/api/graphs/~A/briefs?ids=~A,~A"
                     "gui-test-graph" (string-id bob) (string-id alice)))
          (is (= 200 status))
          (let ((nodes (jref json :nodes)))
            (is (= 1 (length nodes)))
            (is (string= (string-id alice) (jref (first nodes) :id)))))))))
