;;;; Same-store source-node lookup (GH #647).

(in-package #:graph-db/spacetime-test)

(in-suite spacetime-suite)

(eval-when (:load-toplevel :execute)
  (setf (gethash :graph-db-sn-other graph-db::*schema-node-metadata*) nil))

(def-source sn-other-thing :graph-db-sn-other
    ((thing-id :initarg :thing-id :accessor sn-other-thing-id))
  :identity     (:namespace :sn-other-ns :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "SN fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(test sn-found-by-key
  "A committed source is returned by namespace and key."
  (with-ee-graph (g)
    (let ((node (with-transaction () (ee-thing "k-1"))))
      (is-true (same-node-p node (source-node g :ee-things "k-1"))))))

(test sn-none
  "Missing key returns NIL without signalling."
  (with-ee-graph (g)
    (is (null (source-node g :ee-things "no-such-key")))))

(test sn-unregistered-namespace
  "Unregistered namespace or one absent from GRAPH's schema returns NIL."
  (with-ee-graph (g)
    (is (null (source-node g :sn-no-such-ns "k-1")))
    ;; :CLAIMS-TEST / other graph's source not in *EE-GRAPH-NAME* schema.
    (let ((other-ns (find-symbol "CLAIM-SUBJECT-NAMESPACE"
                                 '#:graph-db.spacetime)))
      (declare (ignore other-ns))
      (with-temp-directory (dir)
        (let ((g2 (make-graph :graph-db-sn-other (namestring dir)
                              :buffer-pool-size 1000)))
          (unwind-protect
               (is (null (source-node g2 :ee-things "k-1")))
            (ignore-errors (close-graph g2))
            (collect-garbage)))))))

(test sn-created-in-the-same-transaction
  "A source created earlier in the open transaction is visible."
  (with-ee-graph (g)
    (with-transaction ()
      (let ((node (ee-thing "k-tx")))
        (is-true (same-node-p node (source-node g :ee-things "k-tx")))))))

(test sn-deleted
  "Deleted sources (committed or in the same transaction) return NIL."
  (with-ee-graph (g)
    (let ((n1 (with-transaction () (ee-thing "k-del-1")))
          (n2 (with-transaction () (ee-thing "k-del-2"))))
      (with-transaction () (graph-db:mark-deleted n1))
      (is (null (source-node g :ee-things "k-del-1")))
      (with-transaction ()
        (graph-db:mark-deleted n2)
        (is (null (source-node g :ee-things "k-del-2")))))))

(test sn-ambiguous
  "Two sources of one namespace with the same key return NIL, :AMBIGUOUS."
  (with-ee-graph (g)
    (with-transaction ()
      (ee-thing "k-dup")
      (make-ee-twin :twin-id "k-dup"))
    (multiple-value-bind (node status)
        (source-node g :ee-things "k-dup")
      (is (null node))
      (is (eq :ambiguous status)))))

(test sn-another-store
  "Records or open-tx creates in another store do not answer for GRAPH."
  (with-temp-directory (dir)
    (let ((g1 (make-graph :graph-db-sn-other (namestring dir)
                          :buffer-pool-size 1000)))
      (unwind-protect
           (with-ee-graph (g2)
             (let ((graph-db:*graph* g2))
               (with-transaction ()
                 (ee-thing "k-other")
                 (is (null (source-node g1 :ee-things "k-other")))))
             (is (null (source-node g1 :ee-things "k-other"))))
        (ignore-errors (close-graph g1))
        (collect-garbage)))))

(test sn-outside-and-inside-a-transaction
  "Outside and inside a transaction return the same committed node."
  (with-ee-graph (g)
    (let ((node (with-transaction () (ee-thing "k-same"))))
      (let ((outside (source-node g :ee-things "k-same"))
            (inside (with-transaction ()
                      (source-node g :ee-things "k-same"))))
        (is-true (same-node-p node outside))
        (is-true (same-node-p outside inside))))))

(test sn-memory-backend
  "SOURCE-NODE works on a memory graph."
  (with-temp-directory (dir)
    (let ((g (graph-db::make-memory-graph *ee-graph-name* (namestring dir))))
      (unwind-protect
           (let ((graph-db:*graph* g))
             (let ((node (with-transaction () (ee-thing "k-mem"))))
               (is-true (same-node-p node
                                     (source-node g :ee-things "k-mem")))))
        (ignore-errors (close-graph g))))))
