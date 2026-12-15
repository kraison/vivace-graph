;;;; The paths of primitive-node.lisp no suite took (GH #604): each flag
;;;; bit of a node head in each reader, node identity with the cache off,
;;;; a lookup that finds nothing, and the slot funnels' other arms.

(in-package #:graph-db/test)

(def-suite primitive-node-paths-suite
  :description "Node heads, node identity and the slot funnels."
  :in graph-db-suite)

(in-suite primitive-node-paths-suite)

;; Its own graph name, so this file needs no other's schema; cleared
;; first so a reload registers the type once (type-id-width-tests).
(eval-when (:load-toplevel :execute)
  (setf (gethash :pnp-graph *schema-node-metadata*) nil))

(def-vertex pnp-thing ()
  ((name :type string)
   (age)
   (scratch :ephemeral t))
  :pnp-graph)

(defmacro with-pnp-graph ((g) &body body)
  "A fresh on-disk graph of PNP-THING, bound to G and *GRAPH*."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (make-graph :pnp-graph (namestring ,dir)
                             :buffer-pool-size 1000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

;;; --- The node head's flags ----------------------------------------------

(defparameter *pnp-flag-slots*
  '(graph-db::deleted-p graph-db::written-p graph-db::heap-written-p
    graph-db::type-idx-written-p graph-db::views-written-p
    graph-db::ve-written-p graph-db::vev-written-p)
  "The node slots behind the head's flag bits, bit 0 first.")

(defmacro with-pnp-mmap ((mf) &body body)
  "MF, a small mapped file of zeros in a scratch directory."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,mf (graph-db::mmap-file
                   (namestring (merge-pathnames "head.dat" ,dir))
                   :size 128)))
         (unwind-protect (progn ,@body)
           (graph-db::munmap-file ,mf))))))

(defun %pnp-flags (reader mf)
  "The seven flags READER reads from the head at offset 0 of MF."
  (subseq (multiple-value-list (funcall reader mf 0)) 0 7))

(defun %pnp-only (bit)
  "Seven flags with BIT's alone true."
  (loop for i below 7 collect (= i bit)))

(test a-node-head-carries-each-flag
  "Each of a node's seven flags sets its own bit of the head, and the
head reader gives it back alone.  The layout is a frozen wire contract
(CLAUDE.md, \"Engine traps\"), so every bit is tested."
  (with-pnp-mmap (mf)
    (loop for slot in *pnp-flag-slots*
          for bit from 0
          do (let ((n (make-instance 'graph-db::vertex)))
               (setf (slot-value n slot) t)
               (graph-db::serialize-node-head mf n 0)
               (is (= (ash 1 bit) (graph-db::get-byte mf 0)) "~A" slot)
               (is (equal (%pnp-only bit)
                          (%pnp-flags 'graph-db::deserialize-node-head mf))
                   "~A" slot)))))

(test the-older-head-readers-read-each-flag
  "MIGRATE-GRAPH's readers of the v2 and v1 head layouts read each flag
bit alone, as today's reader does."
  (with-pnp-mmap (mf)
    (dotimes (bit 7)
      (graph-db::set-byte mf 0 (ash 1 bit))
      (dolist (reader '(graph-db::deserialize-node-head-v2
                        graph-db::deserialize-node-head-v1))
        (is (equal (%pnp-only bit) (%pnp-flags reader mf))
            "~A, bit ~D" reader bit)))))

;;; --- Node identity ------------------------------------------------------

(test node-equal-holds-between-two-lookups-of-one-node
  "With the cache off two lookups of a node are two objects, and
NODE-EQUAL holds between them.  It fails between two nodes, and on
anything that is not a node."
  (with-pnp-graph (g)
    (let ((a (id (with-transaction () (make-pnp-thing :name "a"))))
          (b (id (with-transaction () (make-pnp-thing :name "b")))))
      (let* ((graph-db::*cache-enabled* nil)
             (a1 (lookup-vertex a))
             (a2 (lookup-vertex a)))
        (is (not (eq a1 a2)) "the cache is off")
        (is-true (graph-db:node-equal a1 a2))
        (is-false (graph-db:node-equal a1 (lookup-vertex b)))
        (is-false (graph-db:node-equal a1 a))
        (is-false (graph-db:node-equal a a1))))))

(test a-node-table-finds-a-node-by-another-lookup
  "An entry a node table holds under one lookup of a node is found
under another, as UNIQUE/1 needs with the cache off.  On ECL the table
is keyed by id (MAKE-NODE-TABLE)."
  (with-pnp-graph (g)
    (let ((id (id (with-transaction () (make-pnp-thing :name "t"))))
          (table (graph-db:make-node-table)))
      (flet ((key (node) #+ecl (id node) #-ecl node))
        (let ((graph-db::*cache-enabled* nil))
          (setf (gethash (key (lookup-vertex id)) table) :seen)
          (is (eq :seen (gethash (key (lookup-vertex id)) table)))
          (is (= 1 (hash-table-count table))))))))

(test ensure-node-bytes-hands-back-a-miss
  "A lookup that finds nothing hands ENSURE-NODE-BYTES its NIL, which
comes back as it went in."
  (with-pnp-graph (g)
    (is (null (graph-db::ensure-node-bytes nil g)))))

;;; --- The slot funnels ---------------------------------------------------

(test node-slot-boundp-takes-a-symbol-or-a-keyword
  "NODE-SLOT-BOUNDP, as NODE-SLOT-VALUE, names a slot by a symbol or a
keyword."
  (with-pnp-graph (g)
    (let ((v (with-transaction () (make-pnp-thing :name "k"))))
      (is-true (graph-db::node-slot-boundp v 'name))
      (is-true (graph-db::node-slot-boundp v :name))
      (is-false (graph-db::node-slot-boundp v 'age))
      (is-false (graph-db::node-slot-boundp v :age)))))

(test slot-makunbound-on-an-ephemeral-slot-unbinds-it
  "An ephemeral slot is a plain CLOS slot: SLOT-MAKUNBOUND unbinds it
and leaves the stored slots alone."
  (with-pnp-graph (g)
    (let ((v (with-transaction () (make-pnp-thing :name "e"))))
      (setf (slot-value v 'scratch) 1)
      (slot-makunbound v 'scratch)
      (is-false (slot-boundp v 'scratch))
      (is (equal "e" (slot-value v 'name))))))

(test slot-makunbound-while-initializing-keeps-the-value
  "While a node is re-initialized (CHANGE-NODE-CLASS binds
*INITIALIZING-NODE*), SLOT-MAKUNBOUND on a stored slot keeps its
value.  ECL's CHANGE-CLASS makes that call (*INITIALIZING-NODE*)."
  (with-pnp-graph (g)
    (let ((v (with-transaction () (make-pnp-thing :name "kept" :age 3))))
      (let ((graph-db::*initializing-node* t))
        (slot-makunbound v 'age))
      (is (eql 3 (slot-value v 'age))))))
