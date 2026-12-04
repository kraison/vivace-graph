;;;; tests/count-rebuild-tests.lisp -- the count rebuild reads each node
;;;; once (GH #538).  Design: docs/superpowers/specs/
;;;; 2026-12-04-count-recount-design.md.

(in-package #:graph-db/test)

(defparameter *cr-graph-name* :graph-db-count-rebuild-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *cr-graph-name* graph-db::*schema-node-metadata*) nil))

(def-vertex cr-item ()
  ((ns  :initarg :ns  :accessor cr-ns)
   (key :initarg :key :accessor cr-key)
   (rel :initarg :rel :accessor cr-rel))
  :graph-db-count-rebuild-test)

;; An owner that is a subclass of an owner: its nodes feed four maps.
(def-vertex cr-link (cr-item)
  ((obj :initarg :obj :accessor cr-obj))
  :graph-db-count-rebuild-test)

;; No declaration: a rebuild has no reason to read one.
(def-vertex cr-other ()
  ((tag :initarg :tag :accessor cr-tag))
  :graph-db-count-rebuild-test)

(def-edge cr-edge ()
  ((kind :initarg :kind :accessor cr-kind))
  :graph-db-count-rebuild-test)

(defun cr-live-p (node)
  (not (equal (cr-rel node) "dead")))

(def-count-index cr-item (ns key) :graph-db-count-rebuild-test
  :name cr-count-ns-key :current-p cr-live-p)
(def-count-index cr-item (rel) :graph-db-count-rebuild-test
  :name cr-count-rel)
(def-count-index cr-link (obj) :graph-db-count-rebuild-test
  :name cr-count-obj :current-p cr-live-p)
(def-count-index cr-edge (kind) :graph-db-count-rebuild-test
  :name cr-count-kind)

(defparameter *cr-declarations*
  '((cr-item (ns key)) (cr-item (rel)) (cr-link (obj)) (cr-edge (kind))))

(def-suite count-rebuild-suite
  :description "The count rebuild: one walk a root, a tally, one write."
  :in graph-db-suite)

(in-suite count-rebuild-suite)

(defmacro with-cr-graph ((g &key (backend :skip-list) memory) &body body)
  "A fresh graph named *CR-GRAPH-NAME*: on disk on BACKEND, or in
memory."
  (let ((dir (gensym)))
    `(with-temp-directory (,dir)
       (let ((,g ,(if memory
                      `(graph-db::make-memory-graph *cr-graph-name*
                                                    (namestring ,dir))
                      `(make-graph *cr-graph-name* (namestring ,dir)
                                   :buffer-pool-size 1000
                                   :index-backend ,backend))))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun %cr-populate ()
  "Nine items and links, two of another class, four edges; then one
item and one edge deleted and one item's REL changed, each by its own
commit.  The counts of COUNT-REBUILD-ANCHORS follow from this list."
  (let (gone turned a b edge)
    (with-transaction ()
      (setf a (make-cr-item :ns "ops" :key "e1" :rel "at"))
      (setf turned (make-cr-item :ns "ops" :key "e1" :rel "at"))
      (setf b (make-cr-item :ns "ops" :key "e2" :rel "at"))
      (make-cr-item :ns "net" :key nil :rel "at")
      (make-cr-item :ns nil :key nil :rel "x")
      (setf gone (make-cr-item :ns "ops" :key "e9" :rel "at"))
      (make-cr-link :ns "ops" :key "e1" :rel "at" :obj "o1")
      (make-cr-link :ns "ops" :key "e3" :rel "dead" :obj "o1")
      (make-cr-link :ns "net" :key "n1" :rel "at" :obj nil)
      (make-cr-other :tag "t1")
      (make-cr-other :tag "t2"))
    (with-transaction ()
      (make-cr-edge :from a :to b :kind "a")
      (make-cr-edge :from b :to a :kind "a")
      (make-cr-edge :from a :to b :kind "b")
      (setf edge (make-cr-edge :from b :to a :kind "b")))
    (with-transaction ()
      (mark-deleted (lookup-vertex (id gone))))
    (with-transaction ()
      (mark-deleted (lookup-edge (id edge))))
    (with-transaction ()
      (let ((node (copy (lookup-vertex (id turned)))))
        (setf (cr-rel node) "dead")
        (save node)))))

(defun %cr-count (g owner slots tuple)
  (multiple-value-list (count-index-lookup g owner slots tuple)))

(defun %cr-dump (g)
  "Every entry of G's four count maps, at every depth."
  (loop for (owner slots) in *cr-declarations*
        append (loop for depth from 1 to (length slots)
                     collect
                     (let ((out '()))
                       (map-count-index
                        (lambda (c a n) (push (list c a n) out))
                        g owner slots :depth depth)
                       (list owner slots depth (nreverse out))))))

(defun %cr-maps (g)
  "G's four COUNT-INDEX objects, in *CR-DECLARATIONS* order."
  (loop for (owner slots) in *cr-declarations*
        collect (gethash (cons owner slots) (graph-db::count-indexes g))))

(defun %cr-anchors (g what)
  "Counts worked by hand from %CR-POPULATE's list."
  (flet ((check (expected owner slots tuple)
           (is (equal expected (%cr-count g owner slots tuple))
               "~A: ~S ~S ~S" what owner slots tuple)))
    (check '(5 3) 'cr-item '(ns key) '("ops"))
    (check '(3 2) 'cr-item '(ns key) '("ops" "e1"))
    (check '(2 2) 'cr-item '(ns key) '("net"))
    (check '(5 nil) 'cr-item '(rel) "at")
    (check '(2 nil) 'cr-item '(rel) "dead")
    (check '(1 nil) 'cr-item '(rel) "x")
    (check '(2 1) 'cr-link '(obj) "o1")
    (check '(2 nil) 'cr-edge '(kind) "a")
    (check '(1 nil) 'cr-edge '(kind) "b")))

(defun %cr-rebuild-assertions (g what)
  "A rebuild of %CR-POPULATE's graph builds what its commits kept."
  (%cr-populate)
  (%cr-anchors g (format nil "~A, maintained" what))
  (let ((maintained (%cr-dump g))
        (before (%cr-maps g)))
    (is (every #'identity before) "~A: four maps to replace" what)
    (graph-db::rebuild-count-indexes g)
    (is (notany #'eq before (%cr-maps g))
        "~A: the rebuild replaced every map" what)
    (%cr-anchors g (format nil "~A, rebuilt" what))
    (is (equal maintained (%cr-dump g))
        "~A: the rebuilt maps equal the maintained ones" what)))

(test a-rebuild-builds-what-commits-maintained
  "Design F1 to F4: an owner and a subclass owner, null components, a
current-p, deleted nodes and edges, on every backend."
  (with-cr-graph (g) (%cr-rebuild-assertions g "skip list"))
  (with-cr-graph (g :backend :bplus-tree)
    (%cr-rebuild-assertions g "B+ tree"))
  (with-cr-graph (g :memory t) (%cr-rebuild-assertions g "memory")))

(defun %cr-calls (name thunk)
  "Run THUNK counting calls of the function NAME, through an
FDEFINITION swap removed afterwards.  => the count."
  (let ((calls 0)
        (orig (fdefinition name)))
    (unwind-protect
         (progn
           (setf (fdefinition name)
                 (lambda (&rest args)
                   (incf calls)
                   (apply orig args)))
           (funcall thunk)
           calls)
      (setf (fdefinition name) orig))))

(test a-rebuild-past-the-tally-limit-builds-the-same
  "Design F6: with room for three keys the tally is flushed many times,
into maps that already hold keys, and the maps come out the same."
  (dolist (backend '(:skip-list :bplus-tree))
    (with-cr-graph (g :backend backend)
      (%cr-populate)
      (let ((maintained (%cr-dump g))
            (graph-db::*count-tally-limit* 3))
        (is (< 3 (%cr-calls 'graph-db::%flush-count-tally
                            (lambda ()
                              (graph-db::rebuild-count-indexes g))))
            "~A: the tally was flushed more than three times" backend)
        (%cr-anchors g (format nil "~A, flushed" backend))
        (is (equal maintained (%cr-dump g))
            "~A: the flushed maps equal the maintained ones" backend)))))

(defun %cr-walks (thunk)
  "Run THUNK recording each MAP-VERTICES and MAP-EDGES call's type.
=> the vertex types and the edge types, in call order."
  (let ((vertices '()) (edges '())
        (map-v (fdefinition 'graph-db:map-vertices))
        (map-e (fdefinition 'graph-db:map-edges)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db:map-vertices)
                 (lambda (fn graph &rest keys)
                   (push (getf keys :vertex-type) vertices)
                   (apply map-v fn graph keys))
                 (fdefinition 'graph-db:map-edges)
                 (lambda (fn graph &rest keys)
                   (push (getf keys :edge-type) edges)
                   (apply map-e fn graph keys)))
           (funcall thunk))
      (setf (fdefinition 'graph-db:map-vertices) map-v
            (fdefinition 'graph-db:map-edges) map-e))
    (values (reverse vertices) (reverse edges))))

(test a-rebuild-walks-each-root-owner-once
  "Design F1: three vertex declarations on an owner and its subclass
are one walk of the owner; the class with no declaration is not
walked."
  (with-cr-graph (g)
    (%cr-populate)
    (multiple-value-bind (vertices edges)
        (%cr-walks (lambda () (graph-db::rebuild-count-indexes g)))
      (is (equal '(cr-item) vertices))
      (is (equal '(cr-edge) edges)))))

(test a-node-is-counted-once-for-each-map-of-its-class
  "Design F2: an item feeds the two maps of its class, a link those and
its own; a deleted node feeds none."
  (with-cr-graph (g)
    (%cr-populate)
    ;; 5 live items x 2 maps, 3 live links x 3 maps, 3 live edges.
    (is (= (+ 10 9 3)
           (%cr-calls 'graph-db::%count-node
                      (lambda () (graph-db::rebuild-count-indexes g)))))))

(test one-new-declaration-is-built-alone
  "Design F7: INSTALL-COUNT-INDEXES builds only what is not built."
  (with-cr-graph (g)
    (%cr-populate)
    (let* ((reg (graph-db::count-indexes g))
           (key (cons 'cr-link '(obj)))
           (kept (remove (gethash key reg) (%cr-maps g))))
      (remhash key reg)
      (is (= 1 (%cr-calls 'graph-db::%begin-count-build
                          (lambda ()
                            (graph-db::install-count-indexes g)))))
      (is (equal '(2 1) (%cr-count g 'cr-link '(obj) "o1")))
      (is (subsetp kept (%cr-maps g))
          "the three maps already built were left alone")
      ;; GH #520: the root file names a map when it is built.
      (is (member (graph-db::view-index-address
                   (graph-db::count-index-skip-list (gethash key reg)))
                  (mapcar #'third
                          (cl-store:restore
                           (graph-db::count-index-root-file
                            (graph-db::location g)))))
          "the root file names the new map"))))

(defun %cr-raw (g)
  "The raw (key . value) pairs of G's four maps, skip lists all."
  (mapcar (lambda (cix)
            (graph-db::skip-list-to-list
             (graph-db::count-index-skip-list cix)))
          (%cr-maps g)))

(test a-rebuilt-map-stores-what-a-commit-stores
  "The pairs as stored, not as read back: a map with no current-p
holds NIL for CURRENT from a rebuild as from a commit."
  (with-cr-graph (g)
    (%cr-populate)
    (let ((maintained (%cr-raw g)))
      (is (equal '(5) (cdr (assoc '(1 "at") (second maintained)
                                  :test #'equal)))
          "control: a commit stores (5) for a map with no current-p")
      (graph-db::rebuild-count-indexes g)
      (is (equal maintained (%cr-raw g))))))

(test a-skip-list-rebuild-searches-no-map
  "Design F3 and F4: nothing is added to, updated in or looked up in a
map while a rebuild runs; every key reaches its map from the tally."
  (with-cr-graph (g)
    (%cr-populate)
    (flet ((calls (name)
             (%cr-calls name
                        (lambda ()
                          (graph-db::rebuild-count-indexes g)))))
      (is (zerop (calls 'graph-db::add-to-skip-list)))
      (is (zerop (calls 'graph-db::update-in-skip-list)))
      (is (zerop (calls 'graph-db::find-in-skip-list)))
      ;; Control: the probe sees a commit's work.
      (is (plusp (%cr-calls
                  'graph-db::find-in-skip-list
                  (lambda ()
                    (with-transaction ()
                      (make-cr-item :ns "z" :key "z" :rel "z")))))))))

(defun %cr-key (i)
  (list 1 (format nil "k~4,'0D" i)))

(defun %cr-fresh-list-assertions (sl n what)
  (is (= n (graph-db::skip-list-count sl)) "~A: the length" what)
  (is (= n (graph-db::%sl-length sl)) "~A: the stored length" what)
  (is (every (lambda (node) (graph-db::%sn-fully-linked-p sl node))
             (graph-db::skip-list-to-node-list sl))
      "~A: every node is marked fully linked" what)
  (is (equal (loop for i below n collect (%cr-key i))
             (mapcar #'car (graph-db::skip-list-to-list sl)))
      "~A: the keys read back in order" what)
  (is (loop for i below n
            always (let ((node (graph-db::find-in-skip-list
                                sl (%cr-key i))))
                     (and node
                          (equal (cons i nil)
                                 (graph-db::%sn-value node)))))
      "~A: every key is found with its value" what)
  (is (null (graph-db::find-in-skip-list sl (list 1 "k0000a")))
      "~A: a key that was never written is not found" what))

(test a-fresh-skip-list-is-written-greatest-key-first
  "Design F4: PUSH-FIRST-IN-FRESH-SKIP-LIST links each node after the
head with no search; the list reads as one ADD-TO-SKIP-LIST built, and
again when reopened by its address."
  (with-cr-graph (g)
    (let ((sl (graph-db::make-count-skip-list g))
          (n 300))
      (loop for i from (1- n) downto 0
            do (graph-db::push-first-in-fresh-skip-list
                sl (%cr-key i) (cons i nil)))
      (%cr-fresh-list-assertions sl n "as written")
      (%cr-fresh-list-assertions
       (graph-db::%open-count-skip-list
        g (graph-db::view-index-address sl) :skip-list)
       n "reopened")
      ;; It is an ordinary list afterwards.
      (graph-db::add-to-skip-list sl (list 1 "k0000a") (cons 7 nil))
      (is (equal (cons 7 nil)
                 (graph-db::%sn-value
                  (graph-db::find-in-skip-list sl (list 1 "k0000a"))))))))
