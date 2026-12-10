;;;; tests/subclass-index-tests.lisp -- an index read through a subclass
;;;; of the index's owner (GH #585).  A read that returns nodes keeps
;;;; only CLASS-NAME's own; a read of entries or counts, which carry no
;;;; type, refuses a class whose index is an ancestor's.

(in-package #:graph-db/test)

(defparameter *sx-graph-name* :graph-db-subclass-index-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *sx-graph-name* graph-db::*schema-node-metadata*) nil))

;; BORN is the :INDEX slot form, TAG and (KIND NAME) the DEF-INDEX form,
;; all owned by SX-ANIMAL.  SX-KITTEN is a cat's subclass.
(def-vertex sx-animal ()
  ((name :initarg :name :accessor sx-name)
   (born :initarg :born :accessor sx-born :index t)
   (tag  :initarg :tag  :accessor sx-tag)
   (kind :initarg :kind :accessor sx-kind))
  :graph-db-subclass-index-test)

(def-vertex sx-cat (sx-animal) () :graph-db-subclass-index-test)
(def-vertex sx-dog (sx-animal) () :graph-db-subclass-index-test)
(def-vertex sx-kitten (sx-cat) () :graph-db-subclass-index-test)

(def-index sx-animal tag :graph-db-subclass-index-test)
(def-index sx-animal (kind name) :graph-db-subclass-index-test)
;; A subclass's own index: SX-CAT owns it, SX-KITTEN inherits it.
(def-index sx-cat (name) :graph-db-subclass-index-test)

(def-count-index sx-animal (kind) :graph-db-subclass-index-test
  :name sx-count-kind)
(def-count-index sx-cat (kind) :graph-db-subclass-index-test
  :name sx-count-cat-kind)

(def-suite subclass-index-suite
  :description "Index reads through a subclass of the owner (GH #585)."
  :in graph-db-suite)

(in-suite subclass-index-suite)

(defmacro with-sx-graph ((g &key memory) &body body)
  "A fresh graph named *SX-GRAPH-NAME* in a temp dir: on disk, or with
MEMORY a memory graph."
  (let ((dir (gensym)))
    `(with-temp-directory (,dir)
       (let ((,g (if ,memory
                     (graph-db::make-memory-graph *sx-graph-name*
                                                  (namestring ,dir))
                     (make-graph *sx-graph-name* (namestring ,dir)
                                 :buffer-pool-size 1000))))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun sx-fill ()
  "Two cats, a kitten and two dogs, born 1 to 5 and all tagged \"t\"."
  (with-transaction ()
    (make-sx-cat :name "c1" :born 1 :tag "t" :kind "cat")
    (make-sx-dog :name "d2" :born 2 :tag "t" :kind "dog")
    (make-sx-cat :name "c3" :born 3 :tag "t" :kind "cat")
    (make-sx-kitten :name "k4" :born 4 :tag "t" :kind "cat")
    (make-sx-dog :name "d5" :born 5 :tag "t" :kind "dog")))

(defun sx-sorted (nodes)
  (sort (mapcar #'sx-name nodes) #'string<))

(defun sx-in-order (nodes)
  (mapcar #'sx-name nodes))

(defun sx-refused-p (thunk)
  "True when THUNK signals QUERY-PRECONDITION-ERROR."
  (handler-case (progn (funcall thunk) nil)
    (query-precondition-error () t)))

;;; --- reads that return nodes keep CLASS-NAME's own ----------------------

(test sx-lookup-through-a-subclass-returns-only-its-nodes
  "INDEX-LOOKUP through a subclass returns that subclass's nodes and its
own subclasses', never a sibling's, on both index forms."
  (with-sx-graph (g)
    (sx-fill)
    (is (null (index-lookup g 'sx-cat 'born 2)))
    (is (equal '("d2") (sx-sorted (index-lookup g 'sx-dog 'born 2))))
    (is (equal '("c1" "c3" "k4")
               (sx-sorted (index-lookup g 'sx-cat 'tag "t"))))
    (is (equal '("d2" "d5") (sx-sorted (index-lookup g 'sx-dog 'tag "t"))))
    (is (equal '("k4") (sx-sorted (index-lookup g 'sx-kitten 'tag "t"))))
    (is (equal '("c1" "c3" "d2" "d5" "k4")
               (sx-sorted (index-lookup g 'sx-animal 'tag "t"))))))

(test sx-lookup-without-collect-skips-a-sibling
  "INDEX-LOOKUP with COLLECT-P NIL answers T only for a node of the
class asked for."
  (with-sx-graph (g)
    (sx-fill)
    (is (null (index-lookup g 'sx-cat 'born 2 :collect-p nil)))
    (is (eq t (index-lookup g 'sx-dog 'born 2 :collect-p nil)))))

(test sx-prefix-lookup-through-a-subclass
  "A prefix lookup on a multi-slot index through a subclass keeps only
its nodes."
  (with-sx-graph (g)
    (sx-fill)
    (is (null (index-lookup g 'sx-dog '(kind name) '("cat") :prefix t)))
    (is (equal '("c1" "c3" "k4")
               (sx-sorted (index-lookup g 'sx-cat '(kind name) '("cat")
                                        :prefix t))))))

(test sx-range-through-a-subclass-returns-only-its-nodes
  "INDEX-RANGE and MAP-INDEX through a subclass return its nodes, in
ascending order."
  (with-sx-graph (g)
    (sx-fill)
    (is (equal '("c1" "c3" "k4")
               (sx-in-order (index-range g 'sx-cat 'born :start 0 :end 9))))
    (is (equal '("d2" "d5")
               (sx-in-order (index-range g 'sx-dog 'born :start 0 :end 9))))
    (is (equal '("c1" "d2" "c3" "k4" "d5")
               (sx-in-order (index-range g 'sx-animal 'born
                                         :start 0 :end 9))))
    (let ((seen '()))
      (map-index (lambda (n) (push (sx-name n) seen)) g 'sx-dog 'tag
                 :start "t" :end "t")
      (is (equal '("d2" "d5") (sort seen #'string<))))))

(test sx-own-writes-through-a-subclass
  "Inside a transaction its own new nodes are kept to the class asked
for too, on an index with no committed entry yet."
  (with-sx-graph (g)
    (with-transaction ()
      (make-sx-dog :name "d7" :born 7 :tag "u" :kind "dog")
      (is (null (index-lookup g 'sx-cat 'tag "u")))
      (is (null (index-lookup g 'sx-cat 'tag "u" :collect-p nil)))
      (is (equal '("d7") (sx-sorted (index-lookup g 'sx-dog 'tag "u"))))
      (is (null (index-range g 'sx-cat 'born :start 7 :end 7)))
      (is (equal '("d7")
                 (sx-in-order (index-range g 'sx-dog 'born
                                           :start 7 :end 7)))))))

(test sx-own-writes-beside-committed-ones-through-a-subclass
  "A transaction's own sibling is dropped from a subclass's range while
the committed nodes of the class asked for stay, in order."
  (with-sx-graph (g)
    (sx-fill)
    (with-transaction ()
      (make-sx-dog :name "d6" :born 6 :tag "t" :kind "dog")
      (make-sx-cat :name "c7" :born 7 :tag "t" :kind "cat")
      (is (equal '("c1" "c3" "k4" "c7")
                 (sx-in-order (index-range g 'sx-cat 'born
                                           :start 0 :end 9)))))))

(test sx-memory-graph-through-a-subclass
  "A memory graph keeps a subclass's read to its own nodes as well."
  (with-sx-graph (g :memory t)
    (sx-fill)
    (is (equal '("d2" "d5") (sx-sorted (index-lookup g 'sx-dog 'tag "t"))))
    (is (equal '("c1" "c3" "k4")
               (sx-in-order (index-range g 'sx-cat 'born
                                         :start 0 :end 9))))))

(test sx-prolog-through-a-subclass
  "FIND-BY-SLOT and FIND-SLOT-RANGE through a subclass yield only its
nodes."
  (with-sx-graph (g)
    (declare (ignore g))
    (sx-fill)
    (is (null (select-flat (?n) (find-by-slot ?n sx-cat born 2))))
    (is (equal '("d2" "d5")
               (sx-sorted (select-flat (?n)
                            (find-slot-range ?n sx-dog born 0 9)))))))

;;; --- reads of entries or counts refuse an ancestor's index --------------

(test sx-entry-reads-refuse-an-ancestors-index
  "INDEX-COUNT and MAP-INDEX-PREFIXES read entries, which carry no type:
through a subclass of the owner they refuse, empty or not; through the
owner they answer."
  (with-sx-graph (g)
    (is (sx-refused-p (lambda () (index-count g 'sx-cat 'tag "t"))))
    (is (sx-refused-p
         (lambda () (map-index-prefixes #'identity g 'sx-dog '(kind name)))))
    (sx-fill)
    (is (sx-refused-p (lambda () (index-count g 'sx-cat 'tag "t"))))
    (is (sx-refused-p (lambda () (index-count g 'sx-dog 'born 2))))
    (is (sx-refused-p
         (lambda () (map-index-prefixes #'identity g 'sx-dog '(kind name)))))
    (is (= 5 (index-count g 'sx-animal 'tag "t")))
    (let ((prefixes '()))
      (map-index-prefixes (lambda (p) (push p prefixes))
                          g 'sx-animal '(kind name))
      (is (equal '(("cat") ("dog")) (nreverse prefixes))))))

(test sx-entry-reads-take-a-subclass-with-its-own-index
  "A subclass that owns an index reads its entries; its own subclass,
reading that index, is refused."
  (with-sx-graph (g)
    (sx-fill)
    (is (= 1 (index-count g 'sx-cat 'name "k4")))
    (let ((prefixes '()))
      (map-index-prefixes (lambda (p) (push p prefixes)) g 'sx-cat 'name)
      (is (equal '(("c1") ("c3") ("k4")) (nreverse prefixes))))
    (is (sx-refused-p (lambda () (index-count g 'sx-kitten 'name "k4"))))))

(test sx-count-index-refuses-an-ancestors-index
  "COUNT-INDEX-LOOKUP and MAP-COUNT-INDEX through a subclass of the
count index's owner refuse; a subclass with its own count index
answers it."
  (with-sx-graph (g)
    (sx-fill)
    (is (sx-refused-p (lambda () (count-index-lookup g 'sx-dog 'kind "dog"))))
    (is (sx-refused-p
         (lambda () (map-count-index (lambda (&rest r) r) g 'sx-dog 'kind))))
    (is (sx-refused-p
         (lambda () (count-index-lookup g 'sx-kitten 'kind "cat"))))
    (is (= 2 (count-index-lookup g 'sx-animal 'kind "dog")))
    (is (= 3 (count-index-lookup g 'sx-cat 'kind "cat")))
    (is (= 0 (count-index-lookup g 'sx-cat 'kind "dog")))))
