;;;; A claim between two nodes, stored as the edge between them
;;;; (GH #630; docs/superpowers/specs/2026-12-14-claims-as-edges-design.md).
;;;; One store holds the sources and the claims.

(in-package #:graph-db/spacetime-test)

(in-suite spacetime-suite)

(defparameter *cl-graph-name* :graph-db-claim-link-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *cl-graph-name* graph-db::*schema-node-metadata*) nil))

(def-source cl-thing :graph-db-claim-link-test
    ((thing-id :initarg :thing-id :accessor cl-thing-id))
  :identity     (:namespace :cl-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "CL fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

;; The new form, and a family in today's form beside it in one image.
(def-claim-classes cl-fact :graph-db-claim-link-test :links t)
(def-claim-classes cl-old :graph-db-claim-link-test)

;; Two link relations, the second with a property of its own, and a
;; second family with links in the same package (design 5.2).
(def-claim-link cl-fact knows :graph-db-claim-link-test)
(def-claim-link cl-fact owns :graph-db-claim-link-test
  :slots ((since :initarg :since :accessor owns-since)))
(def-claim-classes cl-other :graph-db-claim-link-test :links t)

(defmacro with-cl-graph ((g &optional dir) &body body)
  "A fresh on-disk graph named *CL-GRAPH-NAME*, the node cache off: an
id is looked up more than once here, and the cache is keyed by id
across kinds."
  (let ((d (or dir (gensym "DIR"))))
    `(with-temp-directory (,d)
       (let ((,g (make-graph *cl-graph-name* (namestring ,d)
                             :buffer-pool-size 1000))
             (graph-db::*cache-enabled* nil))
         (unwind-protect (let ((graph-db:*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g))
           (collect-garbage))))))

(defun cl-things (g &rest keys)
  "Make a CL-THING per key in one transaction; => them, in order."
  (with-transaction (:graph g)
    (loop for key in keys
          collect (make-cl-thing :graph g :thing-id key))))

(defun cl-raw-args (subject relation object &rest more)
  "The claim slots of a link from SUBJECT to OBJECT (keys) for the
generated constructor, below the claim layer's own."
  (graph-db.spacetime::%claim-encode-version-stamp
   (graph-db.spacetime::%claim-encode-transaction-arg
    (list* :subject-namespace :cl-things :subject-key subject
           :relation relation :producer "p"
           :object-namespace :cl-things :object-key object
           (append more (unless (getf more :standing)
                          (list :standing :observed)))))))

(defun cl-classes (nodes)
  (sort (mapcar (lambda (n) (class-name (class-of n))) nodes)
        #'string<))

;;; --- the family's classes (design 5.1) -----------------------------------

(test the-links-form-has-two-mixins-two-vertex-classes-and-a-link
  (flet ((under (a b) (subtypep a b)))
    (is-true (find-class 'cl-fact nil))
    (is-true (find-class 'cl-fact-object nil))
    (is-false (under 'cl-fact 'graph-db:vertex))
    (is-false (under 'cl-fact 'graph-db:edge))
    (is-false (under 'cl-fact-object 'graph-db:vertex))
    (is-true (under 'cl-fact-object 'cl-fact))
    (is-true (under 'cl-fact-unary 'graph-db:vertex))
    (is-true (under 'cl-fact-unary 'cl-fact))
    (is-false (under 'cl-fact-unary 'cl-fact-object))
    (is-true (under 'cl-fact-binary 'graph-db:vertex))
    (is-true (under 'cl-fact-binary 'cl-fact-object))
    (is-true (under 'cl-fact-link 'graph-db:edge))
    (is-true (under 'cl-fact-link 'cl-fact-object))
    (is-false (fboundp 'make-cl-fact))))

(test the-family-record-names-the-object-and-link-classes
  (let ((new (claim-family 'cl-fact))
        (old (claim-family 'cl-old)))
    (is (eq 'cl-fact-object (claim-family-object new)))
    (is (eq 'cl-fact-link (claim-family-link new)))
    (is (eq 'cl-fact-binary (claim-family-binary new)))
    (is (equal '(cl-fact-unary cl-fact-binary)
               (claim-family-vertex-types new)))
    ;; Today's form: the binary vertex class is the object class.
    (is (eq 'cl-old-binary (claim-family-object old)))
    (is (null (claim-family-link old)))
    (is (equal '(cl-old) (claim-family-vertex-types old)))
    (is-true (subtypep 'cl-old 'graph-db:vertex))))

(test a-change-of-form-is-a-conflict
  "Redeclaring a family in the other form is refused before any class
is redefined (design 5.1)."
  (signals claim-family-conflict
    (eval '(def-claim-classes cl-old :graph-db-claim-link-test :links t)))
  (is-true (subtypep 'cl-old 'graph-db:vertex))
  (signals claim-family-conflict
    (eval '(def-claim-classes cl-fact :graph-db-claim-link-test)))
  (is-false (subtypep 'cl-fact 'graph-db:vertex)))

(test vertex-claims-of-a-links-family-are-written-and-found
  (with-cl-graph (g)
    (with-transaction (:graph g)
      (make-cl-fact-unary :graph g :subject-namespace :cl-things
                          :subject-key "a" :relation "exists"
                          :producer "p" :standing :observed)
      (make-cl-fact-binary :graph g :subject-namespace :cl-things
                           :subject-key "a" :relation "name"
                           :producer "p" :standing :observed
                           :object-namespace :text :object-key "alpha"))
    (is (equal '(cl-fact-binary cl-fact-unary)
               (cl-classes (claims-touching g 'cl-fact :cl-things "a"
                                            :role :subject))))
    ;; The binary identity still holds on the vertex class.
    (signals graph-db:unique-constraint-violation
      (with-transaction (:graph g)
        (make-cl-fact-binary :graph g :subject-namespace :cl-things
                             :subject-key "a" :relation "name"
                             :producer "p" :standing :observed
                             :object-namespace :text
                             :object-key "alpha")))))

(test a-link-edge-carries-the-claim-slots-and-their-constraints
  "An edge of a class under the family's link class is found by the
parent's subject index beside vertex claims, the identity constraint
spans both kinds, and the standing vocabulary is enforced on it
(design 5.1)."
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (with-transaction (:graph g)
        (make-cl-fact-unary :graph g :subject-namespace :cl-things
                            :subject-key "a" :relation "exists"
                            :producer "p" :standing :observed)
        (apply #'make-knows :graph g :from a :to b
               (cl-raw-args "a" "knows" "b")))
      (is (equal '(cl-fact-unary knows)
                 (cl-classes (graph-db:index-lookup
                              g 'cl-fact
                              '(graph-db.spacetime::subject-namespace
                                graph-db.spacetime::subject-key)
                              '(:cl-things "a")))))
      ;; One identity, whichever way it is stored.
      (signals graph-db:unique-constraint-violation
        (with-transaction (:graph g)
          (make-cl-fact-binary :graph g :subject-namespace :cl-things
                               :subject-key "a" :relation "knows"
                               :producer "p" :standing :observed
                               :object-namespace :cl-things
                               :object-key "b")))
      (signals graph-db:value-constraint-violation
        (with-transaction (:graph g)
          (apply #'make-knows :graph g :from a :to b
                 (cl-raw-args "a" "knows" "a" :standing :nonsense)))))))

(test the-version-stamp-is-renewed-on-an-edge-claim
  "SAVE's :BEFORE method is on the mix-in, so it fires for an edge."
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (let* ((e (with-transaction (:graph g)
                  (apply #'make-knows :graph g :from a :to b
                         (cl-raw-args "a" "knows" "b"))))
             (first (claim-version-stamp
                     (graph-db:lookup-edge (id e) :graph g))))
        (with-transaction (:graph g)
          (let ((c (graph-db:copy (graph-db:lookup-edge (id e) :graph g))))
            (setf (claim-confidence c) 0.5)
            (graph-db:save c)))
        (is (timestamp< first
                        (claim-version-stamp
                         (graph-db:lookup-edge (id e) :graph g))))))))

;;; --- declaring a link relation (design 5.2) -----------------------------

(test a-declared-relation-answers-its-link-class
  (is (eq 'knows (claim-link-class 'cl-fact "knows")))
  (is (eq 'owns (claim-link-class (claim-family 'cl-fact) "owns")))
  (is (equal "knows" (claim-link-relation 'knows)))
  (is (equal '(knows owns)
             (remove-if-not (lambda (c) (member c '(knows owns)))
                            (claim-link-classes 'cl-fact))))
  ;; Not declared; not this family's; a family without links.
  (is (null (claim-link-class 'cl-fact "name")))
  (is (null (claim-link-class 'cl-other "knows")))
  (is (null (claim-link-class 'cl-old "knows")))
  ;; A name that is some other class is not a link: a vertex type, the
  ;; link class itself, a class of the language.
  (is (null (claim-link-class 'cl-fact "cl-thing")))
  (is (null (claim-link-class 'cl-fact "cl-fact-link")))
  (is (null (claim-link-class 'cl-fact "string"))))

(test link-name-collision-is-refused
  "A link class is named by its relation in the family's package, so a
name that is already something else is refused, and the class is left
as it was (design 5.2)."
  (flet ((refused (form)
           (handler-case (progn (eval form) nil)
             (claim-link-conflict () t))))
    ;; A vertex type's name.
    (is-true (refused '(def-claim-link cl-fact cl-thing
                        :graph-db-claim-link-test)))
    (is-true (subtypep 'cl-thing 'graph-db:vertex))
    ;; Another family's link, in the same package.
    (is-true (refused '(def-claim-link cl-other knows
                        :graph-db-claim-link-test)))
    (is-true (subtypep 'knows 'cl-fact-link))
    ;; A family with no link class; a name in another package; a name
    ;; that spells no relation.
    (is-true (refused '(def-claim-link cl-old likes
                        :graph-db-claim-link-test)))
    (is-true (refused '(def-claim-link cl-fact cl-user::elsewhere
                        :graph-db-claim-link-test)))
    (is-true (refused '(def-claim-link cl-fact has_installed
                        :graph-db-claim-link-test)))
    ;; The run-time twin refuses the same way.
    (signals claim-link-conflict
      (create-claim-link 'cl-other 'knows))))

;;; --- one representation per relation (design 5.4) -----------------------

(defun cl-violation-reason (thunk)
  "The :REASON of the CLAIM-REPRESENTATION-VIOLATION THUNK signals, or
:NONE when it signals none."
  (handler-case (progn (funcall thunk) :none)
    (claim-representation-violation (c)
      (claim-representation-violation-reason c))))

(test a-binary-vertex-claim-of-a-link-relation-is-refused
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (is (eq :link-relation-as-vertex
            (cl-violation-reason
             (lambda ()
               (with-transaction (:graph g)
                 (make-cl-fact-binary
                  :graph g :subject-namespace :cl-things
                  :subject-key "a" :relation "knows" :producer "p"
                  :standing :observed :object-namespace :cl-things
                  :object-key "b"))))))
    (is (null (claims-touching g 'cl-fact :cl-things "a")))))

(test a-link-edge-must-carry-its-class-relation
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (is (eq :relation-mismatch
              (cl-violation-reason
               (lambda ()
                 (with-transaction (:graph g)
                   (apply #'make-knows :graph g :from a :to b
                          (cl-raw-args "a" "owns" "b")))))))
      ;; Nor is the family's link class itself instantiated.
      (is (eq :relation-mismatch
              (cl-violation-reason
               (lambda ()
                 (with-transaction (:graph g)
                   (apply #'make-cl-fact-link :graph g :from a :to b
                          (cl-raw-args "a" "cl-fact-link" "b"))))))))))

(test the-first-edge-of-a-relation-held-as-vertex-claims-is-refused
  "A relation declared a link after a store came to hold vertex claims
of it: its first edge there is refused, and in a store that holds none
it is written.  Asked once per class and store (design 5.4)."
  (flet ((later-edge (g from to)
           (cl-violation-reason
            (lambda ()
              (with-transaction (:graph g)
                (apply (fdefinition
                        (intern "MAKE-LATER" :graph-db/spacetime-test))
                       :graph g :from from :to to
                       (cl-raw-args (cl-thing-id from) "later"
                                    (cl-thing-id to))))))))
    (with-cl-graph (g)
      (destructuring-bind (a b) (cl-things g "a" "b")
        (with-transaction (:graph g)
          (make-cl-fact-binary
           :graph g :subject-namespace :cl-things :subject-key "a"
           :relation "later" :producer "p" :standing :observed
           :object-namespace :cl-things :object-key "b"))
        (eval '(def-claim-link cl-fact later :graph-db-claim-link-test))
        ;; Other ends than the vertex claim's: the identity
        ;; constraint must not be what refuses.
        (is (eq :relation-has-vertex-claims (later-edge g b a)))))
    (with-cl-graph (g)
      (destructuring-bind (a b) (cl-things g "a" "b")
        (is (eq :none (later-edge g a b)))
        ;; And a second, the class now in use in this store.
        (is (eq :none (later-edge g b a)))))))

(test a-link-declared-at-run-time-is-one-after-a-restart
  "CREATE-CLAIM-LINK writes the type to the schema manifest.  With the
class gone, as in a fresh image, MATERIALIZE-SCHEMA brings it back
under the family's link class, and the relation is a link again with
no record of its own (design 5.2)."
  (with-cl-graph (g)
    (declare (ignorable g))
    (let ((name (intern "MADE-LIVE" :graph-db/spacetime-test)))
      (create-claim-link 'cl-fact name)
      (is (eq name (claim-link-class 'cl-fact "made-live")))
      (setf (find-class name) nil)
      (is (null (claim-link-class 'cl-fact "made-live")))
      (graph-db:materialize-schema graph-db::*system-directory*)
      (is (eq name (claim-link-class 'cl-fact "made-live")))
      (is-true (subtypep name 'cl-fact-link)))))
