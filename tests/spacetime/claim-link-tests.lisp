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

;; A second source class in the SAME namespace: two records under one
;; key are an ambiguous end.
(def-source cl-twin :graph-db-claim-link-test
    ((twin-id :initarg :twin-id :accessor cl-twin-id))
  :identity     (:namespace :cl-things :key-slot twin-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "CL fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

;; A source in another store, for an end the caller resolves.
(defparameter *cl-far-graph-name* :graph-db-claim-link-far)

(eval-when (:load-toplevel :execute)
  (setf (gethash *cl-far-graph-name* graph-db::*schema-node-metadata*)
        nil))

(def-source cl-far :graph-db-claim-link-far
    ((far-id :initarg :far-id :accessor cl-far-id))
  :identity     (:namespace :cl-far :key-slot far-id)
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

(defun cl-raw-link (g class from to args)
  "An edge of CLASS from FROM to TO with the claim slots ARGS, made
below the claim layer's constructor: what a write path that does not
go through it would commit."
  (graph-db::make-edge class from to 1.0
                       (loop for (k v) on args by #'cddr
                             collect (cons k v))
                       :graph g))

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
        (cl-raw-link g 'knows a b (cl-raw-args "a" "knows" "b")))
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
          (cl-raw-link g 'knows a b
                       (cl-raw-args "a" "knows" "a"
                                    :standing :nonsense)))))))

(test the-version-stamp-is-renewed-on-an-edge-claim
  "SAVE's :BEFORE method is on the mix-in, so it fires for an edge."
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (let* ((e (with-transaction (:graph g)
                  (cl-raw-link g 'knows a b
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
                   (cl-raw-link g 'knows a b
                                (cl-raw-args "a" "owns" "b")))))))
      ;; Nor is the family's link class itself instantiated.
      (is (eq :relation-mismatch
              (cl-violation-reason
               (lambda ()
                 (with-transaction (:graph g)
                   (cl-raw-link g 'cl-fact-link a b
                                (cl-raw-args "a" "cl-fact-link"
                                             "b"))))))))))

(test the-first-edge-of-a-relation-held-as-vertex-claims-is-refused
  "A relation declared a link after a store came to hold vertex claims
of it: its first edge there is refused, and in a store that holds none
it is written.  Asked once per class and store (design 5.4)."
  (flet ((later-edge (g from to)
           (cl-violation-reason
            (lambda ()
              (with-transaction (:graph g)
                (cl-raw-link g (intern "LATER" :graph-db/spacetime-test)
                             from to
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

;;; --- writing (design 5.3) -------------------------------------------------

(defun cl-claim (g subject relation object &rest more)
  "MAKE-CLAIM of CL-FACT from the thing SUBJECT to OBJECT: a key string
for a thing, a (NAMESPACE . KEY) pair, or NIL for a unary claim."
  (apply #'make-claim 'cl-fact :graph g
         :subject-namespace :cl-things :subject-key subject
         :relation relation
         (append (cond ((null object) '())
                       ((consp object)
                        (list :object-namespace (car object)
                              :object-key (cdr object)))
                       (t (list :object-namespace :cl-things
                                :object-key object)))
                 more
                 (unless (getf more :producer) (list :producer "p"))
                 (unless (getf more :standing)
                   (list :standing :observed)))))

(test make-claim-routes-by-relation
  "A link relation is one edge from the subject's node to the
object's; any other relation is a vertex claim, as before."
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (let (link name exists)
        (with-transaction (:graph g)
          (setf link (cl-claim g "a" "knows" "b")
                name (cl-claim g "a" "name" '(:text . "alpha"))
                exists (cl-claim g "a" "exists" nil)))
        (is (typep link 'knows))
        (is (equalp (id a) (graph-db:from link)))
        (is (equalp (id b) (graph-db:to link)))
        (is (equal "knows" (claim-relation link)))
        (is (typep name 'cl-fact-binary))
        (is (typep exists 'cl-fact-unary))
        (is (equal '(cl-fact-binary cl-fact-unary knows)
                   (cl-classes (claims-touching g 'cl-fact :cl-things "a"
                                                :role :subject))))
        (is (= 1 (length (graph-db:outgoing-edges
                          (lookup-vertex (id a) :graph g)
                          :graph g :edge-type 'knows))))))))

(test link-claim-in-its-own-transaction
  "The ends are made and the link written in one transaction: the
write finds them, and a read in that transaction sees the claim."
  (with-cl-graph (g)
    (let (seen)
      (with-transaction (:graph g)
        (make-cl-thing :graph g :thing-id "a")
        (make-cl-thing :graph g :thing-id "b")
        (cl-claim g "a" "knows" "b")
        (setf seen (cl-classes (claims-touching g 'cl-fact :cl-things "a"
                                                :role :subject))))
      (is (equal '(knows) seen))
      (is (equal '(knows)
                 (cl-classes (claims-touching g 'cl-fact :cl-things "a"
                                              :role :subject)))))))

(test a-link-takes-the-nodes-its-caller-holds
  "A given node is verified against the claim's own names; a link
class's constructor takes :SUBJECT-NODE and :OBJECT-NODE and not the
edge's :FROM and :TO."
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (let ((link (with-transaction (:graph g)
                    (cl-claim g "a" "knows" "b"
                              :subject-node a :object-node b))))
        (is (equalp (id b) (graph-db:to link))))
      (signals endpoint-mismatch
        (with-transaction (:graph g)
          (cl-claim g "b" "knows" "a" :subject-node a)))
      (let ((own (with-transaction (:graph g)
                   (make-owns :graph g :subject-namespace :cl-things
                              :subject-key "a" :relation "owns"
                              :producer "p" :standing :observed
                              :object-namespace :cl-things
                              :object-key "b" :since 2020))))
        (is (typep own 'owns))
        (is (= 2020 (owns-since own)))
        (is (equalp (id a) (graph-db:from own))))
      (signals error
        (with-transaction (:graph g)
          (make-owns :graph g :from b :to a
                     :subject-namespace :cl-things :subject-key "b"
                     :relation "owns" :producer "p" :standing :observed
                     :object-namespace :cl-things :object-key "a"))))))

(test a-link-whose-end-has-no-single-node-is-refused
  "An end with no node, or with more than one, refuses the write and
names the end.  It never falls back to a vertex claim."
  (with-cl-graph (g)
    (cl-things g "a")
    (with-transaction (:graph g)
      (make-cl-thing :graph g :thing-id "two")
      (make-cl-twin :graph g :twin-id "two"))
    (flet ((refusal (subject object)
             (handler-case
                 (progn (with-transaction (:graph g)
                          (cl-claim g subject "knows" object))
                        nil)
               (unresolved-link-endpoint (c)
                 (list (unresolved-link-endpoint-role c)
                       (unresolved-link-endpoint-key c)
                       (unresolved-link-endpoint-reason c))))))
      (is (equal '(:object "nobody" :none) (refusal "a" "nobody")))
      (is (equal '(:subject "nobody" :none) (refusal "nobody" "a")))
      (is (equal '(:object "two" :ambiguous) (refusal "a" "two")))
      (is (null (claims-touching g 'cl-fact :cl-things "a"))))))

(test a-link-may-end-in-another-store-when-given-the-node
  (with-cl-graph (g)
    (with-temp-directory (far-dir)
      (let ((far (make-graph *cl-far-graph-name* (namestring far-dir)
                             :buffer-pool-size 1000)))
        (unwind-protect
             (let ((a (first (cl-things g "a")))
                   (f (with-transaction (:graph far)
                        (make-cl-far :graph far :far-id "f"))))
               (let ((link (with-transaction (:graph g)
                             (cl-claim g "a" "knows" '(:cl-far . "f")
                                       :object-node f))))
                 (is (equalp (id a) (graph-db:from link)))
                 (is (equalp (id f) (graph-db:to link))))
               ;; Not given, it is not looked for in the other store.
               (signals unresolved-link-endpoint
                 (with-transaction (:graph g)
                   (cl-claim g "a" "owns" '(:cl-far . "f")))))
          (ignore-errors (close-graph far)))))))

(test an-edge-claim-has-the-identity-key-of-the-same-vertex-claim
  "The key does not say how the claim is stored: a derivation or a
firing names a link claim as it names any other (design 2)."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let ((edge (with-transaction (:graph g)
                  (cl-claim g "a" "knows" "b")))
          (vertex (with-transaction (:graph g)
                    (make-cl-old-binary
                     :graph g :subject-namespace :cl-things
                     :subject-key "a" :relation "knows" :producer "p"
                     :standing :observed :object-namespace :cl-things
                     :object-key "b"))))
      (is (equal (claim-identity-key vertex) (claim-identity-key edge)))
      ;; A binary key: it names the object.
      (is (equal "b" (nth-value 5 (split-claim-identity-key
                                   (claim-identity-key edge))))))))
