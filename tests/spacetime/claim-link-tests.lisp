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

;; A temporal family with a link (design 5.5, review focus 3).
(def-claim-classes cl-span :graph-db-claim-link-test
  :temporal t :links t)
(def-claim-link cl-span holds :graph-db-claim-link-test)

(defvar *cl-cache* nil
  "Whether WITH-CL-GRAPH's store runs with the node cache.  Off unless
a test asks: an id is looked up more than once here, and the cache is
keyed by id across kinds.  Set for a store's whole life, never
switched under an open one.")

(defmacro with-cl-graph ((g &optional dir) &body body)
  "A fresh on-disk graph named *CL-GRAPH-NAME*, the node cache as
*CL-CACHE* says."
  (let ((d (or dir (gensym "DIR"))))
    `(with-temp-directory (,d)
       (let* ((graph-db::*cache-enabled* *cl-cache*)
              (,g (make-graph *cl-graph-name* (namestring ,d)
                              :buffer-pool-size 1000)))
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
    ;; A family with no link class; a name that spells no relation.
    (is-true (refused '(def-claim-link cl-old likes
                        :graph-db-claim-link-test)))
    (is-true (refused '(def-claim-link cl-fact has_installed
                        :graph-db-claim-link-test)))
    ;; The family's link class itself is not a relation.
    (is-true (refused '(def-claim-link cl-fact cl-fact-link
                        :graph-db-claim-link-test)))
    ;; The run-time twin refuses the same way.
    (signals claim-link-conflict
      (create-claim-link 'cl-other 'knows))))

(defun cl-elsewhere (package name)
  "NAME interned in PACKAGE, a package that uses nothing, made at need."
  (intern name (or (find-package package)
                   (make-package package :use '()))))

(test a-link-class-may-live-in-any-package
  "A link class is found by the relation its name spells, whatever its
package: a relation named as a COMMON-LISP symbol is declared with a
symbol of a package of the declarer's own."
  (let ((name (cl-elsewhere "CL-LINK-ELSEWHERE" "MEMBER")))
    (with-cl-graph (g)
      (cl-things g "a" "b")
      (create-claim-link 'cl-fact name)
      (is (eq name (claim-link-class 'cl-fact "member")))
      (is (equal "member" (claim-link-relation name)))
      (is (typep (with-transaction (:graph g)
                   (cl-claim g "a" "member" "b"))
                 name)))))

(test two-link-classes-may-not-spell-one-relation
  "The relation is the key: a second class of the family that spells a
declared relation is refused, and so is the same in the macro."
  (let ((twin (cl-elsewhere "CL-LINK-TWIN" "KNOWS")))
    (is (eq :relation-taken
            (handler-case (progn (create-claim-link 'cl-fact twin)
                                 :none)
              (claim-link-conflict (c)
                (graph-db.spacetime::claim-link-conflict-reason c)))))
    (is (null (find-class twin nil)))
    (is (eq 'knows (claim-link-class 'cl-fact "knows")))))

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

;;; A link relation's object decides the form: a thing, an edge; a
;;; value, a binary vertex claim (GH #630, the rule of 2026-12-15).

(test a-link-relation-with-a-value-object-is-a-vertex-claim
  "KNOWS is a link of CL-FACT and :CL-TEXT has no source, so its
object there is a value.  Both forms are written in one transaction
and read back together."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let (link value)
      (with-transaction (:graph g)
        (setf link (cl-claim g "a" "knows" "b")
              value (cl-claim g "a" "knows"
                              '(:cl-text . "by sight"))))
      (is (typep link 'knows))
      (is (typep value 'cl-fact-binary))
      (is (equal '(cl-fact-binary knows)
                 (cl-classes (claims-touching g 'cl-fact :cl-things "a"
                                              :role :subject
                                              :relation "knows")))))))

(test a-vertex-claim-of-a-link-relation-with-a-value-is-allowed
  "The constructor below MAKE-CLAIM is refused a link relation only
between things."
  (with-cl-graph (g)
    (cl-things g "a")
    (is (eq :none
            (cl-violation-reason
             (lambda ()
               (with-transaction (:graph g)
                 (make-cl-fact-binary
                  :graph g :subject-namespace :cl-things
                  :subject-key "a" :relation "knows" :producer "p"
                  :standing :observed :object-namespace :cl-text
                  :object-key "by sight"))))))))

(test an-absence-before-the-first-link-does-not-block-it
  "A unary claim of a link relation is no stored relationship between
two things: the relation's first edge in the store still commits."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (with-transaction (:graph g)
      (cl-claim g "a" "owns" nil :standing :determined-empty))
    (is (eq :none
            (cl-violation-reason
             (lambda ()
               (with-transaction (:graph g)
                 (cl-claim g "a" "owns" "b"))))))
    (is (equal '(cl-fact-unary owns)
               (cl-classes (claims-touching g 'cl-fact :cl-things "a"
                                            :role :subject
                                            :relation "owns"))))))

(test values-under-a-link-relation-do-not-block-its-first-link
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (with-transaction (:graph g)
      (cl-claim g "a" "owns" '(:cl-text . "outright")))
    (is (eq :none
            (cl-violation-reason
             (lambda ()
               (with-transaction (:graph g)
                 (cl-claim g "a" "owns" "b"))))))))

(test a-namespace-that-becomes-a-thing-does-not-split-a-relation
  "KNOWS is in use between CL-THINGS.  A fact naming a :CL-LATE object
is a value while that namespace has no source, so it is a vertex.
Once the namespace has a source, the first KNOWS edge to it is refused:
the store holds that relationship the other way, and a walk would miss
it (design 5.4; the review of 2026-12-15)."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (with-transaction (:graph g)
      (cl-claim g "a" "knows" "b")
      (cl-claim g "a" "knows" '(:cl-late . "x")))
    (unwind-protect
         (progn
           (eval '(def-source cl-late-thing :graph-db-claim-link-test
                   ((late-id :initarg :late-id))
                   :identity (:namespace :cl-late :key-slot late-id)
                   :space :none :time :none
                   :attribution (:licence "CC0-1.0"
                                 :citation "CL fixtures")
                   :sensitivity (:class :public)
                   :registration :none :indexed-text :none))
           (with-transaction (:graph g)
             (funcall (intern "MAKE-CL-LATE-THING"
                              :graph-db/spacetime-test)
                      :graph g :late-id "x"))
           (is (eq :relation-has-vertex-claims
                   (cl-violation-reason
                    (lambda ()
                      (with-transaction (:graph g)
                        (cl-claim g "b" "knows" '(:cl-late . "x")))))))
           ;; Between CL-THINGS the relation is as it was.
           (is (eq :none
                   (cl-violation-reason
                    (lambda ()
                      (with-transaction (:graph g)
                        (cl-claim g "b" "knows" "a")))))))
      (graph-db.spacetime:unregister-source
       (intern "CL-LATE-THING" :graph-db/spacetime-test)))))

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
      (is (not (member name (claim-link-classes 'cl-fact))))
      (graph-db:materialize-schema graph-db::*system-directory*)
      (is (eq name (claim-link-class 'cl-fact "made-live")))
      (is-true (member name (claim-link-classes 'cl-fact)))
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
                 (is (equalp (id f) (graph-db:to link)))
                 ;; Its end is read from the store that holds it.
                 (is (equalp (id f)
                             (graph-db:id
                              (claim-endpoint
                               (cl-find g "a" "knows") :object)))))
               ;; Not given, it is not looked for in the other store.
               (signals unresolved-link-endpoint
                 (with-transaction (:graph g)
                   (cl-claim g "a" "owns" '(:cl-far . "f")))))
          (ignore-errors (close-graph far)))))))

(defun cl-declare-other-for (graph-name)
  "CL-OTHER and its link MEETS declared for GRAPH-NAME, as a consumer
declares its family once per store name."
  (eval `(def-claim-classes cl-other ,graph-name :links t))
  (eval `(def-claim-link cl-other meets ,graph-name)))

(test one-family-with-links-serves-two-stores
  "A family, its link and each store's source, declared for two store
names of one image: a link is written and read in each (GH #630)."
  (cl-declare-other-for *cl-graph-name*)
  (with-cl-graph (g)
    (with-temp-directory (far-dir)
      (cl-declare-other-for *cl-far-graph-name*)
      (let ((far (make-graph *cl-far-graph-name* (namestring far-dir)
                             :buffer-pool-size 1000)))
        (unwind-protect
             (flet ((link (store namespace from to)
                      (with-transaction (:graph store)
                        (make-claim 'cl-other :graph store
                                    :subject-namespace namespace
                                    :subject-key from
                                    :relation "meets" :producer "p"
                                    :standing :observed
                                    :object-namespace namespace
                                    :object-key to)))
                    (read-back (store namespace from)
                      (list (cl-classes
                             (claims-touching store 'cl-other namespace
                                              from :role :subject))
                            (multiple-value-list
                             (graph-db:count-index-lookup
                              store 'cl-other
                              '(graph-db.spacetime::relation) "meets"))
                            (length (graph-db:map-edges
                                     #'identity store :collect-p t
                                     :edge-type 'meets)))))
               (cl-things g "a" "b")
               (with-transaction (:graph far)
                 (make-cl-far :graph far :far-id "f1")
                 (make-cl-far :graph far :far-id "f2"))
               (link g :cl-things "a" "b")
               (link far :cl-far "f1" "f2")
               (is (equal '((meets) (1 1) 1)
                          (read-back g :cl-things "a")))
               (is (equal '((meets) (1 1) 1)
                          (read-back far :cl-far "f1"))))
          (ignore-errors (close-graph far))
          ;; The last name declared is the constructors' default.
          (cl-declare-other-for *cl-graph-name*))))))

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

;;; --- reading (design 5.5) -------------------------------------------------

(defun cl-seed (g)
  "Things a, b, c and six claims by producer p.  Vertex claims: a
exists; a name alpha; a likes b.  Link claims: a knows b; c knows b; a
owns c.  => (values a b c)."
  (destructuring-bind (a b c) (cl-things g "a" "b" "c")
    (with-transaction (:graph g)
      (cl-claim g "a" "exists" nil)
      (cl-claim g "a" "name" '(:text . "alpha"))
      (cl-claim g "a" "likes" "b")
      (cl-claim g "a" "knows" "b")
      (cl-claim g "c" "knows" "b")
      (cl-claim g "a" "owns" "c"))
    (values a b c)))

(defun cl-find (g subject relation)
  "The one CL-FACT claim from the thing SUBJECT under RELATION."
  (first (claims-touching g 'cl-fact :cl-things subject
                          :role :subject :relation relation)))

(test claims-touching-reads-both-kinds
  (with-cl-graph (g)
    (cl-seed g)
    (flet ((touching (key &rest keys)
             (cl-classes (apply #'claims-touching g 'cl-fact :cl-things
                                key keys))))
      (is (equal '(cl-fact-binary cl-fact-binary cl-fact-unary knows owns)
                 (touching "a" :role :subject)))
      (is (equal '(knows) (touching "a" :role :subject
                                        :relation "knows")))
      (is (equal '(cl-fact-binary knows knows)
                 (touching "b" :role :object)))
      (is (equal '(knows knows)
                 (touching "b" :role :object :relation "knows")))
      ;; c: the subject of one link and the object of another.
      (is (equal '(knows owns) (touching "c" :role :either))))))

(test the-producer-relation-and-touched-readers-read-both-kinds
  (with-cl-graph (g)
    (let ((before (local-time:now)))
      (cl-seed g)
      (is (= 6 (length (claims-by-producer g 'cl-fact "p"))))
      (is (equal '(knows knows)
                 (cl-classes (claims-by-relation g 'cl-fact "knows"))))
      (is (= 6 (length (claims-touched-after g 'cl-fact before))))
      (is (= 6 (with-transaction (:graph g)
                 (delete-claims-by-producer g 'cl-fact "p"))))
      (is (null (claims-by-producer g 'cl-fact "p")))
      (is (null (graph-db:map-edges #'identity g :collect-p t
                                    :edge-type 'cl-fact-link)))
      ;; A deleted claim is not a claim of the family any more.
      (is (null (map-claims #'identity g 'cl-fact :collect-p t))))))

(test the-vocabulary-reads-both-kinds
  (with-cl-graph (g)
    (cl-seed g)
    (is (equal '(:cl-things :text) (claim-namespaces g 'cl-fact)))
    (is (equal '("exists" "knows" "likes" "name" "owns")
               (claim-relations g 'cl-fact)))
    (is (equal '("a" "c") (claim-keys g 'cl-fact :cl-things
                                      :role :subject)))
    (is (equal '("b" "c") (claim-keys g 'cl-fact :cl-things
                                      :role :object)))
    (is (equal '("a" "b" "c") (claim-keys g 'cl-fact :cl-things)))))

(test a-link-claim-is-read-as-of-an-instant-and-an-epoch
  (with-cl-graph (g)
    (cl-seed g)
    (let* ((link (cl-find g "a" "knows"))
           (t0 (local-time:now)))
      (sleep 0.01)
      (with-transaction (:graph g) (retract-claim link))
      (sleep 0.01)
      (flet ((knows (&rest keys)
               (cl-classes (apply #'claims-touching g 'cl-fact :cl-things
                                  "a" :role :subject :relation "knows"
                                  :current t keys))))
        (is (null (knows)))
        (is (equal '(knows) (knows :as-of t0)))
        (is (null (knows :as-of (local-time:now))))))))

(test a-link-claim-is-read-as-of-an-epoch
  "The epoch axis needs a system clock, so this store has one."
  (with-temp-directory (cdir)
    (with-temp-directory (dir)
      (let* ((graph-db::*cache-enabled* nil)
             (clock (graph-db:open-system-clock (namestring cdir)))
             (g (make-graph *cl-graph-name* (namestring dir)
                            :buffer-pool-size 1000
                            :system-clock clock)))
        (unwind-protect
             (let ((graph-db:*graph* g))
               (cl-seed g)
               (let* ((link (cl-find g "a" "knows"))
                      (epoch (claim-commit-epoch link)))
                 (with-transaction (:graph g) (retract-claim link))
                 (flet ((knows (&rest keys)
                          (cl-classes
                           (apply #'claims-touching g 'cl-fact
                                  :cl-things "a" :role :subject
                                  :relation "knows" :current t keys))))
                   (is (null (knows)))
                   (is (equal '(knows) (knows :as-of-epoch epoch))))))
          (ignore-errors (close-graph g))
          (graph-db:close-system-clock clock)
          (collect-garbage))))))

(test a-link-claims-ends-are-its-edges-ends
  (with-cl-graph (g)
    (multiple-value-bind (a b) (cl-seed g)
      (let ((link (cl-find g "a" "knows")))
        (is (equalp (id a) (id (claim-endpoint link :subject))))
        (is (equalp (id b) (id (claim-endpoint link :object))))
        (multiple-value-bind (s o) (claim-endpoints link)
          (is (equalp (id a) (id s)))
          (is (equalp (id b) (id o))))))))

(test node-claims-reads-both-kinds
  "A node's claims: the vertex claims linked to it and the link claims
that end at it, by role, relation, family and currency."
  (with-cl-graph (g)
    (multiple-value-bind (a b) (cl-seed g)
      (flet ((of (node &rest keys)
               (cl-classes (apply #'node-claims
                                  (lookup-vertex (id node) :graph g)
                                  :graph g keys))))
        (is (equal '(cl-fact-binary cl-fact-binary cl-fact-unary knows
                     owns)
                   (of a :role :subject)))
        (is (equal '(cl-fact-binary knows knows) (of b :role :object)))
        (is (equal '(knows) (of a :role :subject :relation "knows")))
        (is (equal '(cl-fact-binary knows knows)
                   (of b :family 'cl-fact)))
        (is (null (of b :family 'cl-old)))
        (with-transaction (:graph g)
          (retract-claim (cl-find g "c" "knows")))
        (is (equal '(cl-fact-binary knows knows) (of b :role :object)))
        (is (equal '(cl-fact-binary knows)
                   (of b :role :object :current t)))))))

(test related-and-claimed-read-link-claims
  (with-cl-graph (g)
    (cl-seed g)
    (with-transaction (:graph g)
      (retract-claim (cl-find g "c" "knows")))
    (flet ((keys (rows n)
             (sort (mapcar (lambda (r) (cl-thing-id (nth n r))) rows)
                   #'string<)))
      ;; RELATED: current claims.  By relation, by subject, by object.
      (is (equal '("a") (keys (ee-q g "(related ?s \"knows\" ?o)") 0)))
      (is (equal '("b" "b" "c")
                 (keys (ee-q g "(is-a ?s cl-thing)
                                (node-slot-value ?s thing-id \"a\")
                                (related ?s ?r ?o)")
                       2)))
      (is (equal '("a" "a")
                 (keys (ee-q g "(is-a ?o cl-thing)
                                (node-slot-value ?o thing-id \"b\")
                                (related ?s ?r ?o)")
                       1)))
      ;; CLAIMED: history too, with the claim itself.
      (let ((rows (ee-q g "(claimed ?c ?s \"knows\" ?o)")))
        (is (equal '("a" "c") (keys rows 1)))
        (is (every (lambda (r) (typep (first r) 'knows)) rows))))))

(test a-link-claim-is-retracted-and-reopened
  (with-cl-graph (g)
    (cl-seed g)
    (flet ((current ()
             (nth-value 1 (graph-db:count-index-lookup
                           g 'cl-fact
                           '(graph-db.spacetime::relation) "owns"))))
      (is (= 1 (current)))
      (let ((r (with-transaction (:graph g)
                 (retract-claim (cl-find g "a" "owns")))))
        (is-false (claim-current-p (cl-find g "a" "owns")))
        (is (= 0 (current)))
        (with-transaction (:graph g) (reopen-claim r))
        (is-true (claim-current-p (cl-find g "a" "owns")))
        (is (= 1 (current)))))))

(test the-family-scan-and-the-lookup-by-id-take-either-kind
  (with-cl-graph (g)
    (cl-seed g)
    (is (equal '(cl-fact-binary cl-fact-binary cl-fact-unary knows knows
                 owns)
               (cl-classes (map-claims #'identity g 'cl-fact
                                       :collect-p t))))
    (let ((n 0))
      (map-claims (lambda (c) (declare (ignore c)) (incf n)) g 'cl-fact)
      (is (= 6 n)))
    (is (null (map-claims #'identity g 'cl-other :collect-p t)))
    (is-true (claim-family-in-store-p 'cl-fact g))
    (is-false (claim-family-in-store-p 'ee-claim g))))

(test claim-lookup-by-id-takes-either-kind
  "A vertex lookup of an edge claim's id must not be how a reader
tells the kinds apart: with the node cache on it can return the edge
(review focus 2)."
  (dolist (*cl-cache* '(nil t))
    (with-cl-graph (g)
      (cl-seed g)
      (dolist (relation '("knows" "name"))
        (let* ((c (cl-find g "a" relation))
               (again (graph-db.spacetime::%claim-by-id g (id c))))
          (is (eq (class-of c) (class-of again)))
          (is (equal (claim-identity-key c)
                     (claim-identity-key again)))))
      ;; And the readers agree with the cache on as with it off.
      (is (equal '(cl-fact-binary cl-fact-binary cl-fact-unary knows owns)
                 (cl-classes (claims-touching g 'cl-fact :cl-things "a"
                                              :role :subject)))))))

;;; --- validators and audits over link claims ------------------------------

(test the-membership-validator-reads-link-claims
  "A declared membership set over a link relation: a subject holds one
live member, a second is refused, and the audit reads link claims."
  (unwind-protect
       (progn
         (def-disjoint-membership cl-fact :graph-db-claim-link-test
           :relation "knows" :object-namespace :cl-things
           :object-keys ("b" "c") :name cl-knows-one)
         (with-cl-graph (g)
           (cl-things g "a" "b" "c")
           (with-transaction (:graph g) (cl-claim g "a" "knows" "b"))
           (signals membership-disjointness-violation
             (with-transaction (:graph g) (cl-claim g "a" "knows" "c")))
           (multiple-value-bind (violations checked)
               (check-disjoint-memberships g)
             (is (null violations))
             (is (= 1 checked)))))
    (undef-disjoint-membership cl-fact :graph-db-claim-link-test
                               :name cl-knows-one)))

(defun cl-span-claim (g subject object from to)
  "A HOLDS link valid over [FROM, TO), days of December 2026."
  (make-claim 'cl-span :graph g
              :subject-namespace :cl-things :subject-key subject
              :relation "holds" :producer "p" :standing :observed
              :object-namespace :cl-things :object-key object
              :extent (exact-interval (ts 2026 12 from)
                                      (ts 2026 12 to))))

(test the-temporal-validator-reads-link-claims
  "Two periods of one link are two edges between one pair: disjoint
they stand, overlapping the second is refused, and the audit reads
them (review focus 3)."
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (with-transaction (:graph g) (cl-span-claim g "a" "b" 1 4))
      (with-transaction (:graph g) (cl-span-claim g "a" "b" 5 9))
      ;; Both periods are past, so no walk yields them: read past
      ;; the liveness test.
      (is (= 2 (length (graph-db:map-edges
                        #'identity g :collect-p t
                        :from-vertex a :to-vertex b
                        :edge-type 'holds :include-deleted-p t))))
      (signals extent-disjointness-violation
        (with-transaction (:graph g) (cl-span-claim g "a" "b" 8 12)))
      (multiple-value-bind (violations checked)
          (check-extent-disjointness g 'cl-span)
        (is (null violations))
        (is (= 2 checked))))))

(test the-linking-sweep-skips-link-claims
  "The sweep links the vertex claims of a family with links and leaves
its link claims, which are their own edges, alone."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let ((graph-db.spacetime:*link-claims-at-write* nil))
      (with-transaction (:graph g)
        (cl-claim g "a" "exists" nil)
        (cl-claim g "a" "likes" "b")
        (cl-claim g "a" "knows" "b")))
    ;; exists: its subject.  likes: its subject and its object.
    (let ((linked (link-claim-endpoints g :family 'cl-fact)))
      (is (= 3 linked)))
    (let ((linked (link-claim-endpoints g)))
      (is (= 0 linked)))))

;;; --- what a walk sees (design 5.9) ----------------------------------------

(defun cl-walk-seed (g)
  "Things a, b, c.  a knows b, holding.  a knows c, retracted.  a owns
c, an absence.  And of CL-SPAN's HOLDS, by days of December 2026: a to
b over 1-4 and over 5-9, both ended by the 15th; a to c over 10-20,
which covers it; b to c over 20-25, not begun.  => (values a b c)."
  (destructuring-bind (a b c) (cl-things g "a" "b" "c")
    (with-transaction (:graph g)
      (cl-claim g "a" "knows" "b")
      (cl-claim g "a" "knows" "c")
      (cl-claim g "a" "owns" "c" :standing :determined-empty)
      (cl-span-claim g "a" "b" 1 4)
      (cl-span-claim g "a" "b" 5 9)
      (cl-span-claim g "a" "c" 10 20)
      (cl-span-claim g "b" "c" 20 25))
    (with-transaction (:graph g)
      (retract-claim
       (find "c" (claims-touching g 'cl-fact :cl-things "a"
                                  :role :subject :relation "knows")
             :key #'claim-object-key :test #'equal)))
    (values a b c)))

(defmacro cl-on-the-15th (&body body)
  `(let ((*claim-walk-instant* (ts 2026 12 15)))
     ,@body))

(defun cl-ends (g edges)
  "The far ends' keys of EDGES, sorted."
  (sort (mapcar (lambda (e)
                  (cl-thing-id (lookup-vertex (graph-db:to e) :graph g)))
                edges)
        #'string<))

(test claim-holds-p-is-current-present-and-valid-at-the-instant
  (with-cl-graph (g)
    (cl-walk-seed g)
    (flet ((holding (family relation)
             (sort (mapcar #'claim-object-key
                           (remove-if-not
                            #'claim-holds-p
                            (claims-touching g family :cl-things "a"
                                             :role :subject
                                             :relation relation)))
                   #'string<)))
      ;; No extent: no period is claimed, so it holds whenever.
      (is (equal '("b") (holding 'cl-fact "knows")))
      (is (null (holding 'cl-fact "owns")))
      (cl-on-the-15th
        (is (equal '("c") (holding 'cl-span "holds"))))
      (is (equal '("b") (let ((*claim-walk-instant* (ts 2026 12 2)))
                          (holding 'cl-span "holds")))))))

(test a-walk-yields-only-the-links-that-hold
  "Every reader of adjacency reaches a link through the edge's
liveness test, which for a link class also asks that its claim holds:
not retracted, a presence, valid at the instant (design 5.9)."
  (with-cl-graph (g)
    (multiple-value-bind (a b c) (cl-walk-seed g)
      (flet ((node (n) (lookup-vertex (id n) :graph g)))
        (cl-on-the-15th
          (is (equal '("b") (cl-ends g (graph-db:outgoing-edges
                                        (node a) :graph g
                                        :edge-type 'knows))))
          (is (null (graph-db:outgoing-edges (node a) :graph g
                                             :edge-type 'owns)))
          (is (equal '("c") (cl-ends g (graph-db:outgoing-edges
                                        (node a) :graph g
                                        :edge-type 'holds))))
          ;; By the family's link class, and with no type at all.
          (is (equal '("b") (cl-ends g (graph-db:outgoing-edges
                                        (node a) :graph g
                                        :edge-type 'cl-fact-link))))
          (is (equal '("b" "c") (cl-ends g (graph-db:outgoing-edges
                                            (node a) :graph g))))
          (is (= 1 (length (graph-db:incoming-edges
                            (node c) :graph g :edge-type 'holds))))
          (is (= 1 (length (graph-db:map-edges #'identity g :collect-p t
                                               :edge-type 'knows))))
          (is-true (graph-db:edge-exists-p 'knows (node a) (node b)
                                           :graph g))
          (is-false (graph-db:edge-exists-p 'knows (node a) (node c)
                                            :graph g))
          ;; The goal DEF-EDGE generated, and RELATED/3.
          (is (= 1 (length (ee-q g "(knows ?a ?b)"))))
          (is (= 1 (length (ee-q g "(holds ?a ?b)"))))
          (is (null (ee-q g "(owns ?a ?b)")))
          (is (= 1 (length (ee-q g "(related ?s \"holds\" ?o)")))))))))

(test walk-yields-the-period-that-holds
  "Of the periods of one link, a walk yields the one valid at its
instant, and none when none is (review focus 3)."
  (with-cl-graph (g)
    (multiple-value-bind (a b) (cl-walk-seed g)
      (flet ((valid-from (day)
               (let ((*claim-walk-instant* (ts 2026 12 day)))
                 (mapcar (lambda (e)
                           (local-time:timestamp-day
                            (bound-earliest
                             (extent-start (claim-extent e)))))
                         (graph-db:map-edges
                          #'identity g :collect-p t
                          :from-vertex (lookup-vertex (id a) :graph g)
                          :to-vertex (lookup-vertex (id b) :graph g)
                          :edge-type 'holds)))))
        (is (equal '(1) (valid-from 2)))
        (is (equal '(5) (valid-from 7)))
        (is (null (valid-from 15)))))))

(test the-claim-readers-read-past-the-walk
  "History and absences are read through the claim readers, which a
walk's test does not filter."
  (with-cl-graph (g)
    (multiple-value-bind (a) (cl-walk-seed g)
      (cl-on-the-15th
        (is (equal '(knows knows owns)
                   (cl-classes (node-claims (lookup-vertex (id a) :graph g)
                                            :graph g :family 'cl-fact
                                            :role :subject))))
        (is (= 3 (length (map-claims #'identity g 'cl-fact
                                     :collect-p t))))
        (is (= 4 (length (map-claims #'identity g 'cl-span
                                     :collect-p t))))
        (is (= 2 (length (ee-q g "(claimed ?c ?s \"knows\" ?o)"))))))))

(test retracted-link-survives-reopen
  "A retracted link claim is still found by the claim readers and
counted not current after a close, a rebuild of the indexes from the
stored nodes, and an open; and the edge compaction leaves it (review
focus 4)."
  (with-temp-directory (dir)
    (let ((graph-db::*cache-enabled* nil)
          (path (namestring dir)))
      (let ((g (make-graph *cl-graph-name* path :buffer-pool-size 1000)))
        (let ((graph-db:*graph* g)) (cl-walk-seed g))
        (close-graph g))
      (dolist (sidecar '("secondary-indexes.dat" "unique-indexes.dat"
                         "count-indexes.dat"))
        (let ((file (merge-pathnames sidecar dir)))
          (when (probe-file file) (delete-file file))))
      (let ((g (open-graph *cl-graph-name* path :buffer-pool-size 1000)))
        (unwind-protect
             (let ((graph-db:*graph* g))
               (graph-db::compact-edges g)
               (flet ((knows (&rest keys)
                        (sort (mapcar #'claim-object-key
                                      (apply #'claims-touching g 'cl-fact
                                             :cl-things "a"
                                             :role :subject
                                             :relation "knows" keys))
                              #'string<)))
                 (is (equal '("b" "c") (knows)))
                 (is (equal '("b") (knows :current t))))
               (multiple-value-bind (all current)
                   (graph-db:count-index-lookup
                    g 'cl-fact '(graph-db.spacetime::relation) "knows")
                 (is (= 2 all))
                 (is (= 1 current)))
               ;; The identity of the retracted claim is still held.
               (signals graph-db:unique-constraint-violation
                 (with-transaction (:graph g)
                   (cl-claim g "a" "knows" "c"))))
          (ignore-errors (close-graph g))
          (collect-garbage))))))

;;; --- an end that is deleted (design 5.6) ----------------------------------

(test a-vertex-with-link-claims-cannot-be-deleted
  "Any link claim, current or not, keeps both its ends: the engine
hides an edge whose end is deleted and would later collect it."
  (with-cl-graph (g)
    (multiple-value-bind (a b c) (cl-walk-seed g)
      (declare (ignorable b))
      (destructuring-bind (lone) (cl-things g "lone")
        (flet ((deleted-p (n)
                 (handler-case
                     (progn (with-transaction (:graph g)
                              (graph-db:mark-deleted
                               (lookup-vertex (id n) :graph g)))
                            t)
                   (endpoint-has-link-claims () nil))))
          (is-false (deleted-p a))
          ;; c: every link claim at it is retracted, an absence, or of
          ;; a period not now.
          (is-false (deleted-p c))
          (is-true (deleted-p lone))
          (is (= 7 (+ (length (map-claims #'identity g 'cl-fact
                                          :collect-p t))
                      (length (map-claims #'identity g 'cl-span
                                          :collect-p t))))))))))

(test a-vertex-may-go-with-its-link-claims
  "Deleted in the transaction that deletes every link claim at it, a
vertex goes."
  (with-cl-graph (g)
    (destructuring-bind (a b) (cl-things g "a" "b")
      (declare (ignorable b))
      (with-transaction (:graph g) (cl-claim g "a" "knows" "b"))
      (with-transaction (:graph g)
        (delete-claims-by-producer g 'cl-fact "p")
        (graph-db:mark-deleted (lookup-vertex (id a) :graph g)))
      (is (null (graph-db:index-lookup g 'cl-thing '(thing-id) "a"))))))

;;; --- the engine's own passes read past the walk (design 5.9) --------------

(test an-engine-pass-reads-every-link-claim
  "A snapshot, an integrity check, a rebuild or an audit reads edges by
the engine's liveness alone.  A snapshot that walked as a query does
would leave out every link claim that does not hold, and a replay or
a migration from it would lose them without a retraction."
  (with-cl-graph (g)
    (cl-walk-seed g)
    (cl-on-the-15th
      ;; As a walk: two of the seven links hold on the 15th.
      (is (= 2 (length (graph-db:map-edges #'identity g :collect-p t))))
      ;; As an engine pass: all seven.
      (let ((graph-db:*edge-liveness-only* t))
        (is (= 7 (length (graph-db:map-edges #'identity g
                                             :collect-p t)))))
      ;; The snapshot holds three things and seven link claims.
      (let ((count (graph-db:snapshot g)))
        (is (= 10 count))))))

(test a-view-over-a-link-class-is-rebuilt-with-every-link
  "REGENERATE-VIEW fills a view over a link class as the commits did:
a retracted link stays in it."
  (with-cl-graph (g)
    ;; Defined on the open graph, so the commits below fill it.
    (eval '(graph-db:def-view cl-knows-ends :lessp
            (knows :graph-db-claim-link-test)
            (:map (lambda (link)
                    (graph-db:yield (claim-object-key link) nil)))))
    (cl-walk-seed g)
    (flet ((ends ()
             (sort (graph-db:map-view (lambda (key id value)
                                        (declare (ignore id value))
                                        key)
                                      'knows 'cl-knows-ends
                                      :graph g :collect-p t)
                   #'string<)))
      (is (equal '("b" "c") (ends)))
      (graph-db:regenerate-view g 'knows 'cl-knows-ends)
      (is (equal '("b" "c") (ends))))))

(test a-link-constructor-supplies-its-relation-and-asks-for-an-extent
  "A link class's own constructor writes its class's relation when
none is given, and a temporal family's link needs its period as its
other claims do."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let ((own (with-transaction (:graph g)
                 (make-owns :graph g :subject-namespace :cl-things
                            :subject-key "a" :producer "p"
                            :standing :observed
                            :object-namespace :cl-things
                            :object-key "b"))))
      (is (equal "owns" (claim-relation own))))
    (signals missing-claim-identity-component
      (with-transaction (:graph g)
        (make-claim 'cl-span :graph g
                    :subject-namespace :cl-things :subject-key "a"
                    :relation "holds" :producer "p"
                    :standing :observed
                    :object-namespace :cl-things :object-key "b")))))

(test the-link-conditions-report-themselves
  "Each reason has its sentence, and a peer gets a text of its own."
  (flet ((text (c) (princ-to-string c)))
    (dolist (reason '(:family-has-no-links :relation-taken
                      :not-a-relation-name :name-is-another-class))
      (is (search "cannot be a link relation"
                  (text (make-condition 'claim-link-conflict
                                        :family 'cl-fact :name 'x
                                        :reason reason)))))
    (dolist (reason '(:link-relation-as-vertex :relation-mismatch
                      :relation-has-vertex-claims :end-not-live))
      (let ((c (make-condition 'claim-representation-violation
                               :claim nil :relation "knows"
                               :reason reason)))
        (is (search "knows" (text c)))
        (is (search "knows" (graph-db:peer-refusal-text c)))))
    (dolist (reason '(:none :ambiguous))
      (is (search "nobody"
                  (text (make-condition 'unresolved-link-endpoint
                                        :role :object
                                        :namespace :cl-things
                                        :key "nobody"
                                        :reason reason)))))
    (let ((c (make-condition 'endpoint-has-link-claims
                             :node 'a-node :claim 'a-claim)))
      (is (search "cannot be deleted" (text c)))
      (is (stringp (graph-db:peer-refusal-text c))))))

(test the-commit-refusals-are-constraint-violations
  "A refusal that the same write meets again however often it is
retried is a CONSTRAINT-VIOLATION: a peer's push is rejected, not
retried, and a rule run reports it (GH #151)."
  (dolist (c '(claim-representation-violation endpoint-has-link-claims
               membership-disjointness-violation
               extent-disjointness-violation))
    (is (subtypep c 'graph-db:constraint-violation) "~S" c)))

(test a-link-claim-is-not-born-with-a-dead-end
  "The delete guard covers the delete; this is the other side.  A link
written in the transaction that deletes its end, to a node deleted
since the caller resolved it, or to a deleted node handed in, is
refused: its edge would be hidden from every walk and later collected
(design 5.6)."
  (flet ((reason (thunk) (cl-violation-reason thunk)))
    (with-cl-graph (g)
      (destructuring-bind (a b c) (cl-things g "a" "b" "c")
        (declare (ignorable a))
        ;; Created and its end deleted in one transaction.
        (is (eq :end-not-live
                (reason (lambda ()
                          (with-transaction (:graph g)
                            (cl-claim g "a" "knows" "b")
                            (graph-db:mark-deleted
                             (lookup-vertex (id b) :graph g)))))))
        ;; Resolved before the transaction, deleted by another first.
        (let ((stale (lookup-vertex (id c) :graph g)))
          (with-transaction (:graph g)
            (graph-db:mark-deleted (lookup-vertex (id c) :graph g)))
          (is (eq :end-not-live
                  (reason (lambda ()
                            (with-transaction (:graph g)
                              (cl-claim g "a" "knows" "c"
                                        :object-node stale)))))))
        (is (null (claims-touching g 'cl-fact :cl-things "a")))))))

(test a-stored-vertex-claim-of-a-link-relation-can-still-be-retracted
  "A relation declared a link over vertex claims a store already holds
gets no edge there, but the stored claims are still claims: they are
retracted and reopened as before (design 5.4, 5.8)."
  (with-cl-graph (g)
    (cl-things g "a" "b")
    (let ((old (with-transaction (:graph g)
                 (make-cl-fact-binary
                  :graph g :subject-namespace :cl-things :subject-key "a"
                  :relation "afterwards" :producer "p"
                  :standing :observed
                  :object-namespace :cl-things :object-key "b"))))
      (eval '(def-claim-link cl-fact afterwards
              :graph-db-claim-link-test))
      (let ((r (with-transaction (:graph g)
                 (retract-claim (lookup-vertex (id old) :graph g)))))
        (is-false (claim-current-p (lookup-vertex (id old) :graph g)))
        (with-transaction (:graph g) (reopen-claim r))
        (is-true (claim-current-p (lookup-vertex (id old) :graph g))))
      ;; A new vertex claim of it is still refused.
      (is (eq :link-relation-as-vertex
              (cl-violation-reason
               (lambda ()
                 (with-transaction (:graph g)
                   (make-cl-fact-binary
                    :graph g :subject-namespace :cl-things
                    :subject-key "b" :relation "afterwards"
                    :producer "p" :standing :observed
                    :object-namespace :cl-things
                    :object-key "a")))))))))

;;; A link claim whose end is a claim (GH #632; design
;;; docs/superpowers/specs/2026-12-16-edge-ends-design.md, section 6).

(def-claim-link cl-fact rests-on :graph-db-claim-link-test)

(defun cl-cite (g citing cited &rest more)
  "MAKE-CLAIM of CL-FACT: CITING rests on CITED, each a claim, each
named by its identity key alone unless MORE gives the nodes."
  (apply #'make-claim 'cl-fact :graph g
         :subject-namespace :claim
         :subject-key (claim-identity-key citing)
         :relation "rests-on"
         :object-namespace :claim
         :object-key (claim-identity-key cited)
         (append more
                 (unless (getf more :producer) (list :producer "p"))
                 (list :standing :observed))))

(defun cl-two-facts (g)
  "Things a, b, c and two KNOWS between them, committed.  => the two
link claims, read back."
  (cl-things g "a" "b" "c")
  (with-transaction (:graph g)
    (cl-claim g "a" "knows" "b")
    (cl-claim g "b" "knows" "c"))
  (values (cl-find g "a" "knows") (cl-find g "b" "knows")))

(defmacro cl-both-caches (&body body)
  "BODY with the node cache on, then off."
  `(dolist (cached '(t nil))
     (let ((*cl-cache* cached)) ,@body)))

(defun cl-sid (node) (graph-db:string-id (graph-db:id node)))

(test a-link-claim-may-end-at-a-link-claim
  (cl-both-caches
    (with-cl-graph (g)
      (multiple-value-bind (k1 k2) (cl-two-facts g)
        (with-transaction (:graph g) (cl-cite g k2 k1))
        (let ((cite (first (claims-touching
                            g 'cl-fact :claim (claim-identity-key k1)
                            :role :object :relation "rests-on"))))
          (is (typep cite 'rests-on))
          (is (typep cite 'cl-fact-link))
          (is (equalp (graph-db:id k2) (graph-db:from cite)))
          (is (equalp (graph-db:id k1) (graph-db:to cite)))
          (is (= 2 (graph-db:node-rank cite :graph g)))
          (is (string= (cl-sid k1)
                       (cl-sid (claim-endpoint cite :object))))
          (is (string= (cl-sid k2)
                       (cl-sid (claim-endpoint cite :subject))))
          (is (equal (list (cl-sid cite))
                     (mapcar #'cl-sid
                             (graph-db:incoming-edges
                              k1 :graph g :edge-type 'rests-on))))
          (is (equal (list (cl-sid cite))
                     (mapcar #'cl-sid
                             (node-claims k1 :graph g
                                             :relation "rests-on")))))))))

(test a-link-claim-may-end-at-a-vertex-claim
  (cl-both-caches
    (with-cl-graph (g)
      (multiple-value-bind (k1 k2) (cl-two-facts g)
        (declare (ignore k2))
        (with-transaction (:graph g)
          (cl-claim g "a" "label" '(:text . "x")))
        (let ((v (cl-find g "a" "label")))
          (is (typep v 'cl-fact-binary))
          (with-transaction (:graph g) (cl-cite g k1 v))
          (let ((cite (first (graph-db:outgoing-edges
                              k1 :graph g :edge-type 'rests-on))))
            (is (typep cite 'rests-on))
            (is (equalp (graph-db:id v) (graph-db:to cite)))
            (is (string= (cl-sid v)
                         (cl-sid (claim-endpoint cite :object))))))))))

(test a-claim-about-a-claim-about-a-claim
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (with-transaction (:graph g) (cl-cite g k2 k1))
      (let ((cite (first (graph-db:incoming-edges
                          k1 :graph g :edge-type 'rests-on))))
        (with-transaction (:graph g) (cl-cite g cite k1 :producer "q"))
        (let ((top (first (graph-db:outgoing-edges
                           cite :graph g :edge-type 'rests-on))))
          (is (typep top 'rests-on))
          (is (= 3 (graph-db:node-rank top :graph g))))))))

(test a-claim-end-may-be-given-and-is-checked
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (with-transaction (:graph g)
        (cl-cite g k2 k1 :subject-node k2 :object-node k1))
      (is (= 1 (length (graph-db:incoming-edges
                        k1 :graph g :edge-type 'rests-on))))
      ;; The node of another identity, and a node that is no claim.
      (flet ((refusal (node)
               (handler-case
                   (with-transaction (:graph g)
                     (cl-cite g k1 k2 :object-node node))
                 (endpoint-mismatch (c) c))))
        (let ((c (refusal k1)))
          (is (typep c 'endpoint-mismatch))
          (is (eq :key (endpoint-mismatch-reason c))))
        (let ((c (refusal (first (cl-things g "z")))))
          (is (typep c 'endpoint-mismatch))
          (is (eq :not-a-claim (endpoint-mismatch-reason c)))
          (is (search "it is not one" (princ-to-string c)))))
      (is (null (graph-db:incoming-edges k2 :graph g
                                            :edge-type 'rests-on))))))

(test a-link-to-a-claim-that-is-not-there-is-refused
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (declare (ignore k2))
      (let ((c (handler-case
                   (with-transaction (:graph g)
                     (make-claim 'cl-fact :graph g
                                 :subject-namespace :claim
                                 :subject-key (claim-identity-key k1)
                                 :relation "rests-on"
                                 :object-namespace :claim
                                 :object-key "p|cl-things|no|such|claim"
                                 :producer "p" :standing :observed))
                 (unresolved-link-endpoint (c) c))))
        (is (typep c 'unresolved-link-endpoint))
        (is (eq :none (unresolved-link-endpoint-reason c)))
        (is (eq :object (unresolved-link-endpoint-role c))))
      (is (null (graph-db:outgoing-edges k1 :graph g
                                            :edge-type 'rests-on))))))

(test one-identity-in-two-families-is-ambiguous
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (declare (ignore k2))
      (flet ((label (family)
               (make-claim family :graph g
                           :subject-namespace :cl-things
                           :subject-key "a" :relation "label"
                           :object-namespace :text :object-key "x"
                           :producer "p" :standing :observed)))
        (let ((v (with-transaction (:graph g)
                   (label 'cl-other)
                   (label 'cl-fact))))
          (let ((c (handler-case
                       (with-transaction (:graph g) (cl-cite g k1 v))
                     (unresolved-link-endpoint (c) c))))
            (is (typep c 'unresolved-link-endpoint))
            (is (eq :ambiguous (unresolved-link-endpoint-reason c))))
          ;; Given, there is nothing to choose.
          (with-transaction (:graph g)
            (cl-cite g k1 v :object-node
                     (cl-find g "a" "label")))
          (is (= 1 (length (graph-db:outgoing-edges
                            k1 :graph g :edge-type 'rests-on)))))))))

(test a-cited-claim-is-retracted-and-its-citation-stays
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (with-transaction (:graph g) (cl-cite g k2 k1))
      (with-transaction (:graph g) (retract-claim k1))
      (is (= 1 (length (claims-touching
                        g 'cl-fact :claim (claim-identity-key k1)
                        :role :object :relation "rests-on"))))
      (is (= 1 (length (graph-db:incoming-edges
                        (cl-find g "a" "knows") :graph g
                        :edge-type 'rests-on)))))))

(test a-cited-claim-is-not-deleted
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (with-transaction (:graph g) (cl-cite g k2 k1 :producer "q"))
      (signals endpoint-has-link-claims
        (with-transaction (:graph g) (graph-db:mark-deleted k1)))
      ;; Regeneration by delete and insert meets the same refusal.
      (signals endpoint-has-link-claims
        (with-transaction (:graph g)
          (delete-claims-by-producer g 'cl-fact "p")))
      ;; With every claim at it going too, it goes.
      (with-transaction (:graph g)
        (graph-db:mark-deleted
         (first (graph-db:incoming-edges k1 :graph g
                                            :edge-type 'rests-on)))
        (graph-db:mark-deleted k1))
      (is (null (cl-find g "a" "knows"))))))

(test a-vertex-claim-of-a-link-relation-about-a-claim-is-refused
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (is (eq :link-relation-as-vertex
              (cl-violation-reason
               (lambda ()
                 (with-transaction (:graph g)
                   (make-cl-fact-binary
                    :graph g :subject-namespace :claim
                    :subject-key (claim-identity-key k2)
                    :relation "rests-on" :producer "p"
                    :standing :observed
                    :object-namespace :claim
                    :object-key (claim-identity-key k1))))))))))

(defvar *cl-bound* nil "A node for the LISP/2 goal of a test to bind.")

(test the-claim-functors-take-a-claim-as-an-end
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (with-transaction (:graph g) (cl-cite g k2 k1))
      (let ((*cl-bound* k2))
        (is (equal (list (cl-sid k1))
                   (mapcar #'cl-sid
                           (graph-db:select-flat (?o)
                             (graph-db::lisp ?s *cl-bound*)
                             (graph-db::related ?s "rests-on" ?o))))))
      (let ((*cl-bound* k1))
        (is (equal (list (cl-sid k2))
                   (mapcar #'cl-sid
                           (graph-db:select-flat (?s)
                             (graph-db::lisp ?o *cl-bound*)
                             (graph-db::related ?s "rests-on"
                                                ?o)))))))))

(test a-claim-about-a-claim-survives-a-second-start
  (with-cl-graph (g dir)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (with-transaction (:graph g) (cl-cite g k2 k1))
      (let ((key (claim-identity-key k1)))
        (close-graph g)
        (setf g (open-graph *cl-graph-name* (namestring dir)
                            :buffer-pool-size 1000))
        (let* ((graph-db:*graph* g)
               (cite (first (claims-touching
                             g 'cl-fact :claim key :role :object
                             :relation "rests-on"))))
          (is (typep cite 'rests-on))
          (is (string= key (claim-identity-key
                            (claim-endpoint cite :object))))
          (is (eq (class-of cite)
                  (class-of (first (graph-db:incoming-edges
                                    (claim-by-identity-key g key)
                                    :graph g
                                    :edge-type 'rests-on))))))))))

(test a-claim-and-its-citation-in-one-transaction
  (with-cl-graph (g)
    (cl-things g "a" "b" "c")
    (with-transaction (:graph g)
      (let ((k1 (cl-claim g "a" "knows" "b"))
            (k2 (cl-claim g "b" "knows" "c")))
        (cl-cite g k2 k1)))
    (let ((k1 (cl-find g "a" "knows")))
      (is (= 1 (length (graph-db:incoming-edges
                        k1 :graph g :edge-type 'rests-on)))))))

(test claim-by-identity-key-finds-either-kind
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (declare (ignore k2))
      (with-transaction (:graph g)
        (cl-claim g "a" "label" '(:text . "x")))
      (let ((v (cl-find g "a" "label")))
        (is (string= (cl-sid k1)
                     (cl-sid (claim-by-identity-key
                              g (claim-identity-key k1)))))
        (is (string= (cl-sid v)
                     (cl-sid (claim-by-identity-key
                              g (claim-identity-key v)))))
        (is (null (claim-by-identity-key g "not a key")))
        (is (null (claims-by-identity-key
                   g "p|cl-things|no|such|claim")))))))

(test a-key-is-told-from-its-subjects-other-claims
  "One subject and relation, two objects: the index read returns both
claims, and the identity key picks its own."
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (with-transaction (:graph g) (cl-claim g "a" "knows" "c"))
      (is (= 2 (length (claims-touching g 'cl-fact :cl-things "a"
                                        :role :subject
                                        :relation "knows"))))
      (is (equal (list (cl-sid k1))
                 (mapcar #'cl-sid
                         (claims-by-identity-key
                          g (claim-identity-key k1)))))
      ;; So a link to it is not ambiguous.
      (with-transaction (:graph g) (cl-cite g k2 k1))
      (is (= 1 (length (graph-db:incoming-edges
                        k1 :graph g :edge-type 'rests-on)))))))

(test the-claim-functors-refuse-nothing-for-an-end-that-is-no-node
  (with-cl-graph (g)
    (multiple-value-bind (k1 k2) (cl-two-facts g)
      (with-transaction (:graph g) (cl-cite g k2 k1))
      (is (null (graph-db:select-flat (?o)
                  (graph-db::related "no node" "rests-on" ?o))))
      (is (null (graph-db:select-flat (?s)
                  (graph-db::related ?s "rests-on" "no node")))))))
