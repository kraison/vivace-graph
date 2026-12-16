;;;; Conditions for graph-db/spacetime's claim and source layers.
;;;;
;;;; The temporal conditions -- SPACETIME-ERROR, INVALID-STANDING,
;;;; INVALID-BOUND, INVALID-EXTENT -- moved to cl-temporal-extent (#159)
;;;; and are inherited through the package's :USE.

(in-package #:graph-db.spacetime)

(define-condition missing-claim-identity-component (spacetime-error)
  ((slot :initarg :slot :reader missing-claim-identity-component-slot))
  (:report (lambda (c s)
             (format s "~S is a claim identity component and may not ~
                        be NIL (design §3.1)."
                     (missing-claim-identity-component-slot c)))))

(define-condition missing-source-facet (spacetime-error)
  ((name :initarg :name :reader missing-source-facet-name)
   (facets :initarg :facets :reader missing-source-facet-facets))
  (:report (lambda (c s)
             (format s "DEF-SOURCE ~S is missing required facets: ~{~S~^, ~}.~
  Every facet must be given; use :NONE to say one does not apply."
                     (missing-source-facet-name c)
                     (missing-source-facet-facets c)))))

(define-condition invalid-source-facet (spacetime-error)
  ((facet :initarg :facet :reader invalid-source-facet-facet)
   (value :initarg :value :reader invalid-source-facet-value)
   (reason :initarg :reason :reader invalid-source-facet-reason))
  (:report (lambda (c s)
             (format s "Bad ~S facet ~S: ~A."
                     (invalid-source-facet-facet c)
                     (invalid-source-facet-value c)
                     (invalid-source-facet-reason c)))))

(define-condition not-a-source (spacetime-error)
  ((class :initarg :class :reader not-a-source-class))
  (:report (lambda (c s)
             (format s "~S was not defined with DEF-SOURCE."
                     (not-a-source-class c)))))

(define-condition unknown-namespace (spacetime-error)
  ((namespace :initarg :namespace :reader unknown-namespace-namespace))
  (:report (lambda (c s)
             (format s "No source class is registered under namespace ~S."
                     (unknown-namespace-namespace c)))))

(define-condition resolution-in-transaction (spacetime-error)
  ((namespace :initarg :namespace :reader resolution-in-transaction-namespace)
   (key :initarg :key :reader resolution-in-transaction-key))
  (:report (lambda (c s)
             (format s "RESOLVE-ENDPOINT ~S/~S was called inside a ~
read-write transaction.  Resolution can cross graphs, and a read-write ~
transaction is single-graph; resolve before opening it."
                     (resolution-in-transaction-namespace c)
                     (resolution-in-transaction-key c)))))

(define-condition ambiguous-endpoint (spacetime-error)
  ((namespace :initarg :namespace :reader ambiguous-endpoint-namespace)
   (key :initarg :key :reader ambiguous-endpoint-key)
   (classes :initarg :classes :reader ambiguous-endpoint-classes))
  (:report (lambda (c s)
             (format s "~S/~S resolves in more than one class: ~{~S~^, ~}.~
  An external key must be unique within its namespace."
                     (ambiguous-endpoint-namespace c)
                     (ambiguous-endpoint-key c)
                     (ambiguous-endpoint-classes c)))))

(define-condition unopened-source-graph (spacetime-error)
  ((class :initarg :class :reader unopened-source-graph-class)
   (graph-name :initarg :graph-name :reader unopened-source-graph-graph-name))
  (:report (lambda (c s)
             (format s "~S's graph ~S is not open; RESOLVE-ENDPOINT cannot ~
  consult it (Finding 4, GH #132 review)."
                     (unopened-source-graph-class c)
                     (unopened-source-graph-graph-name c)))))

(define-condition transaction-extent-immutable (spacetime-error)
  ()
  (:report
   (lambda (c s)
     (declare (ignore c))
     (format s "A claim's transaction extent is written once (GH #148).")))
  (:documentation
   "Signalled when a claim that already carries a transaction extent is
given another.  Accessor-level only; see the design's immutability note."))

(define-condition malformed-claim-identity-key (spacetime-error)
  ((key :initarg :key :reader malformed-claim-identity-key-key))
  (:report (lambda (c s)
             (format s "Not a CLAIM-IDENTITY-KEY: ~s"
                     (malformed-claim-identity-key-key c))))
  (:documentation "SPLIT-CLAIM-IDENTITY-KEY was handed a string that
CLAIM-IDENTITY-KEY cannot have produced (GH #321)."))

(define-condition claim-family-conflict (spacetime-error)
  ((parent :initarg :parent :reader claim-family-conflict-parent)
   (existing :initarg :existing :reader claim-family-conflict-existing)
   (proposed :initarg :proposed :reader claim-family-conflict-proposed))
  (:report (lambda (c s)
             (format s "Claim family ~s is registered with classes ~s; ~
refusing to replace them with ~s"
                     (claim-family-conflict-parent c)
                     (claim-family-conflict-existing c)
                     (claim-family-conflict-proposed c))))
  (:documentation "A DEF-CLAIM-CLASSES for a parent already registered
with different unary/binary classes (GH #323)."))

;;; Edges under claims (GH #369, spec sec.7).

(define-condition endpoint-link-skipped (warning)
  ((claim :initarg :claim :reader endpoint-link-skipped-claim)
   (namespace :initarg :namespace :reader endpoint-link-skipped-namespace)
   (key :initarg :key :reader endpoint-link-skipped-key)
   (classes :initarg :classes :reader endpoint-link-skipped-classes))
  (:report (lambda (c s)
             (format s "Endpoint (~S ~S) has ~D candidate nodes across ~
~S; the claim was written unlinked (GH #369)."
                     (endpoint-link-skipped-namespace c)
                     (endpoint-link-skipped-key c)
                     (length (endpoint-link-skipped-classes c))
                     (endpoint-link-skipped-classes c)))))

(define-condition endpoint-mismatch (spacetime-error)
  ((node :initarg :node :reader endpoint-mismatch-node)
   (namespace :initarg :namespace :reader endpoint-mismatch-namespace)
   (key :initarg :key :reader endpoint-mismatch-key)
   ;; :NOT-A-SOURCE, :NOT-A-CLAIM or :KEY
   (reason :initarg :reason :reader endpoint-mismatch-reason))
  (:report (lambda (c s)
             (format s "~A is not the endpoint (~S ~S): ~A (GH #369)."
                     (endpoint-mismatch-node c)
                     (endpoint-mismatch-namespace c)
                     (endpoint-mismatch-key c)
                     (ecase (endpoint-mismatch-reason c)
                       (:not-a-source
                        "its class is not a registered source of the namespace")
                       (:not-a-claim
                        "the namespace names claims and it is not one")
                       (:key "its identity key is not the claim's"))))))

;;; REGISTER-SOURCE (GH #378).

(define-condition source-store-unknown (spacetime-error)
  ((class :initarg :class :reader source-store-unknown-class))
  (:report (lambda (c s)
             (format s "REGISTER-SOURCE ~S: the class has no default store ~
and no :GRAPH-NAME was given; the contract must name the store its ~
records live in (GH #378)."
                     (source-store-unknown-class c)))))

;;; Claims as edges (GH #630).

(define-condition claim-link-conflict (spacetime-error)
  ((family :initarg :family :reader claim-link-conflict-family)
   (name :initarg :name :reader claim-link-conflict-name)
   ;; :FAMILY-HAS-NO-LINKS, :RELATION-TAKEN, :NOT-A-RELATION-NAME or
   ;; :NAME-IS-ANOTHER-CLASS
   (reason :initarg :reason :reader claim-link-conflict-reason))
  (:report (lambda (c s)
             (format s "~S cannot be a link relation of ~S: ~A (GH #630)."
                     (claim-link-conflict-name c)
                     (claim-link-conflict-family c)
                     (ecase (claim-link-conflict-reason c)
                       (:family-has-no-links
                        "the family was not declared with :LINKS T")
                       (:relation-taken
                        "another class of the family spells that \
relation")
                       (:not-a-relation-name
                        "its name spells no canonical relation")
                       (:name-is-another-class
                        "the name is already a class that is not one \
of this family's links"))))))

(define-condition claim-representation-violation
    (spacetime-error graph-db:constraint-violation)
  ((claim :initarg :claim :reader claim-representation-violation-claim)
   (relation :initarg :relation
             :reader claim-representation-violation-relation)
   ;; :LINK-RELATION-AS-VERTEX, :RELATION-MISMATCH,
   ;; :RELATION-HAS-VERTEX-CLAIMS or :END-NOT-LIVE
   (reason :initarg :reason
           :reader claim-representation-violation-reason))
  (:report (lambda (c s)
             (format s "A claim of relation ~S is stored the wrong way: ~
~A.  A relationship between two things has one representation ~
(GH #630)."
                     (claim-representation-violation-relation c)
                     (ecase (claim-representation-violation-reason c)
                       (:link-relation-as-vertex
                        "the relation is a link and the object is a \
thing, and this is a vertex claim")
                       (:relation-mismatch
                        "this edge's class is not the relation's link \
class")
                       (:relation-has-vertex-claims
                        "the store already holds the relation \
between two things as vertex claims, and this would be its first edge")
                       (:end-not-live
                        "one of this link's ends is not a live node: \
it is deleted, or this transaction deletes it"))))))

(define-condition unresolved-link-endpoint (spacetime-error)
  ((role :initarg :role :reader unresolved-link-endpoint-role)
   (namespace :initarg :namespace
              :reader unresolved-link-endpoint-namespace)
   (key :initarg :key :reader unresolved-link-endpoint-key)
   ;; :NONE or :AMBIGUOUS
   (reason :initarg :reason :reader unresolved-link-endpoint-reason))
  (:report (lambda (c s)
             (format s "A link claim's ~(~A~) (~S ~S) has ~A in the ~
claim's store.  A link is an edge between two nodes: make the node ~
first, or pass the one meant (GH #630)."
                     (unresolved-link-endpoint-role c)
                     (unresolved-link-endpoint-namespace c)
                     (unresolved-link-endpoint-key c)
                     (ecase (unresolved-link-endpoint-reason c)
                       (:none "no node")
                       (:ambiguous "more than one node"))))))

(define-condition endpoint-has-link-claims
    (spacetime-error graph-db:constraint-violation)
  ((node :initarg :node :reader endpoint-has-link-claims-node)
   (claim :initarg :claim :reader endpoint-has-link-claims-claim))
  (:report (lambda (c s)
             (format s "~A cannot be deleted: it is an end of the link ~
claim ~A, and of any others like it.  An edge whose end is deleted is ~
hidden and later collected, which would lose the claim without ~
retracting it.  Say the thing is gone with a claim, and keep its node ~
(GH #630)."
                     (endpoint-has-link-claims-node c)
                     (endpoint-has-link-claims-claim c)))))
