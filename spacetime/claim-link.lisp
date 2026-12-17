;;;; A claim between two nodes, stored as the edge between them (GH #630).
;;;; Design: docs/superpowers/specs/2026-12-14-claims-as-edges-design.md.
;;;;
;;;; A family declared with :LINKS T has a link edge class; each link
;;;; relation is an edge class under it, NAMED BY THE RELATION, in any
;;;; package.  That name is the only record that the relation is a
;;;; link (section 5.2).

(in-package #:graph-db.spacetime)

(defun %link-families ()
  "Every registered family that has a link class."
  (loop for f being the hash-values of *claim-families*
        when (claim-family-link f) collect f))

;;; ---------------------------------------------------------------------------
;;; Which relations are links (section 5.2)
;;; ---------------------------------------------------------------------------

(defun claim-link-relation (class)
  "The relation a link class CLASS (a name) is written for: its own
name, downcased."
  (string-downcase (symbol-name class)))

(defun claim-link-class (family relation)
  "The edge class FAMILY's claims of RELATION are stored as, or NIL when
RELATION is not a link of FAMILY (a parent name or a CLAIM-FAMILY).
Read from the class hierarchy alone: the class under the family's
link class whose name spells RELATION, whatever its package.  So a
link declared at run time is one again as soon as the schema manifest
has restored its class -- and its MAKE-<NAME> is this file's again,
which is checked here."
  (let* ((family (%family family))
         (link (claim-family-link family)))
    (when (and link (stringp relation))
      (let ((name (%link-class-spelling link relation)))
        (and name (%ensure-link-constructor family name))))))

(defun %link-class-spelling (link relation)
  "The name of the class under LINK (a link class's name) that spells
RELATION, or NIL.  STRING-EQUAL: CLAIM-LINK-RELATION downcases.  Only
a class its name still names counts: a redefined or unnamed one
lingers among the subclasses."
  (dolist (class (graph-db::find-all-subclasses (find-class link)))
    (let ((name (class-name class)))
      (when (and (string-equal relation (symbol-name name))
                 (eq class (find-class name nil)))
        (return name)))))

(defun claim-link-classes (family)
  "The names of FAMILY's link classes, each a declared link relation."
  (let* ((family (%family family))
         (link (claim-family-link family)))
    (when link
      (sort (loop for class in (graph-db::find-all-subclasses
                                (find-class link))
                  for name = (class-name class)
                  when (eq class (find-class name nil))
                    collect name)
            #'string< :key #'symbol-name))))

(defun %check-claim-link (family name)
  "Signal CLAIM-LINK-CONFLICT unless NAME can be a link class of FAMILY
(a parent name): FAMILY has a link class, NAME spells a canonical
relation that no other class of the family spells, and NAME is not
already a class that is something else."
  (let* ((fam (claim-family family))
         (link (claim-family-link fam)))
    (flet ((refuse (reason)
             (error 'claim-link-conflict :family family :name name
                                         :reason reason)))
      (unless link (refuse :family-has-no-links))
      (unless (canonical-relation-p (claim-link-relation name))
        (refuse :not-a-relation-name))
      (let ((taken (%link-class-spelling
                    link (claim-link-relation name))))
        (when (and taken (not (eq taken name)))
          (refuse :relation-taken)))
      (when (and (find-class name nil) (not (subtypep name link)))
        (refuse :name-is-another-class))
      (when (eq name link) (refuse :name-is-another-class))
      name)))

(defmacro def-claim-link (family name graph-name &key slots)
  "Declare that FAMILY's claims of the relation NAME spells are stored
as edges: defines NAME as an edge class under the family's link class
in GRAPH-NAME, the store the family was declared for.  SLOTS are the
relation's own properties.  NAME may be in any package; the relation
is its name downcased, and one class of the family spells it (design
5.2).  FAMILY must have been declared with :LINKS T.

GRAPH-NAME is asked for, as every declaration here asks: a macro
cannot read the family's registration at compile time."
  (let ((link (intern (format nil "~A-LINK" family)
                      (symbol-package family))))
    `(progn
       (%check-claim-link ',family ',name)
       (graph-db:def-edge ,name (,link) ,slots ,graph-name
         :keep-revisions ,(1- (expt 2 32)))
       (%ensure-link-constructor (claim-family ',family) ',name))))

(defun create-claim-link (family name &key slots)
  "DEF-CLAIM-LINK's run-time twin, as CREATE-EDGE-TYPE twins DEF-EDGE:
NAME is a symbol of any package.  The type is written to the schema
manifest; MATERIALIZE-SCHEMA restores the class, and with it the
relation's being a link.  Returns NAME."
  (%check-claim-link family name)
  (let ((fam (claim-family family)))
    (graph-db:create-edge-type
     name slots
     :parents (list (claim-family-link fam))
     :default-store (graph-db::node-type-graph-name
                     (graph-db::%find-registered-node-type
                      (claim-family-unary fam) :vertex))
     :keep-revisions (1- (expt 2 32)))
    (%ensure-link-constructor fam name)))

;;; ---------------------------------------------------------------------------
;;; Writing (section 5.3)
;;; ---------------------------------------------------------------------------

(defun %class-constructor (class)
  "The MAKE-<CLASS> function, interned where CLASS is.  From
SYMBOL-NAME, not FORMAT: ~A on a symbol follows *PRINT-CASE*."
  (fdefinition (intern (concatenate 'string "MAKE-" (symbol-name class))
                       (symbol-package class))))

(defun %claim-p (node)
  "True when NODE is a claim of some registered family."
  (loop for family being the hash-values of *claim-families*
          thereis (typep node (claim-family-parent family))))

(defun %link-end (graph role namespace key given creates)
  "The one node a link claim's ROLE end is: GIVEN, verified against
NAMESPACE and KEY, else the single source node of them in GRAPH or in
CREATES, the open transaction's own.  None or several signals
UNRESOLVED-LINK-ENDPOINT: a link never falls back to a vertex claim.
An end in :CLAIM is a claim, a vertex or an edge, and KEY its identity
key (GH #632)."
  (let ((candidates
          (cond ((not (eq namespace :claim))
                 (if given
                     (return-from %link-end
                       (%verify-endpoint-node given namespace key))
                     (%same-store-candidates graph namespace key
                                             creates)))
                ((null given) (claims-by-identity-key graph key))
                ((not (%claim-p given))
                 (error 'endpoint-mismatch
                        :node given :namespace namespace :key key
                        :reason :not-a-claim))
                ((not (string= key (claim-identity-key given)))
                 (error 'endpoint-mismatch
                        :node given :namespace namespace :key key
                        :reason :key))
                (t (list given)))))
    (when (or (null candidates) (cdr candidates))
      (error 'unresolved-link-endpoint
             :role role :namespace namespace :key key
             :reason (if candidates :ambiguous :none)))
    (first candidates)))

(defun %make-link-claim (family class args)
  "Make the link claim ARGS describe, an edge of CLASS from its
subject's node to its object's: what a link class's MAKE-<NAME> does.
ARGS are MAKE-<FAMILY>-BINARY's, with :SUBJECT-NODE and :OBJECT-NODE
for ends the caller holds; an end in another store must be given.
:PRODUCER-NODE supplies a producer record in the claim's store (#646).
:RELATION defaults to the class's own.  Must run inside the caller's
transaction."
  (when (or (%plist-key-p args :from) (%plist-key-p args :to))
    (error "~S takes :SUBJECT-NODE and :OBJECT-NODE, not :FROM and :TO: ~
a link claim's ends follow from its names (GH #630)." class))
  (let ((args (if (getf args :relation)
                  args
                  (list* :relation (claim-link-relation class) args))))
    (%check-claim-identity args (append +claim-identity-slots+
                                        +claim-object-identity-slots+))
    (let* ((subject-node (getf args :subject-node))
           (object-node (getf args :object-node))
           (producer-node (getf args :producer-node))
           (graph (graph-db::%default-store-graph
                   class
                   (graph-db::node-type-graph-name
                    (graph-db::%find-registered-node-type class :edge))
                   (getf args :graph)))
           (args (%strip-endpoint-node-args
                  (%claim-encode-extent-arg args))))
      (when (and (claim-family-temporal-p family)
                 (null (getf args :extent-sexp)))
        (error 'missing-claim-identity-component :slot :extent))
      (check-standing (getf args :standing))
      (let* ((args (%claim-encode-version-stamp
                    (%claim-encode-transaction-arg args)))
             (creates (%transaction-creates))
             (from (%link-end graph :subject
                              (getf args :subject-namespace)
                              (getf args :subject-key)
                              subject-node creates))
             (to (%link-end graph :object
                            (getf args :object-namespace)
                            (getf args :object-key)
                            object-node creates))
             (claim (graph-db::make-edge
                     (graph-db::node-type-id
                      (graph-db::%ensure-type-in-store class :edge graph))
                     (graph-db:id from) (graph-db:id to) (getf args :weight)
                     (graph-db::%collect-constructor-slots class args)
                     :id (getf args :id) :revision (getf args :revision)
                     :deleted-p (getf args :deleted-p) :graph graph)))
        (when (claim-family-producer-links family)
          (%link-producer claim graph producer-node creates))
        claim))))

(defvar *link-constructors* (make-hash-table :test 'eq)
  "Link class name -> the function this file put under its MAKE-<NAME>.
A type installed again (redefined, or restored from the schema
manifest) gets the generated constructor back; this is how that is
noticed.")

(defun %ensure-link-constructor (family class)
  "Put %MAKE-LINK-CLAIM under CLASS's MAKE-<NAME> unless it is there."
  (let ((ctor (intern (concatenate 'string "MAKE-" (symbol-name class))
                      (symbol-package class))))
    (unless (and (fboundp ctor)
                 (eq (fdefinition ctor)
                     (gethash class *link-constructors*)))
      (let ((parent (claim-family-parent family)))
        (setf (gethash class *link-constructors*)
              (setf (fdefinition ctor)
                    (lambda (&rest args)
                      (%make-link-claim (claim-family parent) class
                                        args))))))
    class))

(defun %thing-namespace-p (namespace)
  "True when NAMESPACE has a registered source, or is :CLAIM: a
claim's end there is a thing or a claim, which has a node, and not a
value (GH #632)."
  (and namespace
       (or (eq namespace :claim)
           (gethash namespace *namespace-sources*))
       t))

(defun make-claim (family &rest args)
  "Make a claim of FAMILY (a parent name or a CLAIM-FAMILY) from ARGS,
stored as its relation and its object say: a link relation whose
object is a thing as an edge between its ends' nodes; any other as a
unary or binary vertex claim -- binary when ARGS name an object.  The
object is a thing when its namespace has a registered source, or
:OBJECT-NODE is given.  ARGS as MAKE-<FAMILY>-BINARY takes them.  The
one constructor a caller needs who does not know, or care, which
relations are links (design 5.3, 5.4)."
  (let* ((family (%family family))
         (class (and (or (getf args :object-node)
                         (%thing-namespace-p
                          (getf args :object-namespace)))
                     (claim-link-class family (getf args :relation)))))
    (cond (class (%make-link-claim family class args))
          ((or (getf args :object-namespace) (getf args :object-key))
           (apply (%class-constructor (claim-family-binary family))
                  args))
          (t (apply (%class-constructor (claim-family-unary family))
                    args)))))

;;; ---------------------------------------------------------------------------
;;; One representation per relation (section 5.4), kept at commit
;;; ---------------------------------------------------------------------------

(defvar *link-ends-in-use* (make-hash-table :test 'eq)
  "GRAPH -> the (link class . object namespace) pairs seen to have an
edge in it: the one-time answer to \"is this the store's first edge of
the class to a thing of that namespace?\".  Keyed by the graph object,
as *SWEEP-LOCKS* is.")
(defvar *link-ends-in-use-lock*
  (bt:make-lock "claim link ends in use"))

(defun %link-end-in-use-p (graph class namespace)
  "True when GRAPH holds a committed edge of CLASS whose object is in
NAMESPACE.  Remembered once true; until then the class's edges are
read, which is every one of them when none is of NAMESPACE."
  (let ((pair (cons class namespace)))
    (or (bt:with-lock-held (*link-ends-in-use-lock*)
          (member pair (gethash graph *link-ends-in-use*)
                  :test #'equal))
        (when (block probe
                (graph-db:map-edges
                 (lambda (e)
                   (when (eq namespace (claim-object-namespace e))
                     (return-from probe t)))
                 graph :edge-type class
                       :include-subclasses-p nil
                       :include-deleted-p t
                       :record-reads nil)
                nil)
          (bt:with-lock-held (*link-ends-in-use-lock*)
            (pushnew pair (gethash graph *link-ends-in-use*)
                     :test #'equal))
          t))))

(defvar *migrating-link-classes* nil
  "Link classes whose creates are exempted from :RELATION-HAS-VERTEX-CLAIMS
while store migration moves a relation's claims (GH #636).")

(defun %gone-end-p (graph claim role)
  "True when CLAIM's ROLE end (:SUBJECT or :OBJECT) existed and is gone
(GH #636, answer 6): a :CLAIM key with no live claim, or a thing with
no live node whose SUBJECT-OF or OBJECT-OF edge from CLAIM ends at a
deleted vertex.  An end never made, or deleted before CLAIM was ever
linked to it, is not gone: the move refuses it (answer 3)."
  (multiple-value-bind (namespace key)
      (if (eq role :subject)
          (values (claim-subject-namespace claim) (claim-subject-key claim))
          (values (claim-object-namespace claim) (claim-object-key claim)))
    (cond ((eq namespace :claim)
           (notany (lambda (c) (not (graph-db:deleted-p c)))
                   (claims-by-identity-key graph key)))
          ;; The identity index drops a deleted node: a live hit means
          ;; the end is there, none means never made or deleted.
          ((some (lambda (n) (not (graph-db:deleted-p n)))
                 (%same-store-candidates graph namespace key nil))
           nil)
          (t
           (some (lambda (e)
                   (let ((v (graph-db:lookup-vertex (graph-db:to e)
                                                    :graph graph)))
                     (and v (graph-db:deleted-p v))))
                 (graph-db:outgoing-edges
                  claim :graph graph
                  :edge-type (if (eq role :subject) 'subject-of 'object-of)
                  :include-deleted-p t))))))

(defun %relation-held-as-vertices-p (graph family relation namespace)
  "True when GRAPH holds a committed binary vertex claim of FAMILY
under RELATION whose object is in NAMESPACE and neither of whose ends
is gone (%GONE-END-P): that relationship stored the other way.  A unary
claim, a value under the same name, and a claim whose end is gone are
not.
Reads the relation's claims once; asked once per store, link class and
object namespace."
  (let ((parent (claim-family-parent family))
        (binary (claim-family-binary family)))
    (and (plusp (graph-db:count-index-lookup
                 graph parent '(relation) relation))
         (some (lambda (c)
                 (and (typep c binary)
                      (eq namespace (claim-object-namespace c))
                      (not (%gone-end-p graph c :subject))
                      (not (%gone-end-p graph c :object))))
               (claims-by-relation graph parent relation)))))

(defun %write-fates (tx)
  "ID -> :DELETED or :WRITTEN for every node TX writes: what the
transaction does to a node a link claim it creates ends at.  One pass
over the writes, made once per commit that creates a link."
  (let ((fates (make-hash-table :test 'equalp)))
    (dolist (w (graph-db::writes tx) fates)
      (let ((id (graph-db:id (graph-db::node w))))
        (setf (gethash id fates)
              (if (or (typep w 'graph-db::tx-delete)
                      (eq (gethash id fates) :deleted))
                  :deleted
                  :written))))))

(defun %link-end-live-p (graph id fates)
  "True when ID, an end of a link claim being created in GRAPH, will
be a live vertex once the transaction commits: one it creates and does
not delete (FATES, %WRITE-FATES), or a committed, undeleted one it
does not delete.  An id of another store is taken as live: it cannot
be checked from here (design 5.6)."
  (let ((tag (graph-db::id-store-tag id)))
    (if (and tag (not (eql tag (graph-db::store-id graph))))
        t
        (case (gethash id fates)
          (:deleted nil)
          (:written t)
          ;; A vertex, or for an end in :CLAIM maybe an edge.
          (t (let ((v (graph-db:lookup-edge-end id :graph graph)))
               (and v (not (graph-db:deleted-p v)))))))))

(defun %representation-violation (w node family graph fates)
  "The reason NODE, a claim of FAMILY that the write W puts in GRAPH,
is stored the wrong way for its relation, or NIL.  FATES is a function
of no arguments giving the transaction's %WRITE-FATES."
  (let ((relation (claim-relation node))
        (link (claim-family-link family))
        (creating (typep w 'graph-db::tx-create)))
    (cond ((typep node link)
           (let ((class (class-name (class-of node))))
             (cond ((or (eq class link)
                        (not (equal relation (claim-link-relation class))))
                    :relation-mismatch)
                   ((not creating) nil)
                   ((let ((fates (funcall fates)))
                      (not (and (%link-end-live-p
                                 graph (graph-db:from node) fates)
                                (%link-end-live-p
                                 graph (graph-db:to node) fates))))
                    :end-not-live)
                   ((let ((namespace (claim-object-namespace node)))
                      (and (not (member class *migrating-link-classes*
                                        :test #'eq))
                           (not (%link-end-in-use-p graph class
                                                    namespace))
                           (%relation-held-as-vertices-p
                            graph family relation namespace)))
                    :relation-has-vertex-claims))))
          ;; A NEW vertex claim of a link relation between two things,
          ;; or one moved to it.  A value under the same name is a
          ;; property (5.4); a stored one, from before the relation
          ;; was declared a link, is still retracted and reopened
          ;; (5.8).
          ((and (typep node (claim-family-binary family))
                (%thing-namespace-p (claim-object-namespace node))
                (claim-link-class family relation)
                (or creating
                    (not (equal relation
                                (claim-relation
                                 (graph-db::old-node w))))))
           :link-relation-as-vertex))))

(defvar *representation-checks-off* nil
  "Test-only: true turns %VALIDATE-CLAIM-REPRESENTATION off, so a test
can write a store's old form in the image that moves it (GH #636).")

(defun %validate-claim-representation (tx graph)
  "The commit validator (GRAPH-DB:*COMMIT-VALIDATORS*): a relation
between two things is stored one way.  A new binary vertex claim of a
link relation whose object is a thing is refused; so is a link edge
whose relation is not its class's, one created with an end that is
not a live node, and the first edge of a link class to a thing of a
namespace, in a store that already holds that relation to things of
that namespace as vertex claims (design 5.4, 5.6)."
  (let ((families (%link-families))
        (fates nil))
    (when (and families (not *representation-checks-off*))
      (dolist (w (graph-db::writes tx))
        (unless (typep w 'graph-db::tx-delete)
          (let* ((node (graph-db::node w))
                 (family (find-if
                          (lambda (f)
                            (typep node (claim-family-object f)))
                          families)))
            (when family
              (let ((reason (%representation-violation
                             w node family graph
                             (lambda ()
                               (or fates
                                   (setf fates (%write-fates tx)))))))
                (when reason
                  (error 'claim-representation-violation
                         :claim node :relation (claim-relation node)
                         :reason reason))))))))))

(pushnew '%validate-claim-representation graph-db:*commit-validators*)

(defmethod graph-db:peer-refusal-text
    ((c claim-representation-violation))
  (format nil "A claim of relation ~S is stored the wrong way (~(~A~))."
          (claim-representation-violation-relation c)
          (claim-representation-violation-reason c)))

;;; ---------------------------------------------------------------------------
;;; What a walk sees (section 5.9)
;;; ---------------------------------------------------------------------------

(defvar *claim-walk-instant* nil
  "The instant a walk along a link edge tests the claim's validity at:
NIL for the present, else a TIMESTAMP.  A rule evaluated as of an
instant binds it.")

(defun claim-holds-p (claim &optional (instant *claim-walk-instant*))
  "True when CLAIM holds at INSTANT (a TIMESTAMP; NIL, the present): it
is current, that is not retracted; its standing is a presence; and its
validity possibly covers INSTANT.  A claim with no extent claims no
period and holds whenever.  What ACTIVE-EDGE-P asks of a link claim, so
every reader of adjacency agrees on it (design 5.9)."
  (and (claim-current-p claim)
       (standing-present-p (claim-standing claim))
       (let ((extent (claim-extent claim)))
         (or (null extent)
             (not (extents-disjoint-p
                   extent
                   (make-instant
                    (exact-bound (or instant (local-time:now))))))))))

;;; ---------------------------------------------------------------------------
;;; An end that is deleted (section 5.6)
;;; ---------------------------------------------------------------------------

(defun %link-claim-at (graph vertex links going)
  "A link claim of LINKS (edge class names) in GRAPH that ends at
VERTEX and is not in GOING, a table of ids; NIL when there is none.
Read past the walk's test: a retracted claim counts."
  (dolist (direction '(:out :in))
    (graph-db:map-edges
     (lambda (e)
       (unless (or (graph-db:deleted-p e)
                   (gethash (graph-db:id e) going))
         (return-from %link-claim-at e)))
     graph :vertex vertex :direction direction
           :include-edge-types links :include-deleted-p t
           :record-reads nil)))

(defun %validate-link-endpoints-kept (tx graph)
  "The commit validator (GRAPH-DB:*COMMIT-VALIDATORS*): a node that
is an end of a link claim, current or not, cannot be deleted, unless
the same transaction deletes every such claim (design 5.6).  A vertex,
or a link claim that another link claim ends at (GH #632); no other
edge is an end of one, so no other delete pays for the look."
  (let ((links (loop for f in (%link-families)
                     collect (claim-family-link f))))
    (when links
      (let ((going nil))
        (dolist (w (graph-db::writes tx))
          (let ((node (graph-db::node w)))
            (when (and (typep w 'graph-db::tx-delete)
                       (or (typep node 'graph-db:vertex)
                           (some (lambda (link) (typep node link))
                                 links)))
              (unless going
                (setf going (make-hash-table :test 'equalp))
                (dolist (d (graph-db::writes tx))
                  (when (and (typep d 'graph-db::tx-delete)
                             (typep (graph-db::node d) 'graph-db:edge))
                    (setf (gethash (graph-db:id (graph-db::node d))
                                   going)
                          t))))
              (let ((claim (%link-claim-at graph node links going)))
                (when claim
                  (error 'endpoint-has-link-claims
                         :node node :claim claim))))))))))

(pushnew '%validate-link-endpoints-kept graph-db:*commit-validators*)

(defmethod graph-db:peer-refusal-text ((c endpoint-has-link-claims))
  "A node that is an end of a link claim cannot be deleted.")
