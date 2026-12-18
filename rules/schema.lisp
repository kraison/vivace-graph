;;;; rules/schema.lisp -- the rule record and the derivation family, per
;;;; store (spec §5, §9; GH #331).

(in-package #:graph-db.rules)

(defmacro def-rules-schema (graph-name)
  "Declare in the store GRAPH-NAME the RULE record (spec §5), the
DERIVATION provenance family (spec §9), the PRODUCTION record and the
FIRING family (forward-rules design §7).  Both are per store, as every
DEF-VERTEX is, so a store that holds rules evaluates this once beside
its own schema; GRAPH-NAME is the literal keyword DEF-CLAIM-CLASSES
takes.  One RULE per NAME: the identity facet's uniqueness is the
mechanism (ruling P1); a new version is COPY, SETF RULE-VERSION, SAVE.
NAME and VERSION are canonical strings ([a-z0-9-]+), FAMILY the parent
class's name as a string, HEAD and BODY guarded Prolog text."
  (check-type graph-name keyword)
  `(progn
     (graph-db.spacetime:def-source rule ,graph-name
         ((name :type string :accessor rule-name
                :check graph-db.spacetime:canonical-relation-p)
          (version :type string :accessor rule-version
                   :check graph-db.spacetime:canonical-relation-p)
          (family :type string :accessor rule-family)
          (head :type string :accessor rule-head)
          (body :type string :accessor rule-body)
          (extent-policy :initform :premises :accessor rule-extent-policy)
          (valid-from :type (or string null) :initform nil
                      :accessor rule-valid-from)
          (valid-to :type (or string null) :initform nil
                    :accessor rule-valid-to)
          (enabled :initform t :accessor rule-enabled))
       :identity (:namespace :rule :key-slot name)
       :space :none
       :time :none
       :attribution :none
       :sensitivity (:class :internal)
       :registration :none
       :indexed-text (:text-fn rule-body))
     (graph-db:def-value-constraint rule extent-policy ,graph-name
       :one-of '(:premises :none :stated) :required t
       :name rule-extent-policy)
     (graph-db.spacetime:def-producer-namespace "rule" :rule)
     (graph-db.spacetime:def-producer-namespace "production" :production)
     (graph-db.spacetime:def-claim-classes derivation ,graph-name
       :links t :producer-links nil)
     (graph-db.spacetime:def-claim-link derivation derived-from ,graph-name)
     ;; Productions (forward-rules design §7): the record, and the
     ;; FIRING family their instantiations are recorded in.
     (graph-db.spacetime:def-source production ,graph-name
         ((name :type string :accessor production-name
                :check graph-db.spacetime:canonical-relation-p)
          (version :type string :accessor production-version
                   :check graph-db.spacetime:canonical-relation-p)
          (family :type string :accessor production-family)
          (body :type string :accessor production-body)
          (salience :initform 0 :accessor production-salience)
          (writes :initform '() :accessor production-writes)
          (action :type string :accessor production-action))
       :identity (:namespace :production :key-slot name)
       :space :none
       :time :none
       :attribution :none
       :sensitivity (:class :internal)
       :registration :none
       :indexed-text (:text-fn production-body))
     (graph-db.spacetime:def-claim-classes firing ,graph-name)
     (%install-rule-text-coercions)
     ',graph-name))

(defvar *rule-text-setters* nil
  "T once the RULE and PRODUCTION records' setters take Lisp forms.")

(defun %coerce-text-arguments (args keys)
  "Keyword argument list ARGS with the values of KEYS as RULE-TEXT."
  (loop for (key value) on args by #'cddr
        nconc (list key (if (member key keys) (rule-text value) value))))

(defun %install-rule-text-coercions ()
  "Let the RULE and PRODUCTION records take Lisp forms for their text,
storing RULE-TEXT of them (#531).  A store's DEF-RULES-SCHEMA defines
MAKE-RULE and MAKE-PRODUCTION afresh, so each is wrapped every time;
the setters' methods, once the classes exist."
  (flet ((wrap (name keys)
           (let ((make (fdefinition name)))
             (setf (fdefinition name)
                   (lambda (&rest args)
                     (apply make (%coerce-text-arguments args keys)))))))
    (wrap 'make-rule '(:head :body))
    (wrap 'make-production '(:body)))
  (unless *rule-text-setters*
    (eval
     '(progn
       (defmethod (setf rule-head) :around (new (record rule))
         (call-next-method (rule-text new) record))
       (defmethod (setf rule-body) :around (new (record rule))
         (call-next-method (rule-text new) record))
       (defmethod (setf production-body) :around (new (record production))
         (call-next-method (rule-text new) record))))
    (setf *rule-text-setters* t)))

(pushnew 'derivation graph-db.spacetime:*migration-excluded-families*)
