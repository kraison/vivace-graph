;;;; Membership disjointness -- unit 4b of the ontology epic (GH #157,
;;;; #109): at most one LIVE membership claim per subject within a
;;;; declared set of membership-object keys.
;;;;
;;;; Shaped by the tenant answer on #157: seen from the claim store, the
;;;; disjoint set is a set of VALUES -- class-designator object keys --
;;;; not classes in this store's schema, because a record's class is
;;;; derived per ingest and only expressible as a claim.  Membership is a
;;;; binary claim (subject = the record's external key, object = the
;;;; class designator, one canonical relation); reclassification is
;;;; retract-then-assert in ONE transaction (RETRACT-CLAIM joins it), and
;;;; the commit check evaluates the POST-commit state through the commit
;;;; view, so the retracted sibling does not count and the asserted one
;;;; does.  Runs via GRAPH-DB:*COMMIT-VALIDATORS* -- the substrate cannot
;;;; be named by core.  Design: the 4b addendum in
;;;; docs/superpowers/specs/2026-08-30-disjointness-design.md.

(in-package #:graph-db.spacetime)

(define-condition membership-disjointness-violation
    (graph-db:constraint-violation)
  ((name        :initarg :name        :reader mdv-name)
   (subject-namespace :initarg :subject-namespace
                      :reader mdv-subject-namespace)
   (subject-key  :initarg :subject-key :reader mdv-subject-key)
   (members      :initarg :members     :reader mdv-members))
  (:report
   (lambda (c s)
     (format s "Membership disjointness ~S violated: subject (~S ~S) ~
                would be left with ~D live membership claims:~{ ~S~}.  ~
                Reclassify with RETRACT-CLAIM then the new claim, in one ~
                transaction."
             (mdv-name c) (mdv-subject-namespace c) (mdv-subject-key c)
             (length (mdv-members c)) (mdv-members c)))))

(defmethod graph-db:peer-refusal-text
    ((c membership-disjointness-violation))
  ;; Not MEMBERS: the hub's claims, maybe outside the device's scope
  ;; (GH #584).
  (format nil "Membership disjointness ~S violated: subject (~S ~S) ~
would be left with more than one live membership claim."
          (mdv-name c) (mdv-subject-namespace c) (mdv-subject-key c)))

(defvar *membership-disjointness-metadata* (make-hash-table)
  "graph-name (symbol) -> list of MEMBERSHIP-DISJOINTNESS-SPECs.")

(defstruct (membership-disjointness-spec
            (:conc-name mds-)
            (:constructor make-membership-disjointness-spec))
  claim-class relation object-namespace object-keys graph-name name)

(defun %mds-identity (spec)
  "(CLAIM-CLASS . NAME); :NAME is mandatory, as 4a's specs (note §2)."
  (graph-db::%spec-identity (mds-claim-class spec) nil (mds-name spec)))

(defun register-membership-disjointness-spec (spec)
  "Validate and record SPEC, REPLACING any spec of the same identity."
  (unless (mds-name spec)
    (error "DEF-DISJOINT-MEMBERSHIP on ~S has no :NAME; the name IS the ~
            identity (GH #139, #157)."
           (mds-claim-class spec)))
  (unless (canonical-relation-p (mds-relation spec))
    (error "DEF-DISJOINT-MEMBERSHIP ~S: :RELATION ~S is not a canonical ~
            relation string (GH #160)."
           (mds-name spec) (mds-relation spec)))
  (setf (mds-object-keys spec)
        (sort (remove-duplicates (copy-list (mds-object-keys spec))
                                 :test #'equal)
              #'string<))
  (when (< (length (mds-object-keys spec)) 2)
    (error "DEF-DISJOINT-MEMBERSHIP ~S names fewer than two distinct ~
            object keys." (mds-name spec)))
  (claim-family (mds-claim-class spec))   ; signals on an unknown family
  (let* ((g (mds-graph-name spec))
         (id (%mds-identity spec))
         (existing (gethash g *membership-disjointness-metadata*))
         (hit (find id existing :key #'%mds-identity :test #'equal)))
    (setf (gethash g *membership-disjointness-metadata*)
          (if hit (substitute spec hit existing) (cons spec existing))))
  spec)

(defun unregister-membership-disjointness-spec (claim-class graph-name name)
  (let* ((id (graph-db::%spec-identity claim-class nil name))
         (existing (gethash graph-name *membership-disjointness-metadata*))
         (hit (find id existing :key #'%mds-identity :test #'equal)))
    (when hit
      (setf (gethash graph-name *membership-disjointness-metadata*)
            (remove hit existing))
      t)))

(defmacro def-disjoint-membership (claim-class graph-name
                                   &key relation object-namespace
                                        object-keys name)
  "Declare that a subject holds at most ONE live membership claim of
CLAIM-CLASS's family in GRAPH-NAME whose RELATION and OBJECT-NAMESPACE
match and whose object key is one of OBJECT-KEYS (strings; the set is
canonicalised, so either order is one declaration; :NAME is required and
is the identity).  Enforced at commit through the commit view: a second
live membership is refused with MEMBERSHIP-DISJOINTNESS-VIOLATION, and a
sibling retracted in the SAME transaction does not count -- RETRACT-CLAIM
joins the transaction, so reclassification is one atomic
retract-then-assert (GH #157 4b)."
  `(register-membership-disjointness-spec
    (make-membership-disjointness-spec
     :claim-class ',claim-class
     :relation ,relation
     :object-namespace ,object-namespace
     :object-keys (list ,@object-keys)
     :graph-name ',graph-name
     :name ',name)))

(defmacro undef-disjoint-membership (claim-class graph-name &key name)
  "Withdraw a DEF-DISJOINT-MEMBERSHIP declaration by :NAME.  Warns
SCHEMA-WITHDRAWAL-MATCHED-NOTHING when nothing matches (GH #152)."
  `(graph-db::%withdrawn-p
    (unregister-membership-disjointness-spec ',claim-class ',graph-name
                                             ',name)
    :disjoint-membership ',claim-class ',graph-name ',name nil))

;;; --- Evaluation -----------------------------------------------------------

(defun %membership-claim-p (c spec)
  "True when claim C is a LIVE membership claim of SPEC's set."
  (let ((family (claim-family (mds-claim-class spec))))
    (and (typep c (claim-family-object family))
         (not (graph-db:deleted-p c))
         (equal (mds-relation spec) (claim-relation c))
         (eq (mds-object-namespace spec) (claim-object-namespace c))
         (member (claim-object-key c) (mds-object-keys spec)
                 :test #'equal)
         (claim-current-p c))))

(defun %extents-all-disjoint-p (extents)
  "True when no two of EXTENTS can share an instant, in one pass by
start: each is held against the one so far that may end last, which
must end before it can start (GH #658).  False for a NIL among them,
which makes no statement."
  (flet ((starts (e) (bound-earliest (extent-start e)))
         (ends (e) (bound-latest (extent-end e))))
    (when (every #'identity extents)
      (let ((sorted (sort (copy-list extents)
                          (lambda (a b)
                            (let ((a (starts a)) (b (starts b)))
                              (cond ((eq b :unbounded) nil)
                                    ((eq a :unbounded) t)
                                    (t (local-time:timestamp< a b))))))))
        ;; Once one is disjoint from the next by start, it ends first,
        ;; so the next is the one that may end last.
        (loop for (a b) on sorted
              always (or (null b)
                         (and (not (eq :unbounded (ends a)))
                              (not (eq :unbounded (starts b)))
                              (local-time:timestamp< (ends a)
                                                     (starts b)))))))))

(defun %conflicting-members (members family)
  "The MEMBERS that violate the set: for a temporal FAMILY, every member
whose validity possibly overlaps another's -- disjointness holds PER
INSTANT, so A during [a,b] and B during [c,d] may both be live (GH #296,
design §2.4); otherwise all of them when there is more than one."
  (cond ((null (cdr members)) nil)
        ((not (claim-family-temporal-p family)) members)
        ((%extents-all-disjoint-p (mapcar #'claim-extent members)) nil)
        (t
         (remove-if-not
          (lambda (a)
            (some (lambda (b)
                    (and (not (equalp (graph-db:id a) (graph-db:id b)))
                         (not (extents-disjoint-p (claim-extent a)
                                                  (claim-extent b)))))
                  members))
          members))))

(defun %post-commit-reader (view graph)
  "A function of a FAMILY, a subject's namespace and key, and a RELATION:
those claims as the committing transaction will leave them: the ones it
writes, each under the names it is written with, whatever the store's
index still files it under, and the store's own that it does not write.
A family's writes are sorted once, not walked at each question (GH
#658)."
  (let ((written (make-hash-table :test 'eq))   ; parent -> name -> nodes
        (own (make-hash-table :test 'eq)))      ; node -> true
    (labels ((name (namespace key relation)
               (list key relation namespace))
             (written (parent)
               ;; There is NO shared CLAIM class -- each family's PARENT
               ;; holds the spliced slots -- so membership in the family
               ;; is the test.
               (or (gethash parent written)
                   (let ((table (make-hash-table :test 'equal)))
                     (dolist (w (graph-db:view-writes view))
                       (let ((c (graph-db::node w)))
                         (when (and (typep c parent)
                                    (not (graph-db:deleted-p c)))
                           (setf (gethash c own) t)
                           (push c (gethash
                                    (name (claim-subject-namespace c)
                                          (claim-subject-key c)
                                          (claim-relation c))
                                    table)))))
                     (setf (gethash parent written) table)))))
      (lambda (family namespace key relation)
        (let ((parent (claim-family-parent family)))
          (append (gethash (name namespace key relation) (written parent))
                  (loop for c in (graph-db:index-lookup
                                  graph parent
                                  '(subject-namespace subject-key relation)
                                  (list namespace key relation))
                        for v = (graph-db:view-node view (graph-db:id c))
                        when (and v (not (gethash v own)))
                          collect v)))))))

(defun %validate-membership-disjointness (tx graph)
  "The commit validator (GRAPH-DB:*COMMIT-VALIDATORS*).  For every
written live membership claim of a declared set, the subject must be
left with at most one -- counted over post-commit state (GH #157 4b)."
  (let ((specs (gethash (graph-db:graph-name graph)
                        *membership-disjointness-metadata*)))
    (when specs
      (let ((claims-of (%post-commit-reader
                        (graph-db:make-commit-view graph tx) graph))
            (seen (make-hash-table :test 'equal)))
        (dolist (w (graph-db::writes tx))
          (let ((node (graph-db::node w)))
            ;; %MEMBERSHIP-CLAIM-P checks the family's object class --
            ;; there is no shared CLAIM class to test against -- which
            ;; a binary vertex claim and a link claim both are (GH
            ;; #630).
            (progn
              (dolist (spec specs)
                (when (%membership-claim-p node spec)
                  (let* ((ns (claim-subject-namespace node))
                         (key (claim-subject-key node))
                         (dedupe (list key ns (mds-name spec))))
                    (unless (gethash dedupe seen)
                      (setf (gethash dedupe seen) t)
                      (let* ((family (claim-family
                                      (mds-claim-class spec)))
                             (members
                               (%conflicting-members
                                (remove-if-not
                                 (lambda (c) (%membership-claim-p c spec))
                                 (funcall claims-of family ns key
                                          (mds-relation spec)))
                                family)))
                        (when members
                          (error 'membership-disjointness-violation
                                 :name (mds-name spec)
                                 :subject-namespace ns
                                 :subject-key key
                                 :members
                                 (mapcar #'claim-object-key
                                         members)))))))))))))))

(pushnew '%validate-membership-disjointness graph-db:*commit-validators*)

(defun check-disjoint-memberships (graph)
  "Survey GRAPH's declared membership sets without signalling.  Returns
 (values VIOLATIONS CHECKED SPEC-COUNT); VIOLATIONS are
 (NAME SUBJECT-NS SUBJECT-KEY MEMBER-KEYS) lists -- for a temporal family
only the members that overlap in validity (GH #296).  Zero violations
over zero specs is an unchecked graph, as every audit here."
  (let ((specs (gethash (graph-db:graph-name graph)
                        *membership-disjointness-metadata*))
        (violations '())
        (checked 0))
    (dolist (spec specs)
      (let* ((family (claim-family (mds-claim-class spec)))
             (object (claim-family-object family))
             (by-subject (make-hash-table :test 'equal)))
        ;; Every claim with an object, vertex or link (GH #630).
        (map-claims
         (lambda (c)
           (when (typep c object)
             (incf checked)
             (when (%membership-claim-p c spec)
               (push c (gethash (list (claim-subject-namespace c)
                                      (claim-subject-key c))
                                by-subject)))))
         graph family)
        (maphash (lambda (subject members)
                   (let ((bad (%conflicting-members members family)))
                     (when bad
                       (push (list (mds-name spec)
                                   (first subject) (second subject)
                                   (mapcar #'claim-object-key bad))
                             violations))))
                 by-subject)))
    (values (nreverse violations) checked (length specs))))
