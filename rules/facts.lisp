;;;; rules/facts.lisp -- claims as Prolog facts (spec §4, GH #330).
;;;;
;;;; Homed in GRAPH-DB, not GRAPH-DB.RULES: DEF-GLOBAL-PROLOG-FUNCTOR
;;;; exports from *PACKAGE*, and MAKE-FUNCTOR-SYMBOL resolves a goal head
;;;; in its own package and then in GRAPH-DB -- so a raw SELECT written in
;;;; any package resolves these.  Declared deviation from spec §3;
;;;; docs/rules.md.  Generators follow FIND-BY-SLOT/4's trail discipline
;;;; (index.lisp).

(in-package #:graph-db)

;;; The claim indexes DEF-CLAIM-CLASSES declares (spacetime/claim.lisp).
;;; INDEX-LOOKUP matches a slot-name list with EQUAL, i.e. EQ per symbol,
;;; so these must be GRAPH-DB.SPACETIME's symbols and not same-named ones
;;; read here; the slots are not exported, hence "::".

(defparameter +claim-subject-index-slots+
  '(graph-db.spacetime::subject-namespace graph-db.spacetime::subject-key))

(defparameter +claim-subject-relation-index-slots+
  '(graph-db.spacetime::subject-namespace graph-db.spacetime::subject-key
    graph-db.spacetime::relation))

(defparameter +claim-object-index-slots+
  '(graph-db.spacetime::object-namespace graph-db.spacetime::object-key))

(defparameter +claim-producer-index-slots+
  '(graph-db.spacetime::producer))

(defparameter +claim-validity-index-slots+
  '(graph-db.spacetime::subject-namespace graph-db.spacetime::relation
    graph-db.spacetime::transaction-extent-sexp
    graph-db.spacetime::extent-sexp graph-db.spacetime::subject-key))

(defvar *claim-scope* nil
  "The stores CLAIM/7 and CLAIM-PRODUCER/2 read, own store first, or NIL
for *GRAPH* alone (spec §10, GH #332).  RUN-RULE binds it for a body's
evaluation; a Lisp caller may bind it around a SELECT.  Trap: inside a
read-write transaction every read of another store is the engine's
CROSS-GRAPH-TRANSACTION-ERROR (GH #53) -- bind it outside one.")

(defvar *validity-closed-cap* 10000
  "The most distinct CLAIM-VALIDITY tuples CLAIM-CURRENT-VALID/10's
validity route collects as its closed set, over every store in scope;
past it the route falls back to CLAIM-AFTER/9's (GH #499, design §2).")

(defvar *rule-delta* nil
  "NIL, or an EQUAL hash table relation -> list of claim nodes: the
claims a fixpoint round derived new, which RULE-DELTA/2 generates for
the next round (GH #333).  Bound by RUN-RULES around a recursive
stratum; never by a query.")

(defvar *claim-exclude-producers* nil
  "NIL, or a list of (PRODUCER . RELATION) pairs CLAIM/7's index and
scan routes must not answer from: a fixpoint round reads base facts
plus the delta, never the stratum's own prior output, since that
output is exactly what this round's reconcile may still sweep
(GH #333).  Bound by %RUN-STRATUM around every round, round 0
included.  Never applies to a bound ?C -- that is how the delta
itself, and any other caller holding a node already, keeps working.
Scoped by RELATION as well as producer, so a body reading a stratum
producer's DERIVATION records -- another family, another relation --
still sees them (M3).")

(defstruct (derived-index (:constructor make-derived-index))
  "One fixpoint round's own derivation of one relation, indexed like
CLAIM/7's routes so a rule with more than one recursive goal can see
what its other goal already derived this run (GH #333, C1): BY-SUBJECT
and BY-OBJECT are EQUAL hashes (namespace-keyword . key) -> claim
nodes; ALL is every one of them, for the unindexed scan route."
  (by-subject (make-hash-table :test 'equal))
  (by-object (make-hash-table :test 'equal))
  (all '()))

(defvar *claim-derived-this-run* nil
  "NIL, or an EQUAL hash table relation-string -> DERIVED-INDEX: one
fixpoint run's own derivation so far, unioned into CLAIM/7's index and
scan candidates (never the bound-?C route) so a rule with more than
one recursive goal still sees what its OTHER goal derived earlier this
run -- a plain read otherwise only sees state committed before the
run started (GH #333).  Bound by %RUN-STRATUM around every round.")

(defun %derived-by-subject (rel key)
  "Claims *CLAIM-DERIVED-THIS-RUN* holds with subject KEY -- a
(namespace . key) pair -- and relation REL, or across every relation
when REL is NIL (the subject-only route does not know the relation
either): CLAIM/7's index sees only committed claims, so this unions in
what this run has itself derived (GH #333)."
  (when *claim-derived-this-run*
    (if rel
        (let ((idx (gethash rel *claim-derived-this-run*)))
          (and idx (gethash key (derived-index-by-subject idx))))
        (loop for idx being the hash-values of *claim-derived-this-run*
              append (gethash key (derived-index-by-subject idx))))))

(defun %derived-by-object (key)
  "Claims derived this run with object KEY, across every relation --
the object index CLAIM/7 substitutes for is not relation-scoped either
(GH #333)."
  (when *claim-derived-this-run*
    (loop for idx being the hash-values of *claim-derived-this-run*
          append (gethash key (derived-index-by-object idx)))))

(defun %derived-all ()
  "Every claim derived this run, across every relation: the unindexed
scan route's own union (GH #333)."
  (when *claim-derived-this-run*
    (loop for idx being the hash-values of *claim-derived-this-run*
          append (derived-index-all idx))))

(defun %scope-graphs ()
  "The stores in scope, own store first: *CLAIM-SCOPE*, or *GRAPH*
alone when it is NIL."
  (or *claim-scope* (list *graph*)))

;; NOTINLINE: the #451 cost tests count calls by swapping it (ECL would
;; otherwise compile same-file calls directly, CLAUDE.md engine traps).
(declaim (notinline %scope-lookup))
(defun %scope-lookup (class-name slots value)
  "INDEX-LOOKUP over every store in scope, in scope order.  A FOREIGN
store whose schema does not carry CLASS-NAME contributes nothing --
QUERY-PRECONDITION-ERROR read as %PRODUCER-CANDIDATES reads it -- while
the own store (first) still signals, so a single-store goal keeps S1's
ill-typed refusal (ruling S3-R1, recon C1).  Same caveat as its sibling:
a wrong component count signals that condition too (%INDEX-BOUNDS,
index.lisp), so the swallow is safe only at these indexes' known
arities."
  (let ((graphs (%scope-graphs)))
    (append (index-lookup (first graphs) class-name slots value)
            (loop for g in (rest graphs)
                  append (handler-case
                             (index-lookup g class-name slots value)
                           (query-precondition-error () '()))))))

(defvar *claim-files* nil
  "NIL, or an EQUAL hash table: the claims of each subject that goals with
both ends bound have read, filed by object key (GH #658).  Bound by
WITH-CLAIM-FILES around a part of a rule run that only reads.")

(defmacro with-claim-files (&body body)
  "Run BODY, which must write no claim, reading a subject's claims once
for all its goals that bind the object too."
  `(let ((*claim-files* (or *claim-files*
                            (make-hash-table :test 'equal))))
     ,@body))

(defun %file-claims-by-object (claims binary)
  "CLAIMS by object key, each key's in CLAIMS' order.  Unary ones, which
no bound object matches, are left out.  NIL when a key is no string: a
goal's string also equals a keyword's name (PROLOG-EQUAL), so no file
answers for it."
  (let ((file (make-hash-table :test 'equal)))
    (dolist (c claims)
      (when (typep c binary)
        (let ((key (graph-db.spacetime:claim-object-key c)))
          (unless (stringp key)
            (return-from %file-claims-by-object nil))
          (push c (gethash key file)))))
    (maphash (lambda (key row) (setf (gethash key file) (nreverse row)))
             file)
    file))

(defun %subject-claims (parent binary slots value okey)
  "%SCOPE-LOOKUP of a subject's claims.  Of those, a goal that binds the
object key OKEY too is spared the ones to other objects under
WITH-CLAIM-FILES; a few claims are not worth a file."
  (let* ((filing (and *claim-files* (stringp okey)))
         (name (and filing (list* (second value) (third value) parent
                                  (first value))))
         (file (and filing (gethash name *claim-files*))))
    (if file
        (gethash okey file)
        (let ((claims (%scope-lookup parent slots value)))
          (when (and filing (nthcdr 16 claims))
            (setf file (%file-claims-by-object claims binary)))
          (cond (file
                 (setf (gethash name *claim-files*) file)
                 (gethash okey file))
                (t claims))))))

(defun %exclude-producers (candidates)
  "CANDIDATES with every claim matching a (PRODUCER . RELATION) pair of
*CLAIM-EXCLUDE-PRODUCERS* removed -- both halves, so the producer's
claims of any OTHER relation stay.  Applied only at CLAIM/7's index and
scan routes, never to a bound ?C (GH #333).  ASSOC is enough: one
producer writes one relation, so a producer names at most one pair."
  (if *claim-exclude-producers*
      (remove-if (lambda (claim)
                   (let ((pair (assoc (graph-db.spacetime:claim-producer
                                       claim)
                                      *claim-exclude-producers*
                                      :test #'string=)))
                     (and pair
                          (string= (cdr pair)
                                   (graph-db.spacetime:claim-relation
                                    claim)))))
                 candidates)
      candidates))

(defun %excluded-producer-p (producer)
  "PRODUCER is excluded for its own relation this round, so the index
cannot answer for it and *CLAIM-DERIVED-THIS-RUN* must (GH #333)."
  (and (assoc producer *claim-exclude-producers* :test #'string=) t))

(defun %derived-of-producer (producer)
  "This run's own derivation under PRODUCER: what CLAIM-PRODUCER/2
generates for an excluded producer in place of the index (GH #333)."
  (remove-if-not (lambda (c)
                   (string= producer
                            (graph-db.spacetime:claim-producer c)))
                 (%derived-all)))

(defun %keyword-string (keyword)
  "A keyword as the lowercase string the wire uses (spec §4)."
  (string-downcase (symbol-name keyword)))

(defun %namespace-keyword (x)
  "The keyword a namespace argument names, or NIL: a keyword passes; a
string resolves with FIND-SYMBOL, so a query cannot grow KEYWORD, and
only when it is that keyword's exact wire form -- \"HOST\" names nothing,
since lookup and unification must agree on the spelling; anything else is
NIL (spec §4)."
  (let ((v (var-deref x)))
    (cond ((keywordp v) v)
          ((stringp v)
           (let ((kw (find-symbol (string-upcase v) :keyword)))
             (and kw (string= v (%keyword-string kw)) kw)))
          (t nil))))

(defun %namespace-value (arg keyword)
  "The value a namespace argument unifies against for a claim whose
namespace is KEYWORD: KEYWORD when ARG already carries a keyword, else
the lowercase wire string; NIL for a unary claim's absent object
namespace.  Without the keyword case such an argument selects candidates
through the index and then unifies against nothing (spec §4)."
  (cond ((null keyword) nil)
        ((keywordp (var-deref arg)) keyword)
        (t (%keyword-string keyword))))

(defun %family-or-ill-typed (x)
  "The CLAIM-FAMILY the family argument names.  UNKNOWN-CLAIM-FAMILY is
what the runner reports as ill-typed client input, so it passes."
  (let ((v (%prolog-index-bound x)))
    (unless (symbolp v)
      (error 'graph-db.spacetime:unknown-claim-family :parent v))
    (graph-db.spacetime:claim-family v)))

(defmacro %yield ((var value) &body body)
  "Unify VAR with VALUE, run BODY (the continuation), undo."
  (let ((mark (gensym "TRAIL")))
    `(let ((,mark (fill-pointer *trail*)))
       (when (unify ,var ,value) ,@body)
       (undo-bindings ,mark))))

(defun %unify-claim (claim ?c ?sns ?skey ?rel ?ons ?okey family cont)
  "Bind every argument to CLAIM's fields and continue.  A claim outside
FAMILY yields nothing; a unary claim binds the object pair to NIL,
which is also why the object accessors are read under TYPEP -- only the
binary class has those slots.  Namespaces answer in the shape they were
asked in; see %NAMESPACE-VALUE."
  (when (typep claim (graph-db.spacetime:claim-family-parent family))
    (let* ((binary (typep claim
                          (graph-db.spacetime:claim-family-object family)))
           (ons-key (and binary
                         (graph-db.spacetime:claim-object-namespace claim)))
           (sns (%namespace-value
                 ?sns (graph-db.spacetime:claim-subject-namespace claim)))
           (ons (%namespace-value ?ons ons-key))
           (okey (and binary
                      (graph-db.spacetime:claim-object-key claim))))
      (%yield (?c claim)
        (%yield (?sns sns)
          (%yield (?skey (graph-db.spacetime:claim-subject-key claim))
            (%yield (?rel (graph-db.spacetime:claim-relation claim))
              (%yield (?ons ons)
                (%yield (?okey okey)
                  (funcall cont))))))))))

;; CLAIM/7 is cost-unbounded only for a goal that reaches the COND's
;; last clause -- a per-goal property, so not
;; DECLARE-FUNCTOR-COST-UNBOUNDED, which classifies the whole functor
;; and would withhold CLAIM from free text entirely (GH #285).
(defun %unbound-claim-scan (family)
  "Every claim of FAMILY in every store in scope -- CLAIM/7's fallback,
the COND's last clause, not a nothing-bound special case.  Refused as
cost-unbounded when a resource bound is in effect, since %TICK cannot
preempt inside a family walk (GH #285) -- unless the caller accepted
that with :ALLOW-COST-UNBOUNDED, which SELECT now carries into a functor
body (GH #334).  Same test as %REFUSE-COST-UNBOUNDED's, so the static
refusal and this one answer to one value."
  (when (and (not *allow-cost-unbounded*)
             (or *inference-budget* *query-deadline*))
    (error 'prolog-cost-unbounded-error :functor 'claim/7))
  ;; MAP-CLAIMS walks the family's vertex claims and its link claims
  ;; (GH #630).  :COLLECT-P is what materialises node bytes before a
  ;; node escapes the scan's read pin (vertex.lisp) -- not a style
  ;; choice.  The scan is typed, so a store lacking the family visits
  ;; nothing rather than reading live versions (recon B8).
  (loop for g in (%scope-graphs)
        append (graph-db.spacetime:map-claims #'identity g family
                                              :collect-p t)))

(defun %scope-keys (family role namespace)
  "The keys filed under NAMESPACE in ROLE by FAMILY, over every store in
scope, merged in index order (the engine's collation, ascending).  Read
from the vocabulary index (CLAIM-KEYS, GH #350), so the cost is the
number of keys, never the number of claims.  Same store rule as
%SCOPE-LOOKUP: a foreign store lacking the family contributes nothing,
the own store still signals."
  (let ((graphs (%scope-graphs))
        (class (graph-db.spacetime:claim-family-parent family)))
    (flet ((keys (g) (values (graph-db.spacetime:claim-keys
                              g class namespace :role role))))
      (graph-db.spacetime::%merge-names
       (cons (keys (first graphs))
             (loop for g in (rest graphs)
                   collect (handler-case (keys g)
                             (query-precondition-error () '()))))
       nil))))

(defun %key-after-p (key bound)
  "T when BOUND is NIL, else when KEY is > BOUND by >/2's own predicate:
the one test CLAIM-AFTER/9 skips and filters by, so a skipped claim is
always one the comparison rejects (#451)."
  (or (null bound) (%ordered-p #'> #'string> key bound)))

(defun %namespace-route (family role namespace rel emit &key after)
  "GH #389: every claim whose ROLE endpoint sits in NAMESPACE, key by
key -- the keys from the vocabulary index, each key's claims from the
same subject or object index the bound-key routes read, in ascending
key order.  Bounded, unlike the walk: the work between two %TICKs is
one key's claims, so a budget preempts between keys.  A key not
%KEY-AFTER-P AFTER is skipped before its lookup (#451).  This run's own
derivation follows, whatever its namespace or role; %UNIFY-CLAIM
re-filters (GH #333)."
  (let ((parent (graph-db.spacetime:claim-family-parent family))
        (binary (graph-db.spacetime:claim-family-object family)))
    (dolist (key (%scope-keys family role namespace))
      (when (%key-after-p key after)
        (mapc emit
              (%exclude-producers
               (ecase role
                 (:subject
                  (if rel
                      (%scope-lookup parent
                                     +claim-subject-relation-index-slots+
                                     (list namespace key rel))
                      (%scope-lookup parent +claim-subject-index-slots+
                                     (list namespace key))))
                 (:object
                  (%scope-lookup binary +claim-object-index-slots+
                                 (list namespace key))))))))
    (mapc emit (%derived-all))))

(defvar *last-claim-route* nil
  "The route the last CLAIM/7 call under a port hook took, for the
tests of EXPLAIN-GOALS' claim rows (GH #124).  Written only while
*PROLOG-PORT-HOOK* is bound.")

(defun %claim-route (c-p sns-arg sns ons-arg ons skey okey rel
                     &optional record)
  "The route CLAIM/7 takes, in docs/rules.md's order (\"Routes, and what
refuses\"): C-P a bound claim; SNS-ARG / ONS-ARG a bound namespace
argument and SNS / ONS the keyword it names (NIL for none); SKEY, OKEY,
REL bound or not.  %CLAIM-GOAL switches on it and EXPLAIN-GOALS reports
it (GH #124); RECORD true notes it in *LAST-CLAIM-ROUTE*."
  (let ((route (cond (c-p :bound-claim)
                     ((and sns skey rel) :subject-relation-index)
                     ((and sns skey) :subject-index)
                     ((and ons okey) :object-index)
                     ((and sns-arg (null sns)) :empty-namespace)
                     ((and ons-arg (null ons)) :empty-namespace)
                     (sns :subject-vocabulary)
                     (ons :object-vocabulary)
                     (t :family-walk))))
    (when record (setf *last-claim-route* route))
    route))

(defun %claim-route-string (route)
  "ROUTE as docs/rules.md's route table words it."
  (ecase route
    (:bound-claim "that claim")
    (:subject-relation-index "subject-relation index")
    (:subject-index "subject index")
    (:object-index "object index")
    (:empty-namespace "empty: the namespace names no keyword")
    (:subject-vocabulary
     "vocabulary route, subject side: keys from the vocabulary index")
    (:object-vocabulary
     "vocabulary route, object side: keys from the vocabulary index")
    (:family-walk "family walk; refused under a resource bound")))

(defun %explain-claim-path (bound args graph)
  "EXPLAIN-GOALS' path for a CLAIM/7 or CLAIM-AFTER/9 goal (design D3):
the route %CLAIM-ROUTE picks from what is bound, a literal namespace
resolved as the goal would resolve it, an argument bound by an earlier
goal counted as bound and the row marked as decided by value."
  (declare (ignore graph))
  (destructuring-bind (c family sns skey rel ons okey &rest more) args
    (declare (ignore family more))
    (flet ((val (x b) (cond ((not b) nil) ((variable-p x) :bound) (t x))))
      (let* ((cv (val c (nth 0 bound)))
             (snsv (val sns (nth 2 bound)))
             (skeyv (val skey (nth 3 bound)))
             (relv (val rel (nth 4 bound)))
             (onsv (val ons (nth 5 bound)))
             (okeyv (val okey (nth 6 bound)))
             (sns-kw (cond ((eq snsv :bound) :bound)
                           (snsv (%namespace-keyword snsv))))
             (ons-kw (cond ((eq onsv :bound) :bound)
                           (onsv (%namespace-keyword onsv))))
             (route (%claim-route cv snsv sns-kw onsv ons-kw
                                  skeyv okeyv relv)))
        ;; Decided by value only when the route would differ with the
        ;; run-time-bound arguments unbound: a bound argument the
        ;; route never consulted does not mark the row.
        (flet ((literal (x) (if (eq x :bound) nil x)))
          (let ((without (%claim-route (literal cv) (literal snsv)
                                       (literal sns-kw) (literal onsv)
                                       (literal ons-kw) (literal skeyv)
                                       (literal okeyv) (literal relv))))
            (format nil "~A~:[~;, by value at run time~]"
                    (%claim-route-string route)
                    (not (eq route without)))))))))

(register-access-path 'claim/7 #'%explain-claim-path)
(register-access-path 'claim-after/9 #'%explain-claim-path)

(defun %explain-touched-path (bound args graph)
  "EXPLAIN-GOALS' path for a CLAIM-TOUCHED-AFTER/4 goal (design D3): a
bound ?C is the claim, a literal family names its index, anything else
is every family's."
  (declare (ignore graph))
  (cond ((nth 0 bound) "that claim")
        ((let ((f (nth 3 args)))
           (and f (symbolp f) (not (variable-p f))))
         (format nil "touched-at index of ~A from the cursor"
                 (symbol-name (nth 3 args))))
        (t "touched-at index of every family from the cursor")))

(register-access-path 'claim-touched-after/4 #'%explain-touched-path)

(defun %explain-validity-path (bound args graph)
  "EXPLAIN-GOALS' path for a CLAIM-CURRENT-VALID/10 goal (GH #499,
design §3): which route it takes is decided at run time, so the row
names both."
  (declare (ignore bound args graph))
  (format nil "validity index from the key bound, or claim-after's ~
route; decided at run time"))

(register-access-path 'claim-current-valid/10 #'%explain-validity-path)

(defun %claim-goal (?c ?family ?sns ?skey ?rel ?ons ?okey
                    skey-after okey-after cont &key filter)
  "CLAIM/7's routes, with SKEY-AFTER and OKEY-AFTER (values, NIL for no
bound) applied as %KEY-AFTER-P filters on every route and as skips on
the namespace routes (#451).  When FILTER is non-NIL it runs on every
candidate first, and a NIL return drops the candidate before
%UNIFY-CLAIM: CLAIM-CURRENT-VALID/10's currency and validity filters
(GH #499, design §2)."
  (let* ((family (%family-or-ill-typed ?family))
         (parent (graph-db.spacetime:claim-family-parent family))
         ;; The object class: a binary vertex claim or a link (#630).
         (binary (graph-db.spacetime:claim-family-object family))
         (c (%prolog-index-bound ?c))
         (sns-arg (%prolog-index-bound ?sns))
         (ons-arg (%prolog-index-bound ?ons))
         (sns (%namespace-keyword sns-arg))
         (ons (%namespace-keyword ons-arg))
         (skey (%prolog-index-bound ?skey))
         (okey (%prolog-index-bound ?okey))
         (rel (%prolog-index-bound ?rel)))
    ;; Each indexed/scan route unions in this run's own derivation,
    ;; keyed like the index it substitutes for (GH #333, C1);
    ;; over-inclusion is safe, %UNIFY-CLAIM re-filters every candidate.
    (flet ((emit (claim)
             ;; FILTER runs for every candidate, a key-bound rejection
             ;; included, so CLAIM-CURRENT-VALID/10 ticks once per
             ;; candidate resolved (GH #499, design §4).  The bounds
             ;; filter on every route; the namespace routes also skip by
             ;; them (#451).  A non-PARENT node (a bound ?c, another
             ;; family's derivation) has no key to read and is left to
             ;; %UNIFY-CLAIM's own TYPEP.
             (when (and (or (null filter) (funcall filter claim))
                        (or (not (typep claim parent))
                            (and (%key-after-p
                                  (graph-db.spacetime:claim-subject-key
                                   claim)
                                  skey-after)
                                 (%key-after-p
                                  (and (typep claim binary)
                                       (graph-db.spacetime:claim-object-key
                                        claim))
                                  okey-after))))
               (%unify-claim claim ?c ?sns ?skey ?rel ?ons ?okey family
                             cont))))
      (ecase (%claim-route (node-p c) sns-arg sns ons-arg ons skey okey rel
                           *prolog-port-hook*)
        (:bound-claim (emit c))
            (:subject-relation-index
             (mapc #'emit
                   (append (%exclude-producers
                            (%subject-claims
                             parent binary
                             +claim-subject-relation-index-slots+
                             (list sns skey rel) okey))
                           (%derived-by-subject rel (cons sns skey)))))
            (:subject-index
             (mapc #'emit
                   (append (%exclude-producers
                            (%subject-claims
                             parent binary +claim-subject-index-slots+
                             (list sns skey) okey))
                           (%derived-by-subject nil (cons sns skey)))))
            (:object-index
             (mapc #'emit
                   (append (%exclude-producers
                            (%scope-lookup binary
                                           +claim-object-index-slots+
                                           (list ons okey)))
                           (%derived-by-object (cons ons okey)))))
            ;; A bound namespace argument naming no keyword of this
            ;; image -- a name no claim was recorded under, a non-wire
            ;; spelling, a non-string: no solutions, and nothing
            ;; interned.  Not the walk below, which under the guard's
            ;; budget refuses instead (spec §4).
            (:empty-namespace nil)
            ;; A namespace without its key: the vocabulary routes
            ;; (GH #389).  Subject first, so a goal binding both
            ;; namespaces and neither key enumerates subjects.
            (:subject-vocabulary
             (%namespace-route family :subject sns rel #'emit
                                   :after skey-after))
            (:object-vocabulary
             (%namespace-route family :object ons nil #'emit
                                   :after okey-after))
            (:family-walk
             (mapc #'emit
                     (append (%exclude-producers
                              (%unbound-claim-scan family))
                             (%derived-all))))))))

(def-global-prolog-functor claim/7
    (?c ?family ?sns ?skey ?rel ?ons ?okey cont)
  "Claims of ?FAMILY (a parent class name) as facts: subject namespace
and key, relation, object namespace and key.  A namespace answers as the
lowercase wire string, or as the keyword when the argument was already
bound to one; a unary claim's object pair is NIL.  Generates from the
subject index when the subject is bound, the object index when the object
is, the producer index through CLAIM-PRODUCER/2 in the same body; a
namespace bound without its key generates key by key from the
vocabulary index (GH #389).  A bound namespace naming no keyword answers
empty; every other goal the routes miss reaches the COND's last clause,
which walks the family or is refused as cost-unbounded under a resource
bound (GH #285, spec §4).  The indexed routes and the walk read every
store in *CLAIM-SCOPE*, own store first, or *GRAPH* alone when it is
NIL; a bound ?C and the empty fast paths read no store at all (spec
§10, GH #332).  Solution order: docs/rules.md \"Solution order\".
A > on the key right after this goal compiles to CLAIM-AFTER/9, which
starts the namespace route at the bound (#451).  This goal followed at
once by (CLAIM-CURRENT ?C) and (CLAIM-VALID-AT ?C T) may compile to
CLAIM-CURRENT-VALID/10, the two filters kept, under the conditions in
docs/rules.md \"The validity route\" (#499)."
  (%claim-goal ?c ?family ?sns ?skey ?rel ?ons ?okey nil nil cont))

(def-global-prolog-functor claim-after/9
    (?c ?family ?sns ?skey ?rel ?ons ?okey ?skey-after ?okey-after cont)
  "CLAIM/7's rows whose subject key is > ?SKEY-AFTER and whose object
key is > ?OKEY-AFTER, by >/2's own predicate (two strings lexically,
anything else fails); an unbound or NIL bound admits every row, and an
object bound excludes a unary claim.  The namespace route for a bound
key skips the earlier keys before reading their claims, so a page by
key costs its own keys' claims at any depth.  The compiler writes this
goal for a CLAIM/7 followed at once by a > on its key (spec §2); it may
be written by hand, except in a rule body, which COMPILE-RULE refuses
(#451)."
  (%claim-goal ?c ?family ?sns ?skey ?rel ?ons ?okey
               (%prolog-index-bound ?skey-after)
               (%prolog-index-bound ?okey-after)
               cont))

;;; The rewrite (#451, spec §2): a > on the key right after a CLAIM/7
;;; goal compiles to CLAIM-AFTER/9, the comparison kept.  Registered on
;;; *CLAUSE-BODY-REWRITERS* below; runs on every clause body compiled.

(defun %foreign-functor-in-p (package name arity)
  "PACKAGE resolves NAME/ARITY to a registered functor of its own, not
the engine's symbol inherited or imported."
  (let ((s (find-symbol (format nil "~A/~D" name arity) package)))
    (and s
         (not (eq (symbol-package s) (symbol-package 'claim/7)))
         (or (gethash s *prolog-global-functors*)
             (gethash s *user-functors*))
         t)))

(defun %engine-functor-goal-p (goal name arity)
  "GOAL calls the engine's NAME/ARITY as the compiler will resolve it: a
symbol head so named with ARITY arguments, from the engine's package or
from one registering no NAME/ARITY of its own -- MAKE-FUNCTOR-SYMBOL's
lookup order without its interning."
  (and (consp goal)
       (symbolp (first goal))
       (string= (symbol-name (first goal)) name)
       (eql arity (1- (list-length goal)))
       (let ((pkg (symbol-package (first goal))))
         (or (null pkg)
             (eq pkg (symbol-package 'claim/7))
             (not (%foreign-functor-in-p pkg name arity))))))

(defun %named-variable-p (x)
  "A Prolog variable other than the anonymous ?, which names nothing
twice."
  (and (variable-p x) (string/= (symbol-name x) "?")))

(defun %key-bound-goal-p (goal var)
  "(> VAR B) with B a string literal or a variable."
  (and (%engine-functor-goal-p goal ">" 2)
       (eq (second goal) var)
       (let ((b (third goal)))
         (or (stringp b) (variable-p b)))))

(defun %fuse-key-bounds (goals)
  "GOALS with each CLAIM/7 goal that is followed at once by a > on its
subject or object key variable (one each, in either order) replaced by
the CLAIM-AFTER/9 carrying that bound; the comparisons stay.  Returns
GOALS itself when nothing fuses (#451, spec §2)."
  (let ((out '()) (changed nil) (rest goals))
    (loop while rest
          do (let ((goal (pop rest)))
               (if (not (%engine-functor-goal-p goal "CLAIM" 7))
                   (push goal out)
                   ;; (claim ?c family sns skey rel ons okey): the
                   ;; keys are the fourth and seventh ARGUMENTS.
                   (let ((skey (fifth goal)) (okey (eighth goal))
                         (sa nil) (oa nil))
                     (flet ((take (g)
                              (cond ((and (null sa) (%named-variable-p skey)
                                          (%key-bound-goal-p g skey))
                                     (setf sa (third g)))
                                    ((and (null oa) (%named-variable-p okey)
                                          (%key-bound-goal-p g okey))
                                     (setf oa (third g))))))
                       (when (and (take (first rest)) (second rest))
                         (take (second rest))))
                     (if (or sa oa)
                         (progn
                           (setf changed t)
                           (push (list* (intern "CLAIM-AFTER"
                                                (symbol-package 'claim/7))
                                        (append (rest goal) (list sa oa)))
                                 out))
                         (push goal out))))))
    (if changed (nreverse out) goals)))

(pushnew '%fuse-key-bounds *clause-body-rewriters*)

;;; The cursor rewrite (#392, design D4): a (claim-touched-at ?c ?t)
;;; (instant> ?t B) pair with ?c fresh compiles to CLAIM-TOUCHED-AFTER/4
;;; -- ahead of a CLAIM/7 goal on ?c that then filters, or alone over
;;; every family -- the comparison kept.  Solution order becomes
;;; ascending touched instant (docs/rules.md, "Solution order").

(defun %var-occurs-p (var form)
  "VAR appears in FORM at any depth."
  (cond ((eq form var) t)
        ((consp form) (or (%var-occurs-p var (car form))
                          (%var-occurs-p var (cdr form))))
        (t nil)))

(defun %cursor-bound-goal-p (goal var)
  "(instant> VAR B) with B a string literal or a variable."
  (and (%engine-functor-goal-p goal "INSTANT>" 2)
       (eq (second goal) var)
       (let ((b (third goal)))
         (or (stringp b) (variable-p b)))))

(defun %fuse-touched-cursor (goals)
  "GOALS with each (claim-touched-at ?c ?t) (instant> ?t B) pair fused
into CLAIM-TOUCHED-AFTER/4 by design D4's two shapes; the comparison
stays.  Shape 1 fuses only a CLAIM/7 goal with no key bound -- a
vocabulary route or the walk -- since a key probe is already cheaper
than the family's tail.  Returns GOALS itself when nothing fuses
(#392)."
  (let ((out '()) (changed nil) (rest goals)
        (functor (intern "CLAIM-TOUCHED-AFTER" (symbol-package 'claim/7))))
    (labels ((fresh-in (goals var)
               (notany (lambda (g) (%var-occurs-p var g)) goals))
             (key-free-p (claim-goal before)
               ;; (claim ?c family sns skey rel ons okey): the keys
               ;; are the fifth and eighth elements.
               (let ((skey (fifth claim-goal)) (okey (eighth claim-goal)))
                 (and (variable-p skey) (fresh-in before skey)
                      (or (null okey)
                          (and (variable-p okey)
                               (fresh-in before okey)))))))
      (loop while rest
            do (let ((goal (pop rest)))
                 (if (not (and (%engine-functor-goal-p
                                goal "CLAIM-TOUCHED-AT" 2)
                               (%named-variable-p (second goal))
                               (%named-variable-p (third goal))
                               (%cursor-bound-goal-p (first rest)
                                                     (third goal))))
                     (push goal out)
                     (let ((c (second goal)) (at (third goal))
                           (b (third (first rest))) (prev (first out)))
                       (cond ((and prev
                                   (%engine-functor-goal-p prev "CLAIM" 7)
                                   (eq (second prev) c)
                                   (fresh-in (rest out) c)
                                   (key-free-p prev (rest out))
                                   (not (and (variable-p b)
                                             (%var-occurs-p b prev))))
                              ;; Shape 1: generator, then the claim goal
                              ;; as a filter, FAMILY as written there.
                              (setf changed t)
                              (pop out)
                              (push (list functor c at b (third prev)) out)
                              (push prev out))
                             ((fresh-in out c)
                              ;; Shape 2: every family.
                              (setf changed t)
                              (push (list functor c at b nil) out))
                             (t (push goal out))))))))
    (if changed (nreverse out) goals)))

(pushnew '%fuse-touched-cursor *clause-body-rewriters*)

;;; The validity rewrite (#499, design §3): a CLAIM/7 or CLAIM-AFTER/9
;;; goal followed at once by (claim-current ?c) and (claim-valid-at ?c
;;; T), in either order, compiles to CLAIM-CURRENT-VALID/10 with both
;;; filters kept.  It runs LAST: the key-bound rewrite must have made
;;; the CLAIM-AFTER/9 this one sees.

(defun %validity-kept-comparisons (claim-goal following)
  "FOLLOWING's leading > goals on CLAIM-GOAL's key variables: the ones
%FUSE-KEY-BOUNDS left there (GH #499, design §3)."
  (let ((skey (fifth claim-goal)) (okey (eighth claim-goal)))
    (loop for tail on following
          for goal = (first tail)
          while (or (and (variable-p skey) (%key-bound-goal-p goal skey))
                    (and (variable-p okey) (%key-bound-goal-p goal okey)))
          collect goal)))

(defun %validity-filter-at (g1 g2 c)
  "(CLAIM-CURRENT C) and (CLAIM-VALID-AT C T) in either order: T when
it is a string literal or a variable, NIL otherwise (GH #499, design
§3)."
  (flet ((current (g)
           (and (%engine-functor-goal-p g "CLAIM-CURRENT" 1)
                (eq (second g) c)))
         (valid-at (g)
           (and (%engine-functor-goal-p g "CLAIM-VALID-AT" 2)
                (eq (second g) c)
                (let ((at (third g)))
                  (and (or (stringp at) (variable-p at)) at)))))
    (cond ((and (current g1) (valid-at g2)) (third g2))
          ((and (valid-at g1) (current g2)) (third g1)))))

(defun %validity-fusion (claim-goal earlier following)
  "(VALUES FUSED CONSUMED) when CLAIM-GOAL and its two filters in
FOLLOWING fuse into CLAIM-CURRENT-VALID/10: FUSED is the replacement
goals, the fused goal then the kept comparisons then both filters, and
CONSUMED the number of FOLLOWING goals it takes; NIL otherwise.
EARLIER is the body before CLAIM-GOAL, so ?C is fresh (GH #499, design
§3).  A variable T the claim goal binds is not fused: the fused goal
reads T when it is called, so T would be free there."
  ;; The functor test first: a goal may be an atom, such as !.
  (let ((c (and (or (%engine-functor-goal-p claim-goal "CLAIM" 7)
                    (%engine-functor-goal-p claim-goal "CLAIM-AFTER" 9))
                (second claim-goal))))
    (when (and (%named-variable-p c)
               (notany (lambda (g) (%var-occurs-p c g)) earlier))
      (let* ((kept (%validity-kept-comparisons claim-goal following))
             (filters (nthcdr (length kept) following))
             (at (%validity-filter-at (first filters) (second filters) c)))
        (when (and at
                   (or (stringp at)
                       (notany (lambda (arg) (%var-occurs-p at arg))
                               (rest claim-goal))))
          (values (append
                   (list
                    (list* (intern "CLAIM-CURRENT-VALID"
                                   (symbol-package 'claim/7))
                           (append (rest claim-goal)
                                   (if (%engine-functor-goal-p
                                        claim-goal "CLAIM-AFTER" 9)
                                       (list at)
                                       (list nil nil at)))))
                   kept
                   (list (first filters) (second filters)))
                  (+ (length kept) 2)))))))

(defun %fuse-validity (goals)
  "GOALS with each CLAIM/7 or CLAIM-AFTER/9 goal whose two filters
follow it at once rewritten to CLAIM-CURRENT-VALID/10, both filters
kept.  Returns GOALS itself when nothing fuses (GH #499, design §3)."
  (let ((out '()) (changed nil) (rest goals))
    (loop while rest
          do (let ((goal (pop rest)))
               (multiple-value-bind (fused consumed)
                   (%validity-fusion goal out rest)
                 (cond (fused
                        (setf changed t)
                        (dotimes (i consumed) (pop rest))
                        (dolist (g fused) (push g out)))
                       (t (push goal out))))))
    (if changed (nreverse out) goals)))

;; Runs last: PUSHNEW would put it first, before %FUSE-KEY-BOUNDS has
;; made the CLAIM-AFTER/9 this rewrite must see (GH #499, design §3).
(setf *clause-body-rewriters*
      (append (remove '%fuse-validity *clause-body-rewriters*)
              '(%fuse-validity)))

(defun %unbound-p (x)
  "X is an unbound Prolog variable -- not a bound NIL, which
%PROLOG-INDEX-BOUND folds into the same value (S1's deferred gate,
docs/superpowers/decisions/2026-09-04-rules-s1-rulings.md)."
  ;; VAR-DEREF writes the place it is given; here that place is this
  ;; function's own parameter binding, as in PRINT-VAR (prologc.lisp).
  (var-p (var-deref x)))

(defun %claim-arg (x)
  "X's value when it is a node, else NIL -- every CLAIM-* filter fails on
NIL rather than signalling.  A node of another type is out of contract:
the accessors signal NO-APPLICABLE-METHOD, which the runner already
classifies as ill-typed input (spec §4)."
  (let ((v (%prolog-index-bound x)))
    (and v (node-p v) v)))

(def-global-prolog-functor claim-current/1 (?c cont)
  "True while ?C's transaction period is open -- a claim RETRACT-CLAIM has
closed is filtered out.  Claims are generated retracted-and-all, matching
CLAIMS-TOUCHING's default, so this is the goal that says \"still
believed\" (spec §4).  Trap: not \"currently valid\" -- a claim whose
validity a successor closed still passes; that is CLAIM-VALID-AT/2 with
the present instant (GH #388)."
  (let ((c (%claim-arg ?c)))
    (when (and c (graph-db.spacetime:claim-current-p c))
      (funcall cont))))

(def-global-prolog-functor claim-absent/7
    (?c ?family ?sns ?skey ?rel ?ons ?okey cont)
  "CLAIM/7's routes filtered to the DETERMINED absences: a claim still
believed (CLAIM-CURRENT-P) whose standing is :SEARCHED-EMPTY or
:DETERMINED-EMPTY.  The second negation beside NOT/1 (D2, forward-rules
design §5.1): NOT says no claim is on record, this says somebody looked
and found nothing.  A positive read for stratification, so a rule may
say it of its own relation's inputs freely.  The weak absences
(:UNCOVERED, :INDETERMINATE) are not answers."
  (%claim-goal ?c ?family ?sns ?skey ?rel ?ons ?okey nil nil
               (lambda ()
                 (let ((c (%claim-arg ?c)))
                   (when (and c
                              (graph-db.spacetime:claim-current-p c)
                              (member (graph-db.spacetime:claim-standing c)
                                      '(:searched-empty :determined-empty)))
                     (funcall cont))))))

(defun %instant-arg (x)
  "X as a LOCAL-TIME timestamp: a timestamp passes, an RFC 3339 /
ISO-8601 string is parsed, an unbound or NIL X is NIL and fails the
goal.  Anything else -- a string that does not parse, a number -- is
QUERY-PRECONDITION-ERROR, which the guarded runner answers as ill-typed:
a bad instant must be visible, not an empty answer (GH #388)."
  (let ((v (%prolog-index-bound x)))
    (cond ((null v) nil)
          ((typep v 'local-time:timestamp) v)
          ((and (stringp v)
                (ignore-errors (local-time:parse-timestring v))))
          (t (error 'query-precondition-error
                    :reason (format nil "~S is not an RFC 3339 instant"
                                    v))))))

(defparameter +instant-format+
  '((:year 4) #\- (:month 2) #\- (:day 2) #\T
    (:hour 2) #\: (:min 2) #\: (:sec 2) #\. (:nsec 9) #\Z)
  "How the extent functors spell an instant: RFC 3339, UTC, nanosecond
precision, 30 characters -- one spelling, so two answers order
lexically in time order (GH #388).")

(defun %instant-string (timestamp)
  (local-time:format-timestring nil timestamp :format +instant-format+
                                              :timezone local-time:+utc-zone+))

(defun %bound-edge (bound edge)
  "BOUND's :EARLIEST or :LATEST edge as an instant string, or NIL when
that edge is :UNBOUNDED."
  (let ((ts (ecase edge
              (:earliest (graph-db.spacetime:bound-earliest bound))
              (:latest (graph-db.spacetime:bound-latest bound)))))
    (and (typep ts 'local-time:timestamp) (%instant-string ts))))

(def-global-prolog-functor claim-valid-from/2 (?c ?from cont)
  "?C's validity start as an instant string (+INSTANT-FORMAT+) -- the
EARLIEST edge of a fuzzy start, NIL when that edge is unbounded; a claim
with no extent fails.  The outer envelope, as CLAIM-VALID-AT/2's
\"possibly contains\" is (GH #388)."
  (let* ((c (%claim-arg ?c))
         (e (and c (graph-db.spacetime:claim-extent c))))
    (when e
      (%yield (?from (%bound-edge (graph-db.spacetime:extent-start e)
                                  :earliest))
        (funcall cont)))))

(def-global-prolog-functor claim-valid-to/2 (?c ?to cont)
  "?C's validity end as an instant string -- the LATEST edge of a fuzzy
end, NIL for an open end; a claim with no extent fails (GH #388)."
  (let* ((c (%claim-arg ?c))
         (e (and c (graph-db.spacetime:claim-extent c))))
    (when e
      (%yield (?to (%bound-edge (graph-db.spacetime:extent-end e)
                                :latest))
        (funcall cont)))))

(def-global-prolog-functor claim-recorded-at/2 (?c ?at cont)
  "When ?C was recorded, as an instant string: the start of its
transaction extent.  NIL -- a solution -- when the claim predates the
transaction-time axis or that start is unbounded, so a change feed can
still list it (GH #388, #148)."
  (let ((c (%claim-arg ?c)))
    (when c
      (let ((at (graph-db.spacetime:claim-recorded-at c)))
        (%yield (?at (and (typep at 'local-time:timestamp)
                          (%instant-string at)))
          (funcall cont))))))

(defun %claim-retracted-at (claim)
  "CLAIM's transaction END as an instant string -- the LATEST edge of a
fuzzy end -- or NIL while the period is open or the claim predates the
axis (never retracted, as CLAIM-CURRENT-P reads it)."
  (let ((e (graph-db.spacetime:claim-transaction-extent claim)))
    (and e (%bound-edge (graph-db.spacetime:extent-end e) :latest))))

(def-global-prolog-functor claim-retracted-at/2 (?c ?at cont)
  "When ?C was retracted, as an instant string: the end of its
transaction extent, which RETRACT-CLAIM closes.  NIL -- a solution --
while the period is open, so (CLAIM-RETRACTED-AT ?C NIL) selects the
open claims.  A retraction records nothing CLAIM-RECORDED-AT/2 can see;
this is the goal that makes it visible to a cursor (GH #391)."
  (let ((c (%claim-arg ?c)))
    (when c
      (%yield (?at (%claim-retracted-at c))
        (funcall cont)))))

(def-global-prolog-functor claim-touched-at/2 (?c ?at cont)
  "The last instant ?C's transaction record changed: its retracted-at
when the period is closed, its recorded-at otherwise -- the end never
precedes the start.  One cursor for a change feed that must see both
records and retractions.  NIL as for CLAIM-RECORDED-AT/2 (GH #391)."
  (let ((c (%claim-arg ?c)))
    (when c
      ;; One definition with CLAIM-TOUCHED-AFTER/4 and the index: the
      ;; functor answers claim-touched-at as an instant string (D3).
      (%yield (?at (let ((at (graph-db.spacetime:claim-touched-at c)))
                     (and at (%instant-string at))))
        (funcall cont)))))

(defun %touched-candidates (after family)
  "Every store's claims touched after AFTER: FAMILY's (a CLAIM-FAMILY)
or, when FAMILY is NIL, every family registered in this image.  The
own store's ill-typed family signals, a foreign store's is swallowed,
as %SCOPE-LOOKUP reads them; FAMILY NIL swallows every store's, since
the reader named no family (D3).  One ascending sequence by touched
instant, stable, so ties keep scope order then family order."
  (let* ((graphs (%scope-graphs))
         (own (first graphs))
         (families (if family
                       (list family)
                       (alexandria:hash-table-values
                        graph-db.spacetime::*claim-families*)))
         (lists '()))
    ;; Scope order is the OUTER loop and family order the inner one,
    ;; so a stable sort leaves ties in that order (D3).
    (dolist (graph graphs)
      (dolist (f families)
        (let ((claims
                (handler-case
                    (graph-db.spacetime:claims-touched-after
                     graph (graph-db.spacetime:claim-family-parent f) after)
                  (query-precondition-error (c)
                    (when (and family (eq graph own))
                      (error c))))))
          (push claims lists))))
    (%exclude-producers
     (stable-sort (loop for chunk in (nreverse lists) append chunk)
                  #'local-time:timestamp<
                  :key #'graph-db.spacetime:claim-touched-at))))

(def-global-prolog-functor claim-touched-after/4
    (?c ?t ?after ?family cont)
  "?C's touched instant as an instant string, filtered when ?C is a
bound claim, generated otherwise from CLAIM-TOUCHED-AFTER over every
store in scope in ascending touched order -- every family when ?FAMILY
is unbound (touched-at index design D3, GH #392).  The compiler writes
it for the feed's text; it may be written by hand, except in a rule
body, which COMPILE-RULE refuses."
  (let ((c (%claim-arg ?c))
        (unbound (%unbound-p ?c)))
    (cond
      ;; A bound claim filters: ?T is its touched instant, strictly
      ;; after ?AFTER.  No touched instant, or no ?AFTER, fails.
      (c
       (let ((after (%instant-arg ?after)))
         (when after
           (let ((at (graph-db.spacetime:claim-touched-at c)))
             (when (and at (local-time:timestamp> at after))
               (%yield (?t (%instant-string at))
                 (funcall cont)))))))
      ;; An unbound ?C generates from the index; a free ?AFTER has no
      ;; route, so it answers nothing (D3).  ?FAMILY unbound or NIL is
      ;; every family.
      (unbound
       (let ((after (%instant-arg ?after)))
         (when after
           (let ((fv (%prolog-index-bound ?family)))
             (let ((family (and fv (%family-or-ill-typed ?family))))
               (dolist (claim
                        (append
                         (%touched-candidates after family)
                         (loop for d in (%derived-all)
                               for at =
                               (graph-db.spacetime:claim-touched-at d)
                               when (and (typep at 'local-time:timestamp)
                                         (local-time:timestamp> at after))
                                 collect d)))
                 (%yield (?c claim)
                   (%yield (?t (%instant-string
                                (graph-db.spacetime:claim-touched-at
                                 claim)))
                     (funcall cont))))))))))))

;; INSTANT</2 and friends compare two instants -- strings in any RFC
;; 3339 spelling, or timestamps -- by value, where </2 on two strings is
;; lexical and so only right for one fixed spelling (GH #388).  An
;; unbound side fails; a malformed one signals, as %INSTANT-ARG says.
(defmacro %def-instant-compare (name op doc)
  `(def-global-prolog-functor ,name (?a ?b cont)
     ,doc
     (let ((a (%instant-arg ?a))
           (b (%instant-arg ?b)))
       (when (and a b (,op a b))
         (funcall cont)))))

(%def-instant-compare instant</2 local-time:timestamp<
  "True when instant ?A is before ?B (GH #388).")
(%def-instant-compare instant>/2 local-time:timestamp>
  "True when instant ?A is after ?B (GH #388).")
(%def-instant-compare instant<=/2 local-time:timestamp<=
  "True when instant ?A is not after ?B (GH #388).")
(%def-instant-compare instant>=/2 local-time:timestamp>=
  "True when instant ?A is not before ?B (GH #388).")
(%def-instant-compare instant=/2 local-time:timestamp=
  "True when ?A and ?B name the same instant, whatever their spelling
\(GH #388).")

(defvar *evaluation-instant* nil
  "The instant NOW/1 answers: bound once per RUN-RULES call and per
forward step (forward-rules design §5.2), so every rule of a run sees
one clock; %ST-NOW when nothing bound it.")

(def-global-prolog-functor now/1 (?t cont)
  "?T is the evaluation instant, as an instant string.  A rule body's
functor only (*PROLOG-RULE-ONLY-PREDICATES*, query/guard.lisp): the
compiler admits ?T in comparisons with a claim's instants alone, and
records each as a threshold (compile.lisp %THRESHOLDS)."
  (%yield (?t (%instant-string (or *evaluation-instant*
                                  (graph-db.spacetime::%st-now))))
    (funcall cont)))

(defun %parse-iso-duration (text)
  "TEXT, an ISO-8601 duration of weeks, days, hours, minutes and
seconds (PnW, PnD, PTnH, PTnM, PTnS and their combinations, seconds
may be decimal), as nanoseconds.  Months and years are refused: they
are not fixed durations.  Anything else malformed is refused too; both
as QUERY-PRECONDITION-ERROR."
  (flet ((refuse (why)
           (error 'query-precondition-error
                  :reason (format nil "~S is not a duration this ~
engine takes: ~A" text why))))
    (unless (and (stringp text) (> (length text) 1)
                 (char-equal (char text 0) #\P))
      (refuse "write PnW, PnD, PTnH, PTnM or PTnS"))
    (let ((i 1) (n (length text)) (time-part nil) (total 0) (any nil))
      (loop while (< i n)
            do (let ((ch (char text i)))
                 (cond ((char-equal ch #\T)
                        (when time-part (refuse "two T designators"))
                        (setf time-part t)
                        (incf i))
                       (t
                        (let ((start i))
                          (loop while (and (< i n)
                                           (or (digit-char-p (char text i))
                                               (char= (char text i) #\.)))
                                do (incf i))
                          (when (or (= start i) (>= i n))
                            (refuse "a number must precede each unit"))
                          (let* ((num (let ((value 0) (scale 1) (dot nil)
                                            (digits 0))
                                        (loop for j from start below i
                                              for c = (char text j)
                                              do (if (char= c #\.)
                                                     (if dot
                                                         (refuse
                                                          "invalid number")
                                                         (setf dot t))
                                                     (progn
                                                       (incf digits)
                                                       (setf value
                                                             (+ (* value 10)
                                                                (digit-char-p
                                                                 c)))
                                                       (when dot
                                                         (setf scale
                                                               (* scale 10))))))
                                        (when (zerop digits)
                                          (refuse "missing number"))
                                        (/ value scale)))
                                 (unit (char-upcase (char text i)))
                                 (per-unit
                                   (cond ((and (not time-part)
                                               (char= unit #\W))
                                          (* 7 86400))
                                         ((and (not time-part)
                                               (char= unit #\D))
                                          86400)
                                         ((and time-part (char= unit #\H))
                                          3600)
                                         ((and time-part (char= unit #\M))
                                          60)
                                         ((and time-part (char= unit #\S))
                                          1)
                                         ((member unit '(#\Y #\M))
                                          (refuse "months and years are ~
not fixed durations"))
                                         (t (refuse (format nil
                                                            "unknown unit ~A"
                                                            unit))))))
                            (incf total (* num per-unit 1000000000))
                            (setf any t)
                            (incf i)))))))
      (unless any (refuse "no component"))
      (round total))))

(def-global-prolog-functor instant-offset/3 (?x ?duration ?y cont)
  "?Y is instant ?X plus ?DURATION, an ISO-8601 duration string of
weeks, days, hours, minutes and seconds (%PARSE-ISO-DURATION; months
and years are refused).  ?X unbound fails; a bound ?Y compares.  The
instant a threshold flips at is computed this way (forward-rules
design §5.2)."
  (let ((x (%instant-arg ?x))
        (d (%prolog-index-bound ?duration)))
    (when x
      (let ((nsec (%parse-iso-duration d)))
        (%yield (?y (%instant-string
                     (local-time:timestamp+ x nsec :nsec)))
          (funcall cont))))))

(defun %fnv-1a-64 (string)
  "STRING's FNV-1a 64-bit hash over its character codes, as sixteen
lowercase hex digits: stable across images, no dependency (forward-rules
design §7, the firing subject key)."
  (let ((h #xcbf29ce484222325))
    (loop for ch across string
          do (setf h (logand #xffffffffffffffff
                             (* (logxor h (char-code ch))
                                #x100000001b3))))
    (format nil "~(~16,'0x~)" h)))

(defun %escape-joined-field (string)
  "STRING with its \\ and | escaped, the identity key's own rule, so
%JOINED-IDENTITY-KEYS splits back exactly."
  (with-output-to-string (out)
    (loop for ch across string
          do (when (or (char= ch #\\) (char= ch #\|))
               (write-char #\\ out))
             (write-char ch out))))

(defun %joined-identity-keys (claims)
  "CLAIMS' identity keys in the order given -- body order, which is
what makes (a,b) and (b,a) two instantiations (#471) -- each escaped
by %ESCAPE-JOINED-FIELD and joined with |: a production
instantiation's name in the clear, the FIRING claim's object key."
  (format nil "~{~A~^|~}"
          (mapcar (lambda (c)
                    (%escape-joined-field
                     (graph-db.spacetime:claim-identity-key c)))
                  claims)))

(defun %split-joined-keys (string)
  "The identity keys %JOINED-IDENTITY-KEYS joined into STRING, in
order."
  (let ((keys '())
        (field (make-string-output-stream))
        (i 0)
        (n (length string)))
    (loop while (< i n)
          do (let ((ch (char string i)))
               (cond ((char= ch #\\)
                      (incf i)
                      (when (< i n) (write-char (char string i) field)))
                     ((char= ch #\|)
                      (push (get-output-stream-string field) keys))
                     (t (write-char ch field)))
               (incf i)))
    (push (get-output-stream-string field) keys)
    (nreverse keys)))

(defmacro %def-instantiation-key (n)
  "INSTANTIATION-KEY/(N+2): ?KEY is the FNV-1a-64 hex of the N premise
claims' joined identity keys and ?CLEAR that joined string itself.  The
compiler appends this goal to a production's body (rules/compile.lisp);
one arity per premise count."
  (let* ((args (loop for i from 1 to n
                     collect (intern (format nil "?P~D" i))))
         (name (intern (format nil "INSTANTIATION-KEY/~D" (+ n 2)))))
    `(def-global-prolog-functor ,name (?key ?clear ,@args cont)
       (let ((claims (list ,@(mapcar (lambda (a) `(%claim-arg ,a)) args))))
         (when (every #'identity claims)
           (let ((clear (%joined-identity-keys claims)))
             (%yield (?key (%fnv-1a-64 clear))
               (%yield (?clear clear)
                 (funcall cont)))))))))

(%def-instantiation-key 1)
(%def-instantiation-key 2)
(%def-instantiation-key 3)
(%def-instantiation-key 4)
(%def-instantiation-key 5)
(%def-instantiation-key 6)
(%def-instantiation-key 7)
(%def-instantiation-key 8)

(def-global-prolog-functor claim-valid-at/2 (?c ?at cont)
  "True when ?C's validity extent possibly contains ?AT (an ISO-8601
string or a timestamp); a claim with no extent makes no validity
statement and never matches.  Shares CLAIMS-TOUCHING's predicate and
probe shape, so the two cannot diverge (spec §11).  With a preceding
CLAIM/7 and CLAIM-CURRENT/1 the three may compile to
CLAIM-CURRENT-VALID/10 under the conditions in docs/rules.md \"The
validity route\" (#499)."
  (let ((c (%claim-arg ?c))
        (at (%instant-arg ?at)))
    (when (and c at
               (graph-db.spacetime::%claim-validity-touches-p
                c (graph-db.spacetime:make-instant
                   (graph-db.spacetime:exact-bound at))))
      (funcall cont))))

(def-global-prolog-functor claim-valid-now/1 (?c cont)
  "True when ?C is inside the evaluation instant's validity -- the
reader's \"holds now\" (derived validity §8.4).  The instant is
*EVALUATION-INSTANT*, or the store clock when nothing bound it; the
test is CLAIM-VALID-AT/2's own.  A claim with no extent, and an
unbound ?C, make no validity statement and fail.  Unlike NOW/1, free
text may say it: it exposes no instant as a fact."
  (let ((c (%claim-arg ?c))
        (at (or *evaluation-instant*
                (graph-db.spacetime::%st-now))))
    (when (and c at
               (graph-db.spacetime::%claim-validity-touches-p
                c (graph-db.spacetime:make-instant
                   (graph-db.spacetime:exact-bound at))))
      (funcall cont))))

;;; The fused validity goal (GH #499, design §2, §4).  CLAIM/7's and
;;; CLAIM-AFTER/9's rows, current at ?C's transaction period and
;;; possibly valid at ?AT.  The validity route answers from the
;;; CLAIM-VALIDITY index when its conditions hold; otherwise the
;;; fallback below is CLAIM-AFTER/9's route with the two filters.

(defun %validity-candidate-filter (at)
  "The predicate CLAIM-CURRENT-VALID/10 applies to every candidate it
resolves: one %TICK, then CLAIM-CURRENT/1 and CLAIM-VALID-AT/2's test
at AT (GH #499, design §2, §4).  A free AT fails every claim, as
CLAIM-VALID-AT/2 does; AT is already a timestamp."
  (let ((probe (and at (graph-db.spacetime:make-instant
                        (graph-db.spacetime:exact-bound at)))))
    (lambda (claim)
      (%tick)
      (let ((c (%claim-arg claim)))
        (and probe c
             (graph-db.spacetime:claim-current-p c)
             (graph-db.spacetime::%claim-validity-touches-p c probe))))))

(defun %claim-emittable-p (claim)
  "CLAIM survives *CLAIM-EXCLUDE-PRODUCERS*: the per-candidate form of
the list filter CLAIM/7's routes apply (GH #499, design §2 step 3)."
  (consp (%exclude-producers (list claim))))

;; NOTINLINE: a test counts resolutions by swapping it (ECL would
;; otherwise compile same-file calls directly, CLAUDE.md engine traps).
(declaim (notinline %resolve-validity-candidates))
(defun %resolve-validity-candidates (graph class-name tuple)
  "The nodes of CLASS-NAME in GRAPH whose full CLAIM-VALIDITY tuple is
TUPLE: the route's one node-resolution step, so a test can count it
(GH #499, design §2)."
  (index-lookup graph class-name +claim-validity-index-slots+ tuple))

(defun %validity-index-walk (graph class-name start end on-tuple)
  "Call ON-TUPLE on each distinct CLAIM-VALIDITY tuple of GRAPH from
START through END's last extension, in index order, until it returns
true.  One range cursor, not a seek per tuple as MAP-INDEX-PREFIXES
takes (GH #499).  No overlay: the route never runs in a transaction."
  (let* ((*graph* graph)
         (six (%index-for-read graph class-name
                               +claim-validity-index-slots+))
         (lo (and six (%index-key six start)))
         (hi (and six (%index-key six end)))
         (last nil))
    (when (and lo hi)
      (block walk
        (ix-map six
                (lambda (key id)
                  (declare (ignore id))
                  (unless (equal key last)
                    (setf last key)
                    (when (funcall on-tuple (%ix-prefix-out key 5))
                      (return-from walk nil))))
                :start lo :end hi))))
  nil)

(defun %validity-walk-closed (graph class-name head at-key on-tuple)
  "GRAPH's CLAIM-VALIDITY tuples under HEAD (namespace, relation,
currency) whose validity end is at or after AT-KEY, in index order
(GH #499, design §2 step 1)."
  (%validity-index-walk graph class-name (append head (list at-key))
                        head on-tuple))

(defun %validity-walk-open (graph class-name head on-tuple)
  "GRAPH's CLAIM-VALIDITY tuples under HEAD whose validity is open, in
key order (GH #499, design §2 step 2)."
  (let ((open (append head (list graph-db.spacetime::+validity-open+))))
    (%validity-index-walk graph class-name open open on-tuple)))

(defun %validity-add (entries store tuple)
  "Record TUPLE, read from the store at index STORE, under its subject
key, for CLAIM-CURRENT-VALID/10's key-ordered merge (GH #499)."
  (push (cons store tuple)
        (gethash (fifth tuple) entries)))

(defun %validity-id-lessp (a b)
  "Ascending node id: the order the subject-relation index gives a key's
claims today (GH #499, design §2 step 3)."
  (key-vector< (id a) (id b)))

(defun %snapshot-passed-p (graph)
  "True when GRAPH has an entry in *READ-SNAPSHOTS* whose START-TX-ID is
not (TM-CURRENT-EPOCH (TRANSACTION-MANAGER GRAPH)) (GH #499, design §2
\"Under a snapshot\").  Always true under a snapshot of a SLAVE-GRAPH:
a replicated apply moves the index without taking a local epoch."
  (let ((tx (and *read-snapshots* (gethash graph *read-snapshots*))))
    (and tx (or (typep graph 'slave-graph)
                (not (= (start-tx-id tx)
                        (tm-current-epoch (transaction-manager graph))))))))

(defun %validity-route (family sns rel at skey-after emit)
  "The fused validity route for CLAIM-CURRENT-VALID/10 (GH #499,
design §2): T when it answered, NIL when the caller must fall back to
CLAIM-AFTER/9's route.  Called before any candidate is emitted, so a
NIL never follows emitted rows.  It answers NIL unless the namespace SNS
names a keyword, REL is bound, AT is an instant, no read-write
transaction covers a store in scope, no store's snapshot or as-of epoch
has been passed by a commit (design §2 \"Under a snapshot\"), and the
closed set is within *VALIDITY-CLOSED-CAP*.  Every candidate it resolves
passes %VALIDITY-CANDIDATE-FILTER and the producer exclusion before
EMIT; %DERIVED-ALL follows as in %NAMESPACE-ROUTE, filtered but not
producer-excluded."
  (let ((graphs (%scope-graphs)))
    (when (and sns rel at
               (not (loop for g in graphs
                          thereis (and *transaction*
                                       (%transaction-covers-graph-p
                                        *transaction* g))))
               (notany #'%snapshot-passed-p graphs))
      (let* ((parent (graph-db.spacetime:claim-family-parent family))
             (at-key (graph-db.spacetime::%timestamp-key at))
             (accept (%validity-candidate-filter at))
             (entries (make-hash-table :test 'equal))
             (seen (make-hash-table :test 'equal))
             (count 0)
             (over nil))
        ;; The closed set: one range per store and currency from T's
        ;; end key up, its distinct tuples bounded by the cap.
        (block collect
          (loop for g in graphs
                for store from 0
                do (dolist (cur (list
                                 graph-db.spacetime::+currency-current+
                                 nil))
                     (flet ((walk ()
                              (%validity-walk-closed
                               g parent (list sns rel cur) at-key
                               (lambda (tuple)
                                 (unless (gethash tuple seen)
                                   (setf (gethash tuple seen) t)
                                   (when (> (incf count)
                                            *validity-closed-cap*)
                                     (setf over t)
                                     (return-from collect nil)))
                                 (when (%key-after-p (fifth tuple)
                                                     skey-after)
                                   (%validity-add entries store tuple))
                                 nil))))
                       (if (zerop store)
                           (walk)
                           (handler-case (walk)
                             (query-precondition-error () nil)))))))
        (when (not over)
          ;; The open bucket: one range per store and currency, a key
          ;; before the bound skipped before its node is resolved.
          (loop for g in graphs
                for store from 0
                do (dolist (cur (list
                                 graph-db.spacetime::+currency-current+
                                 nil))
                     (flet ((walk ()
                              (%validity-walk-open
                               g parent (list sns rel cur)
                               (lambda (tuple)
                                 (when (%key-after-p (fifth tuple)
                                                     skey-after)
                                   (%validity-add entries store tuple))
                                 nil))))
                       (if (zerop store)
                           (walk)
                           (handler-case (walk)
                             (query-precondition-error () nil))))))
          ;; Merge by key, own store first; within a store, id order.
          (dolist (key (sort (alexandria:hash-table-keys entries)
                             #'less-than))
            (let ((group (gethash key entries)))
              (loop for store from 0 below (length graphs)
                    do (let ((nodes
                               (loop for (s . tuple) in group
                                     when (= s store)
                                       append (%resolve-validity-candidates
                                               (nth store graphs)
                                               parent tuple))))
                         (dolist (node (sort nodes #'%validity-id-lessp))
                           (when (and (%claim-emittable-p node)
                                      (funcall accept node))
                             (funcall emit node)))))))
          ;; This run's own derivation follows, as today: no producer
          ;; exclusion, but the functor's filters apply (design §2 step 4).
          (dolist (claim (%derived-all))
            (when (funcall accept claim)
              (funcall emit claim)))
          t)))))

(def-global-prolog-functor claim-current-valid/10
    (?c ?family ?sns ?skey ?rel ?ons ?okey ?skey-after ?okey-after ?at
     cont)
  "Exactly CLAIM-AFTER/9's rows, given its first nine arguments, that
CLAIM-CURRENT/1 accepts and whose validity possibly contains ?AT
(CLAIM-VALID-AT/2's test), in CLAIM-AFTER/9's solution order (GH #499,
design §2).  Answers by the validity route when its conditions hold
(%VALIDITY-ROUTE), else by CLAIM-AFTER/9's route with both filters
applied before unification.  Every candidate resolved ticks once, on
every route, so a budget or deadline preempts between claims (design
§4).  The compiler writes this goal for the fused three-goal text; it
may be written by hand, except in a rule body (GH #499).  Trap: ?AT is
read when this goal is called, so a ?AT the claim goal binds is free
here and fails every claim; the rewrite leaves that shape alone
(design §3)."
  (let* ((family (%family-or-ill-typed ?family))
         (at (%instant-arg ?at))
         (c (%prolog-index-bound ?c))
         (sns-arg (%prolog-index-bound ?sns))
         (ons-arg (%prolog-index-bound ?ons))
         (sns (%namespace-keyword sns-arg))
         (ons (%namespace-keyword ons-arg))
         (skey (%prolog-index-bound ?skey))
         (okey (%prolog-index-bound ?okey))
         (rel (%prolog-index-bound ?rel))
         (skey-after (%prolog-index-bound ?skey-after))
         (okey-after (%prolog-index-bound ?okey-after))
         (parent (graph-db.spacetime:claim-family-parent family))
         (binary (graph-db.spacetime:claim-family-object family)))
    (flet ((emit (claim)
             ;; The route's emission path (design §2 step 3): the key
             ;; bounds, then unification.  %VALIDITY-ROUTE excludes the
             ;; producers of what it resolves; %DERIVED-ALL goes through
             ;; here unfiltered by producers, as %CLAIM-GOAL's does
             ;; (GH #333).
             (when (or (not (typep claim parent))
                       (and (%key-after-p
                             (graph-db.spacetime:claim-subject-key claim)
                             skey-after)
                            (%key-after-p
                             (and (typep claim binary)
                                  (graph-db.spacetime:claim-object-key
                                   claim))
                             okey-after)))
               (%unify-claim claim ?c ?sns ?skey ?rel ?ons ?okey family
                             cont))))
      (or (and (eq (%claim-route (node-p c) sns-arg sns ons-arg ons
                                 skey okey rel)
                    :subject-vocabulary)
               (%validity-route family sns rel at skey-after #'emit))
          (%claim-goal ?c ?family ?sns ?skey ?rel ?ons ?okey
                       skey-after okey-after cont
                       :filter (%validity-candidate-filter at))))))

(def-global-prolog-functor claim-standing/2 (?c ?s cont)
  "?C's standing as the lowercase wire string (\"inferred\"), the same
shape a namespace answers in; a bound ?S filters instead (spec §4)."
  (let ((c (%claim-arg ?c)))
    (when c
      (%yield (?s (%keyword-string (graph-db.spacetime:claim-standing c)))
        (funcall cont)))))

(def-global-prolog-functor claim-relation/2 (?c ?r cont)
  "?C's relation, a canonical string; a bound ?R filters instead."
  (let ((c (%claim-arg ?c)))
    (when c
      (%yield (?r (graph-db.spacetime:claim-relation c))
        (funcall cont)))))

(def-global-prolog-functor claim-rule-version/2 (?c ?v cont)
  "?C's rule version, NIL when it has none -- NIL is a solution here, not
a failure, so a claim no rule wrote still answers."
  (let ((c (%claim-arg ?c)))
    (when c
      (%yield (?v (graph-db.spacetime:claim-rule-version c))
        (funcall cont)))))

(defun %producer-candidates (producer)
  "Every claim PRODUCER wrote in every store in scope, from the producer
index of each family registered in this image.  *CLAIM-FAMILIES* is
image-wide, not per graph, so a family a store's schema does not carry is
skipped -- own store included, unlike %SCOPE-LOOKUP, since the family
loop was always cross-family: that is what QUERY-PRECONDITION-ERROR means
here, not a fault to report (ruling S3-R1)."
  (let ((out '())
        (graphs (%scope-graphs)))
    (dolist (family (alexandria:hash-table-values
                     graph-db.spacetime::*claim-families*)
                    (nreverse out))
      (let ((parent (graph-db.spacetime:claim-family-parent family)))
        (dolist (graph graphs)
          (handler-case
              (dolist (c (index-lookup graph parent
                                       +claim-producer-index-slots+
                                       producer))
                (push c out))
            ;; Also the condition a wrong component count signals
            ;; (%INDEX-BOUNDS, index.lisp) -- safe only while this index
            ;; is arity 1 and PRODUCER a bare scalar; a multi-slot one
            ;; would read a shape error as "no candidates".
            (query-precondition-error () nil)))))))

(def-global-prolog-functor claim-producer/2 (?c ?p cont)
  "?C's producer.  With ?C unbound and ?P a producer name it generates
instead: every claim ?P wrote, across every family each store in
*CLAIM-SCOPE* indexes (spec §10, GH #332), or *GRAPH*'s when it is NIL --
write that goal BEFORE the CLAIM/7 goal it feeds, or ?C is bound by then
and this filters.  With neither bound there is no index to generate from
and no walk to fall back to, so the goal is refused as cost-unbounded
under a resource bound and answers nothing without one -- or with
:ALLOW-COST-UNBOUNDED, which buys that same silence rather than a walk,
there being none to buy.  Unbound means unbound: a ?C bound to NIL is a
bound non-node, so it filters and fails (spec §4, GH #334,
docs/rules.md)."
  (let ((c (%claim-arg ?c))
        (unbound (%unbound-p ?c))
        (p (%prolog-index-bound ?p)))
    (cond (c (%yield (?p (graph-db.spacetime:claim-producer c))
               (funcall cont)))
          ;; %CLAIM-ARG is NIL for a bound non-node too -- an explicit
          ;; NIL included -- and generating there is a whole
          ;; cross-family lookup that then unifies with nothing, past
          ;; %TICK's reach.  The index's answers pass the same
          ;; (producer . relation) exclusion CLAIM/7's routes apply,
          ;; and an excluded producer's own relation is answered from
          ;; this run's derivation instead (GH #333, C1, M3).
          ((and unbound (stringp p))
           (dolist (claim
                    (append (%exclude-producers (%producer-candidates p))
                            (when (%excluded-producer-p p)
                              (%derived-of-producer p))))
             (%yield (?c claim) (funcall cont))))
          ;; Nothing bound routes nowhere, so CLAIM/7's refusal rather
          ;; than silence.  A bound ?P that is a string naming no
          ;; producer still answers empty, as an unresolvable namespace
          ;; does; a ?P bound to NIL is not a producer name and lands
          ;; here.
          ((and unbound (null p)
                (not *allow-cost-unbounded*)
                (or *inference-budget* *query-deadline*))
           (error 'prolog-cost-unbounded-error
                  :functor 'claim-producer/2)))))

(def-global-prolog-functor rule-delta/2 (?c ?rel cont)
  "?C over *RULE-DELTA*'s claims of relation ?REL (a string); a bound
?C succeeds only when it is one of them; with ?REL free, every delta
claim with ?REL bound to its relation (#469).  Nothing without a delta
bound.  Withheld from free text (*PROLOG-EXCLUDED-PREDICATES*): a rule
body cannot name it, the fixpoint loop injects it (GH #333)."
  (let ((c (%claim-arg ?c))
        (unbound (%unbound-p ?c))
        (rel (%prolog-index-bound ?rel)))
    (when *rule-delta*
      (cond ((stringp rel)
             (let ((claims (gethash rel *rule-delta*)))
               (cond (c (when (member c claims) (funcall cont)))
                     (unbound (dolist (claim claims)
                                (%yield (?c claim) (funcall cont)))))))
            ;; ?REL free: a family-wide read's variant (#469); every
            ;; delta claim, its relation bound alongside.
            ((%unbound-p ?rel)
             (maphash (lambda (r claims)
                        (cond (c (when (member c claims)
                                   (%yield (?rel r) (funcall cont))))
                              (unbound
                               (dolist (claim claims)
                                 (%yield (?rel r)
                                   (%yield (?c claim) (funcall cont)))))))
                      *rule-delta*))))))
