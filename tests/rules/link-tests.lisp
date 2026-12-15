;;;; tests/rules/link-tests.lisp -- the rules layer over link claims:
;;;; claims stored as the edge between their ends (GH #630;
;;;; docs/superpowers/specs/2026-12-14-claims-as-edges-design.md, 5.5).
;;;; Own graph name and family, so the suite's other fixtures and their
;;;; lookup counts are as they were.

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *link-graph-name* :graph-db-rules-link-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *link-graph-name* graph-db::*schema-node-metadata*) nil))

(graph-db.spacetime:def-source rl-thing :graph-db-rules-link-test
    ((thing-id :initarg :thing-id :accessor rl-thing-id))
  :identity     (:namespace :rl-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "RL fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

;; A family with links.  RL-KNOWS is written by a sensor; RL-KNOWN-BY
;; is a rule's head; RL-TAG and RL-GHOST stay vertex claims.
(def-claim-classes rtl-claim :graph-db-rules-link-test :links t)
(graph-db.spacetime:def-claim-link rtl-claim rl-knows
  :graph-db-rules-link-test)
(graph-db.spacetime:def-claim-link rtl-claim rl-known-by
  :graph-db-rules-link-test)
(graph-db.rules:def-rules-schema :graph-db-rules-link-test)

(defmacro with-link-rules-graph ((g) &body body)
  "A fresh on-disk graph named *LINK-GRAPH-NAME*, the node cache off."
  (let ((dir (gensym "DIR")))
    `(let* ((graph-db::*cache-enabled* nil)
            (,dir (graph-db-test-scratch:make-scratch-directory
                   "graph-db-rules-link"))
            (,g (make-graph *link-graph-name* (namestring ,dir)
                            :buffer-pool-size 1000)))
       (unwind-protect (let ((graph-db:*graph* ,g)) ,@body)
         (ignore-errors (close-graph ,g))))))

(defun rl-claim (g subject relation object &optional (producer "scan"))
  "An RTL-CLAIM from the thing SUBJECT: to the thing OBJECT (a key),
to a (NAMESPACE . KEY) pair, or unary for NIL.  In the caller's
transaction."
  (apply #'graph-db.spacetime:make-claim 'rtl-claim :graph g
         :subject-namespace :rl-things :subject-key subject
         :relation relation :producer producer :standing :observed
         (cond ((null object) '())
               ((consp object) (list :object-namespace (car object)
                                     :object-key (cdr object)))
               (t (list :object-namespace :rl-things
                        :object-key object)))))

(defun rl-seed (g)
  "Things a, b, c.  Links: a rl-knows b, b rl-knows c.  Vertex claims:
a up; a rl-tag x; a rl-ghost nobody, whose object has no node."
  (with-transaction ((graph-db::transaction-manager g))
    (dolist (key '("a" "b" "c"))
      (make-rl-thing :graph g :thing-id key)))
  (with-transaction ((graph-db::transaction-manager g))
    (rl-claim g "a" "rl-knows" "b")
    (rl-claim g "b" "rl-knows" "c")
    (rl-claim g "a" "up" nil)
    (rl-claim g "a" "rl-tag" '(:tag . "x"))
    (rl-claim g "a" "rl-ghost" "nobody")))

(defun rl-links (g relation)
  "The current RTL-CLAIMs of RELATION as (subject object) keys, sorted."
  (sort (loop for c in (graph-db.spacetime:claims-by-relation
                        g 'rtl-claim relation)
              when (claim-current-p c)
                collect (list (claim-subject-key c) (claim-object-key c)))
        #'string< :key #'first))

(defvar *rl-bound* nil
  "A claim a test hands to a query through LISP/2.")

(defparameter *known-by-head*
  "(claim ?c rtl-claim \"rl-things\" ?o \"rl-known-by\" \"rl-things\" ?s)")

(defparameter *known-by-body*
  "(claim ?p rtl-claim \"rl-things\" ?s \"rl-knows\" \"rl-things\" ?o)
   (claim-current ?p)")

(defun write-known-by (g)
  (write-rule g :name "known-by" :version "1" :family "rtl-claim"
                :head *known-by-head* :body *known-by-body*))

;;; --- CLAIM/7 and its variants (design 5.5) ----------------------------------

(test claim-reads-a-link-claim-on-every-route
  (with-link-rules-graph (g)
    (rl-seed g)
    (flet ((sorted (rows) (sort (mapcar #'first rows) #'string<)))
      ;; subject, relation
      (is (equal '("b")
                 (sorted (select (:max-inferences 1000) (?o)
                           (claim ?c rtl-claim "rl-things" "a" "rl-knows"
                                  ?ons ?o)))))
      ;; subject
      (is (equal '("rl-ghost" "rl-knows" "rl-tag" "up")
                 (sorted (select (:max-inferences 1000) (?r)
                           (claim ?c rtl-claim "rl-things" "a" ?r
                                  ?ons ?o)))))
      ;; object
      (is (equal '("a")
                 (sorted (select (:max-inferences 1000) (?s)
                           (claim ?c rtl-claim ?sns ?s ?r
                                  "rl-things" "b")))))
      ;; subject namespace, object namespace
      (is (= 5 (length (select (:max-inferences 5000) (?c)
                         (claim ?c rtl-claim "rl-things" ?s ?r
                                ?ons ?o)))))
      (is (equal '("a" "a" "b")
                 (sorted (select (:max-inferences 5000) (?s)
                           (claim ?c rtl-claim ?sns ?s ?r
                                  "rl-things" ?o)))))
      ;; the family walk
      (is (= 5 (length (select (:allow-cost-unbounded t) (?c)
                         (claim ?c rtl-claim ?sns ?s ?r ?ons ?o)))))
      ;; a bound claim: the edge itself, read as binary
      (let ((link (first (graph-db.spacetime:claims-touching
                          g 'rtl-claim :rl-things "a" :role :subject
                          :relation "rl-knows"))))
        (is (typep link 'rl-knows))
        (is (equal '(("rl-knows" "rl-things" "b"))
                   (let ((*rl-bound* link))
                     (select (:max-inferences 1000) (?r ?ons ?o)
                       (lisp ?c *rl-bound*)
                       (claim ?c rtl-claim ?sns ?s ?r ?ons ?o)))))))))

(test the-claim-variants-read-link-claims
  (with-link-rules-graph (g)
    (rl-seed g)
    ;; CLAIM-AFTER/9: the key bounds hold for a link claim too.
    (is (equal '(("b" "c"))
               (select (:max-inferences 5000) (?s ?o)
                 (claim-after ?c rtl-claim "rl-things" ?s "rl-knows"
                              "rl-things" ?o "a" nil))))
    (is (null (select (:max-inferences 5000) (?s ?o)
                (claim-after ?c rtl-claim "rl-things" ?s "rl-knows"
                             "rl-things" ?o nil "c"))))
    ;; CLAIM-TOUCHED-AFTER/4.
    (is (= 5 (length (select (:max-inferences 5000) (?c)
                       (claim-touched-after ?c ?t "2026-01-01"
                                            rtl-claim)))))
    ;; CLAIM-ABSENT/7: an absence stored as a link claim.
    (with-transaction ((graph-db::transaction-manager g))
      (graph-db.spacetime:make-claim
       'rtl-claim :graph g :subject-namespace :rl-things
       :subject-key "c" :relation "rl-knows" :producer "scan"
       :standing :determined-empty :object-namespace :rl-things
       :object-key "a"))
    (is (equal '(("c" "a"))
               (select (:max-inferences 5000) (?s ?o)
                 (claim-absent ?c rtl-claim "rl-things" ?s "rl-knows"
                               "rl-things" ?o))))))

;;; --- a rule over links ------------------------------------------------------

(test a-rule-whose-head-is-a-link-writes-edges
  "The head's relation is a link, so each derived claim is an edge
between its ends' nodes; a rerun keeps them, and a premise that goes
takes its conclusion with it."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let* ((rule (write-known-by g))
           (report (graph-db.rules:run-rule g rule)))
      (is (null (graph-db.rules:rule-report-refusals report)))
      (is (= 2 (graph-db.rules:rule-report-derived report)))
      (is (equal '(("b" "a") ("c" "b")) (rl-links g "rl-known-by")))
      (is (every (lambda (c) (typep c 'rl-known-by))
                 (graph-db.spacetime:claims-by-relation
                  g 'rtl-claim "rl-known-by")))
      ;; A walk from b reaches a by the derived edge.
      (let ((b (first (graph-db:index-lookup g 'rl-thing '(thing-id)
                                             "b"))))
        (is (equal '("a")
                   (mapcar (lambda (e)
                             (rl-thing-id
                              (graph-db:lookup-vertex (graph-db:to e)
                                                      :graph g)))
                           (graph-db:outgoing-edges
                            b :graph g :edge-type 'rl-known-by)))))
      (let ((again (graph-db.rules:run-rule g rule)))
        (is (= 0 (graph-db.rules:rule-report-derived again)))
        (is (= 0 (graph-db.rules:rule-report-swept again))))
      (with-transaction ((graph-db::transaction-manager g))
        (retract-claim (first (graph-db.spacetime:claims-touching
                               g 'rtl-claim :rl-things "a"
                               :role :subject :relation "rl-knows"))))
      (let ((after (graph-db.rules:run-rule g rule)))
        (is (= 1 (graph-db.rules:rule-report-swept after)))
        (is (equal '(("c" "b")) (rl-links g "rl-known-by")))))))

(test a-rule-concluding-a-link-relation-with-a-value-writes-a-vertex
  "RL-KNOWN-BY is a link, and \"tag\" has no source, so a head that
names a tag as its object is a property: a vertex claim, no refusal
(design 5.4, the rule of 2026-12-15)."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let* ((rule (write-rule
                  g :name "tagged" :version "1" :family "rtl-claim"
                    :head "(claim ?c rtl-claim \"rl-things\" ?s
                                  \"rl-known-by\" \"tag\" ?o)"
                    :body "(claim ?p rtl-claim \"rl-things\" ?s
                                  \"rl-tag\" \"tag\" ?o)"))
           (report (graph-db.rules:run-rule g rule)))
      (is (null (graph-db.rules:rule-report-refusals report)))
      (is (= 1 (graph-db.rules:rule-report-derived report)))
      (let ((derived (graph-db.spacetime:claims-by-relation
                      g 'rtl-claim "rl-known-by")))
        (is (= 1 (length derived)))
        (is (typep (first derived) 'rtl-claim-binary))
        (is (equal "x" (graph-db.spacetime:claim-object-key
                        (first derived))))))))

(test a-derived-link-whose-end-has-no-node-is-a-refusal
  "A head that names an end with no node cannot be an edge.  The run
refuses under its own tag and writes nothing (design 5.3)."
  (with-link-rules-graph (g)
    (rl-seed g)
    (let* ((rule (write-rule
                  g :name "ghosts" :version "1" :family "rtl-claim"
                    :head *known-by-head*
                    :body "(claim ?p rtl-claim \"rl-things\" ?s
                                  \"rl-ghost\" \"rl-things\" ?o)"))
           (report (graph-db.rules:run-rule g rule)))
      (is (eq :link-endpoint (refusal-tag report)))
      (is (search "nobody" (refusal-text report)))
      (is (null (rl-links g "rl-known-by"))))))

(test a-citation-resolves-a-link-premise
  "A derivation names its premise by identity key, which does not say
how the premise is stored (design 2)."
  (with-link-rules-graph (g)
    (rl-seed g)
    (graph-db.rules:run-rule g (write-known-by g))
    (let ((premise (first (graph-db.spacetime:claims-touching
                           g 'rtl-claim :rl-things "a" :role :subject
                           :relation "rl-knows")))
          (derived (first (graph-db.spacetime:claims-touching
                           g 'rtl-claim :rl-things "b" :role :subject
                           :relation "rl-known-by"))))
      (is (typep premise 'rl-knows))
      (is (typep derived 'rl-known-by))
      (is (equalp (list (graph-db:id premise))
                  (mapcar #'graph-db:id
                          (graph-db.rules:premises-of g derived))))
      (is (equalp (list (graph-db:id derived))
                  (mapcar #'graph-db:id
                          (graph-db.rules:dependents-of g premise)))))))

(test a-rule-is-refused-for-a-store-that-lacks-its-family
  "The store check asks for the family, not for its parent among the
vertex types: with links the parent is a mix-in (design 5.5)."
  (with-rules-graph (g)
    (let ((report (graph-db.rules:run-rule
                   g (graph-db.rules:make-rule-spec
                      :name "known-by" :version "1" :family "rtl-claim"
                      :head *known-by-head* :body *known-by-body*))))
      (is (eq :rule (refusal-tag report))))))

;;; --- forward evaluation -----------------------------------------------------

(test a-committed-link-claim-reaches-a-standing-rule
  "The commit of a link claim is in the delta: the rule's conclusion
is derived in the step that commit sets off, and is lost when the
premise is retracted."
  (with-link-rules-graph (g)
    (rl-seed g)
    (write-known-by g)
    (graph-db.rules:enable-forward-rules g)
    (unwind-protect
         (progn
           (is (equal '(("b" "a") ("c" "b")) (rl-links g "rl-known-by")))
           (with-transaction ((graph-db::transaction-manager g))
             (rl-claim g "c" "rl-knows" "a"))
           (is (equal '(("a" "c") ("b" "a") ("c" "b"))
                      (rl-links g "rl-known-by")))
           (is (null (getf (graph-db.rules:forward-rules-status g)
                           :failures)))
           (with-transaction ((graph-db::transaction-manager g))
             (retract-claim (first (graph-db.spacetime:claims-touching
                                    g 'rtl-claim :rl-things "c"
                                    :role :subject
                                    :relation "rl-knows"))))
           (is (equal '(("b" "a") ("c" "b"))
                      (rl-links g "rl-known-by"))))
      (graph-db.rules:disable-forward-rules g))))

(test a-production-fires-on-a-link-claim
  (with-link-rules-graph (g)
    (let ((*fired* '()))
      (with-production ("link-watch"
                        :version "1" :family rtl-claim
                        :body "(claim ?p rtl-claim \"rl-things\" ?s
                                      \"rl-knows\" \"rl-things\" ?o)
                               (claim-current ?p)"
                        :action (note-firing "link-watch"))
        (graph-db.rules:enable-forward-rules g)
        (unwind-protect
             (progn
               ;; Committed while the production is listening: a
               ;; first run alone fires no action.
               (rl-seed g)
               (is (equal '(:added :added) (mapcar #'second (fired))))
               (is (= 2 (length (firings g "link-watch"))))
               (with-transaction ((graph-db::transaction-manager g))
                 (retract-claim
                  (first (graph-db.spacetime:claims-touching
                          g 'rtl-claim :rl-things "a" :role :subject
                          :relation "rl-knows"))))
               (is (equal '(:added :added :lost)
                          (mapcar #'second (fired)))))
          (graph-db.rules:disable-forward-rules g))))))

(test a-link-goal-is-a-store-read-to-a-standing-query
  "The goal DEF-EDGE generates for a link class reads the store past
the delta, as RELATED/3 does."
  (is (eq :store-read
          (graph-db.rules::%functor-class '(rl-knows ?a ?b))))
  (is (eq :store-read
          (graph-db.rules::%functor-class '(rl-knows ?a ?b ?w)))))

(test a-rule-walks-links-as-of-its-evaluation-instant
  "A body goal that walks a link tests the link's validity at the
run's own instant, as NOW/1 and CLAIM-VALID-AT/2 in the same body do:
one run has one clock (GH #630, design 5.9)."
  (with-link-rules-graph (g)
    (with-transaction ((graph-db::transaction-manager g))
      (make-rl-thing :graph g :thing-id "a")
      (make-rl-thing :graph g :thing-id "b"))
    (with-transaction ((graph-db::transaction-manager g))
      (rl-claim g "a" "rl-tag" '(:tag . "x"))
      ;; Valid in January 2026 only.
      (graph-db.spacetime:make-claim
       'rtl-claim :graph g :subject-namespace :rl-things
       :subject-key "a" :relation "rl-knows" :producer "scan"
       :standing :observed :object-namespace :rl-things
       :object-key "b"
       :extent (interval (ts 2026 1 1) (ts 2026 2 1))))
    (let ((rule (write-rule
                 g :name "reaches" :version "1" :family "rtl-claim"
                   :head "(claim ?c rtl-claim \"rl-things\" ?s
                                 \"rl-reaches\" \"tag\" ?o)"
                   :body "(claim ?p rtl-claim \"rl-things\" ?s
                                 \"rl-tag\" \"tag\" ?x)
                          (find-by-slot ?a rl-thing thing-id ?s)
                          (rl-knows ?a ?b)
                          (node-slot-value ?b thing-id ?o)")))
      (flet ((derived-at (instant)
               (let ((graph-db::*evaluation-instant* instant))
                 (graph-db.rules:run-rule g rule))
               (length (rl-links g "rl-reaches"))))
        (is (= 1 (derived-at (ts 2026 1 15))))
        (is (= 0 (derived-at (ts 2026 6 1))))))))
