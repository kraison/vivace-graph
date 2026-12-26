;;;; prolog-functors.lisp's paths no suite took (GH #604): the runtime
;;;; functors a meta-call or a variable goal reaches, the failing arm of
;;;; each test functor, the graph functors' bindings, and the defects
;;;; the triage found.

(in-package #:graph-db/test)

(def-suite prolog-functors-paths-suite
  :description "prolog-functors.lisp: meta-calls, failing arms, bindings."
  :in graph-db-suite)

(in-suite prolog-functors-paths-suite)

(defvar *pfp-value* nil
  "A special variable the lisp/2 and lispp/1 tests read and set.")

(defun pfp-people ()
  "Persons A, B and C, A knows B (weight 2.5), C knows B, A likes B.
Returns the three persons."
  (let (a b c)
    (with-transaction ()
      (setq a (make-g-person :name "A")
            b (make-g-person :name "B")
            c (make-g-person :name "C"))
      (make-g-knows :from a :to b :weight 2.5)
      (make-g-knows :from c :to b)
      (make-g-likes :from a :to b))
    (values a b c)))

(defmacro with-pfp-params ((&rest plist) &body body)
  "BODY with *QUERY-PARAMS* holding PLIST's pairs, for PARAM/2 to bind
a query variable to a Lisp value at run time."
  `(let ((graph-db::*query-params*
           (list ,@(loop for (k v) on plist by #'cddr
                         collect `(cons ,k ,v)))))
     ,@body))

(defun pfp-name (x)
  "X's name when it is a node, else X."
  (if (graph-db::node-p x) (slot-value x 'name) x))

(defun pfp-names (rows)
  "ROWS with every node replaced by its name, sorted."
  (sort (mapcar (lambda (row)
                  (if (listp row) (mapcar #'pfp-name row) (pfp-name row)))
                rows)
        #'string< :key (lambda (x) (format nil "~S" x))))

(defun pfp-holds-p (goal)
  "True when GOAL holds: a query built at run time, as
NUMBER-GOAL-HOLDS-P builds one, for a goal per argument position."
  (and (eval `(select-flat (?r) ,goal (= ?r :ok))) t))

(defun pfp-infinity ()
  "A double-float infinity, or NIL where this Lisp makes none plainly."
  #+sbcl sb-ext:double-float-positive-infinity
  #+ccl (let ((big most-positive-double-float)) (* big 2)) ; traps off
  #-(or sbcl ccl) nil)

(defun pfp-error-ball (thunk)
  "The ball of the PROLOG-ERROR THUNK signals, or :NO-ERROR."
  (handler-case (progn (funcall thunk) :no-error)
    (graph-db:prolog-error (c) (graph-db:prolog-error-ball c))))

;;; ---------------------------------------------------------------------
;;; The plain functors' failing arms
;;; ---------------------------------------------------------------------

(test cost-unbounded-names-read-a-symbol-without-an-arity
  "A classified symbol with no /ARITY is named whole (GH #604)."
  (unwind-protect
       (progn
         (graph-db:declare-functor-cost-unbounded 'pfp-no-arity)
         (is (member "PFP-NO-ARITY" (graph-db:cost-unbounded-predicate-names)
                     :test #'string=)))
    (remhash 'pfp-no-arity graph-db::*cost-unbounded-functors*)))

(test io-functors-use-the-standard-streams
  "read/1 unifies the next form of *STANDARD-INPUT*, failing when it
does not unify; write/1 and nl/0 print to *STANDARD-OUTPUT*."
  (with-test-graph (g)
    (declare (ignore g))
    (with-input-from-string (*standard-input* "42 43")
      (is (equal '(42) (select-flat (?x) (read ?x))))
      (is (null (select-flat (?r) (read 7) (= ?r :ok)))))
    (is (string= (format nil "hi~%")
                 (with-output-to-string (*standard-output*)
                   (select-flat (?r) (write "hi") (nl) (= ?r :ok)))))))

(test runtime-test-functors-fail-where-their-test-fails
  "=/2 meta-called, >=/2 and atom/1 each fail when their test does
not hold, and atom/1 holds of an atom."
  (with-test-graph (g)
    (declare (ignore g))
    (is (null (select-flat (?r) (= ?g (= 1 2)) (call ?g) (= ?r :ok))))
    (is (null (select-flat (?x) (= ?x 1) (>= ?x 2))))
    (is (null (select-flat (?r) (lisp ?x (list 1 2)) (atom ?x) (= ?r :ok))))
    (is (equal '(:ok) (select-flat (?r) (lisp ?x 1) (atom ?x) (= ?r :ok))))))

(test not-in-list-tests-node-membership
  "not-in-list/2 holds of a node missing from a list of nodes, and
fails for one in it."
  (with-test-graph (g)
    (declare (ignore g))
    (multiple-value-bind (a b c) (pfp-people)
      (with-pfp-params (:a a :c c :l (list a b))
        (is (null (select-flat (?r) (param ?a :a) (param ?l :l)
                               (not-in-list ?a ?l) (= ?r :ok))))
        (is (equal '(:ok) (select-flat (?r) (param ?c :c) (param ?l :l)
                                       (not-in-list ?c ?l) (= ?r :ok))))))))

(test not-in-list-compares-any-value
  "not-in-list/2 compares items that are no nodes as ==/2 does, and reads
through a variable in the list (GH #628)."
  (with-test-graph (g)
    (declare (ignore g))
    (flet ((holds-p (item list)
             (with-pfp-params (:i item :l list)
               (and (select-flat (?r) (param ?i :i) (param ?l :l)
                                 (not-in-list ?i ?l) (= ?r :ok))
                    t))))
      (loop for (item list) in '((2 (1 2)) (2.0 (1 2)) ("a" ("b" "a"))
                                 (foo (bar foo)) ((1 "x") ((1 "x")))
                                 (nil (1 nil)) (2 #(1 2)))
            do (is (not (holds-p item list)) "~S is in ~S" item list))
      (loop for (item list) in '((3 (1 2)) ("A" ("b" "a")) (baz (bar foo))
                                 ((1 "y") ((1 "x"))) (nil (1 2)) (1 ()))
            do (is-true (holds-p item list) "~S is not in ~S" item list)))
    (multiple-value-bind (a b) (pfp-people)
      (with-pfp-params (:a a :b b)
        (is (null (select-flat (?r) (param ?a :a) (param ?b :b)
                               (= ?x ?a) (not-in-list ?a (?b ?x))
                               (= ?r :ok))))
        (is (equal '(:ok) (select-flat (?r) (param ?a :a) (param ?b :b)
                                       (not-in-list ?a (?b 1 "a"))
                                       (= ?r :ok))))))))

(test lisp-escapes-take-each-kind-of-form
  "lisp/2 on a form, a special variable and a constant, failing when
?RESULT does not unify; lispp/1 on each, the value discarded."
  (with-test-graph (g)
    (declare (ignore g))
    (let ((*pfp-value* 5))
      (is (null (select-flat (?r) (lisp 6 (+ 2 3)) (= ?r :ok))))
      (is (equal '(5) (select-flat (?x) (lisp ?x *pfp-value*))))
      (is (null (select-flat (?r) (lisp 6 *pfp-value*) (= ?r :ok))))
      (is (equal '(42) (select-flat (?x) (lisp ?x 42))))
      (is (null (select-flat (?r) (lisp 6 42) (= ?r :ok))))
      (is (equal '(:ok) (select-flat (?r) (lispp (setf *pfp-value* 7))
                                     (= ?r :ok))))
      (is (= 7 *pfp-value*))
      (is (equal '(:ok) (select-flat (?r) (lispp *pfp-value*) (= ?r :ok))))
      (is (equal '(:ok) (select-flat (?r) (lispp 42) (= ?r :ok)))))))

(test regex-param-and-is-fail-where-they-cannot-hold
  "regex-match/2 fails on a non-string; param/2 on a missing key; is/2
on an unbound expression and on a result that does not unify."
  (with-test-graph (g)
    (declare (ignore g))
    (is (null (select-flat (?r) (regex-match 42 "x42") (= ?r :ok))))
    (is (null (select-flat (?r) (regex-match "4" 42) (= ?r :ok))))
    (with-pfp-params (:a 1)
      (is (equal '(1) (select-flat (?x) (param ?x :a))))
      (is (null (select-flat (?x) (param ?x :b)))))
    (is (null (select-flat (?r) (is ?x (+ ?y 1)) (= ?r :ok))))
    (is (null (select-flat (?r) (is 6 (+ 2 3)) (= ?r :ok))))
    (is (equal '(5) (select-flat (?x) (is ?x (+ 2 3)))))))

(test valid-date-p-takes-a-date-string-only
  "valid-date-p/1 holds of a date string, bound at run time or not, and
fails on a bad month or a non-string."
  (with-test-graph (g)
    (declare (ignore g))
    (is (equal '(:ok) (select-flat (?r) (lisp ?d "2026-08-28")
                                   (valid-date-p ?d) (= ?r :ok))))
    (is (null (select-flat (?r) (valid-date-p "2026-13-28") (= ?r :ok))))
    (is (null (select-flat (?r) (valid-date-p 20260828) (= ?r :ok))))))

;;; ---------------------------------------------------------------------
;;; The runtime solver, %SOLVE, and the functors that meta-call it
;;; ---------------------------------------------------------------------

(test meta-call-solves-each-kind-of-goal
  "%SOLVE on every kind of goal a variable can hold: a bare atom, the
control words, a nested call, a variable head, call/N on an atom, and
the errors for an unbound goal and a non-symbol head (GH #604)."
  (with-test-graph (g)
    (declare (ignore g))
    (flet ((solve (goal)
             (with-pfp-params (:g goal)
               (select-flat (?r) (param ?g :g) (call ?g) (= ?r :ok)))))
      (is (equal '(:ok) (solve 'true)))
      (is (null (solve 'fail)))
      (is (equal '(:ok) (solve '(true))))
      (is (null (solve '(fail))))
      (is (equal '(:ok) (solve '(!))))
      (is (equal '(:ok) (solve '(cut))))
      (is (equal '(:ok) (solve '(call (numberp 3)))))
      (is (null (solve '(call (numberp a))))))
    (is (equal '(:ok) (select-flat (?r) (lisp ?h 'numberp) (= ?g (?h 3))
                                   (call ?g) (= ?r :ok))))
    (is (equal '(:ok) (select-flat (?r) (lisp ?g 'numberp) (call ?g 3)
                                   (= ?r :ok))))
    (is (equal '(:error :instantiation-error nil)
               (pfp-error-ball
                (lambda () (select-flat (?r) (call ?g) (= ?r :ok))))))
    (is (equal '(:error (:type-error :callable 42) nil)
               (pfp-error-ball
                (lambda ()
                  (with-pfp-params (:g '(42 1))
                    (select-flat (?r) (param ?g :g) (call ?g)
                                 (= ?r :ok)))))))))

(test throw-of-an-unbound-ball-is-an-instantiation-error
  "throw/1 of an unbound variable signals instantiation_error."
  (with-test-graph (g)
    (declare (ignore g))
    (is (equal '(:error :instantiation-error nil)
               (pfp-error-ball
                (lambda () (select-flat (?r) (throw ?b) (= ?r :ok))))))))

(test catch-gives-a-ball-less-error-a-system-error-ball
  "A PROLOG-ERROR signalled with no ball reaches catch/3's catcher as
(:error (:system-error TEXT) nil)."
  (with-test-graph (g)
    (declare (ignore g))
    (let ((ball (first (select-flat (?b)
                         (catch (retract g-knows ?x ?y) ?b true)))))
      (is (eq :error (first ball)))
      (is (eq :system-error (first (second ball))))
      (is (search "cowardly" (second (second ball)))))))

(test runtime-control-functors-agree-with-the-compiled-forms
  "if/3, once/1, forall/2 and not/1 meta-called answer as their
compiler macros do."
  (with-test-graph (g)
    (declare (ignore g))
    (is (equal '(:else) (select-flat (?r)
                          (= ?g (if (fail) (= ?r :then) (= ?r :else)))
                          (call ?g))))
    (is (equal '(:then) (select-flat (?r)
                          (= ?g (if (true) (= ?r :then) (= ?r :else)))
                          (call ?g))))
    (is (equal '(1) (select-flat (?x) (= ?g (once (or (= ?x 1) (= ?x 2))))
                                 (call ?g))))
    (is (equal '(:ok) (select-flat (?r)
                        (= ?g (forall (or (= ?x 1) (= ?x 2)) (numberp ?x)))
                        (call ?g) (= ?r :ok))))
    (is (null (select-flat (?r)
                (= ?g (forall (or (= ?x 1) (= ?x 2)) (> ?x 1)))
                (call ?g) (= ?r :ok))))
    (is (equal '(3) (select-flat (?x) (= ?x 3) (= ?g (not (= ?x 2)))
                                 (call ?g))))
    (is (null (select-flat (?x) (= ?x 3) (= ?g (not (= ?x 3))) (call ?g))))))

;;; ---------------------------------------------------------------------
;;; findall, bagof, setof and aggregate-all
;;; ---------------------------------------------------------------------

(test bagof-strips-existential-variables
  "(^ V Goal) and (^ (V...) Goal) keep V out of the witnesses, so one
bag holds every solution; without ^ there is one bag per binding.  A
goal with a non-symbol head signals type_error(callable)."
  (with-test-graph (g)
    (declare (ignore g))
    (is (equal '((1) (2))
               (select-flat (?l)
                 (bagof ?x (or (and (= ?x 1) (= ?y a))
                               (and (= ?x 2) (= ?y b)))
                        ?l))))
    (is (equal '((1 2))
               (select-flat (?l)
                 (bagof ?x (^ ?y (or (and (= ?x 1) (= ?y a))
                                     (and (= ?x 2) (= ?y b))))
                        ?l))))
    (is (equal '((1 2))
               (select-flat (?l)
                 (bagof ?x (^ (?y ?z) (or (and (= ?x 1) (= ?y a) (= ?z c))
                                          (and (= ?x 2) (= ?y b) (= ?z d))))
                        ?l))))
    ;; each part of the ^ term a variable bound at run time: OR's
    ;; variables unify at run time, and lisp/2's always do
    (is (equal '((1 2))
               (select-flat (?l)
                 (or (= ?inner (or (and (= ?x 1) (= ?y a))
                                   (and (= ?x 2) (= ?y b)))))
                 (or (= ?vs (?y)))
                 (lisp ?caret '^)
                 (bagof ?x (?caret ?vs ?inner) ?l))))
    (is (equal '(:error (:type-error :callable 42) nil)
               (pfp-error-ball
                (lambda () (select-flat (?l) (bagof ?x (42 ?x) ?l))))))))

(test setof-sorts-by-the-standard-order-of-terms
  "setof/3 orders Var < Number < Char < Symbol < String < Node < Cons <
anything else, each kind among its own, and drops duplicates."
  (with-test-graph (g)
    (declare (ignore g))
    (multiple-value-bind (a b) (pfp-people)
      (let* ((set (with-pfp-params (:a a :b b)
                    (first
                     (select-flat (?l)
                       (setof ?x (or (param ?x :b) (= ?x "b") (= ?x 2)
                                     (= ?x b) (= ?x #\c) (= ?x (1 2))
                                     (= ?x (2)) (= ?x 1) (= ?x "a")
                                     (= ?x a) (= ?x #\a) (= ?x (1 1))
                                     (lisp ?x (vector 1)) (= ?x ?v1)
                                     (lisp ?x (vector 2)) (= ?x ?v2)
                                     (param ?x :a) (= ?x 2) (param ?x :a))
                              ?l)))))
             (nodes (sort (list a b) #'string< :key #'string-id)))
        (is (= 17 (length set)))
        (is (every #'graph-db::var-p (subseq set 0 2)))
        (is (< (graph-db::var-name (first set))
               (graph-db::var-name (second set))))
        (is (equalp (append (list 1 2 #\a #\c 'a 'b "a" "b")
                            (mapcar #'pfp-name nodes)
                            '((1 1) (1 2) (2) #(1) #(2)))
                    (mapcar #'pfp-name (subseq set 2))))))))

(test aggregates-fail-when-the-result-does-not-unify
  "findall/3, bagof/3 and aggregate-all/3 meta-called fail when their
result does not unify with what they collected."
  (with-test-graph (g)
    (declare (ignore g))
    (is (null (select-flat (?r) (findall ?x (or (= ?x 1) (= ?x 2)) (2 1))
                           (= ?r :ok))))
    (is (null (select-flat (?r) (bagof ?x (or (= ?x 1) (= ?x 2)) (2 1))
                           (= ?r :ok))))
    (is (equal '(2) (select-flat (?n)
                      (= ?g (aggregate-all count (or (= ?x 1) (= ?x 2)) ?n))
                      (call ?g))))
    (is (null (select-flat (?r)
                (= ?g (aggregate-all count (or (= ?x 1) (= ?x 2)) 5))
                (call ?g) (= ?r :ok))))))

;;; ---------------------------------------------------------------------
;;; select/2
;;; ---------------------------------------------------------------------

(test select-projects-limits-and-streams-each-way
  "select/2 with :limit 0 collects nothing; with :flat and :callback it
streams values; a graph-db symbol is projected as its name, also
inside a (NAME ?var) spec; under trace it reports each row."
  (with-test-graph (g)
    (declare (ignore g))
    (is (null (select (:limit 0) (?x) (or (= ?x 1) (= ?x 2)))))
    (let ((rows nil))
      (is (= 2 (select (:flat t :callback (lambda (r) (push r rows))) (?x)
                 (or (= ?x 1) (= ?x 2)))))
      (is (equal '(2 1) rows)))
    (is (equal '("VERTEX") (select-flat (?x) (= ?x graph-db::vertex))))
    (is (equal '(((:e "VERTEX")))
               (select (:flat nil) ((:e ?x)) (= ?x graph-db::vertex))))
    (let ((graph-db::*prolog-trace* t))
      (is (search "SELECT/2"
                  (with-output-to-string (*standard-output*)
                    (select-flat (?x) (= ?x 1))))))))

;;; ---------------------------------------------------------------------
;;; The graph functors
;;; ---------------------------------------------------------------------

(test edge-functors-answer-from-a-bound-vertex
  "outgoing-edges/2 and /3 and incoming-edges/2, /3 and /4 read a bound
vertex's edges, and refuse a vertex argument that is none."
  (with-test-graph (g)
    (declare (ignore g))
    (multiple-value-bind (a b c) (pfp-people)
      (with-pfp-params (:a a :b b :c c)
        (is (= 2 (length (select-flat (?e) (param ?a :a)
                                      (outgoing-edges ?a ?e)))))
        (is (= 1 (length (select-flat (?e) (param ?a :a)
                                      (outgoing-edges ?a g-knows ?e)))))
        (is (= 3 (length (select-flat (?e) (param ?b :b)
                                      (incoming-edges ?b ?e)))))
        (is (= 2 (length (select-flat (?e) (param ?b :b)
                                      (incoming-edges ?b g-knows ?e)))))
        (is (equal '("A" "C")
                   (pfp-names (select-flat (?v) (param ?b :b)
                                (incoming-edges ?b g-knows ?e ?v)))))
        (is (equal '("C")
                   (pfp-names (select-flat (?v) (param ?b :b) (param ?v :c)
                                (incoming-edges ?b g-knows ?e ?v)))))
        ;; ?e bound to the one g-likes edge: only it unifies
        (let ((likes (first (select-flat (?e) (param ?a :a)
                                         (outgoing-edges ?a g-likes ?e)))))
          (with-pfp-params (:a a :b b :likes likes)
            (is (= 1 (length (select-flat (?e) (param ?a :a)
                                          (param ?e :likes)
                                          (outgoing-edges ?a ?e)))))
            (is (= 1 (length (select-flat (?e) (param ?b :b)
                                          (param ?e :likes)
                                          (incoming-edges ?b ?e)))))
            (dolist (goal '((outgoing-edges ?a g-knows ?e)
                            (incoming-edges ?b g-knows ?e)
                            (incoming-edges ?b g-knows ?e ?v)))
              (is-false (pfp-holds-p `(and (param ?a :a) (param ?b :b)
                                           (param ?e :likes) ,goal))
                        "~S" goal)))))
      (dolist (thunk (list (lambda () (select-flat (?e) (outgoing-edges 42 ?e)))
                           (lambda ()
                             (select-flat (?e) (outgoing-edges ?a g-knows ?e)))
                           (lambda () (select-flat (?e) (incoming-edges 42 ?e)))
                           (lambda ()
                             (select-flat (?e) (incoming-edges 42 g-knows ?e)))
                           (lambda ()
                             (select-flat (?e)
                               (incoming-edges 42 g-knows ?e ?v)))))
        (signals graph-db::query-precondition-error (funcall thunk))))))

(test outgoing-edges-4-answers-from-each-end
  "outgoing-edges/4 with both ends bound, typed or not; from one end;
and failing when a bound argument does not unify.  With the type
unbound and one end free it answers nothing (GH #622)."
  (with-test-graph (g)
    (declare (ignore g))
    (multiple-value-bind (a b) (pfp-people)
      (let ((likes (first (select-flat (?e) (g-likes ?x ?y)
                                       (outgoing-edges ?x g-likes ?e ?y)))))
        (with-pfp-params (:a a :b b :likes likes)
          (is (= 2 (length (select-flat (?e) (param ?a :a) (param ?b :b)
                                        (outgoing-edges ?a ?t ?e ?b)))))
          (is (= 1 (length (select-flat (?e) (param ?a :a) (param ?b :b)
                                        (param ?e :likes)
                                        (outgoing-edges ?a ?t ?e ?b)))))
          (is (= 1 (length (select-flat (?e) (param ?a :a) (param ?b :b)
                                        (outgoing-edges ?a g-knows ?e ?b)))))
          (is (null (select-flat (?e) (param ?a :a) (param ?b :b)
                                 (param ?e :likes)
                                 (outgoing-edges ?a g-knows ?e ?b))))
          (is (equal '("B") (pfp-names (select-flat (?b) (param ?a :a)
                                         (outgoing-edges ?a g-knows ?e ?b)))))
          (is (null (select-flat (?e) (param ?a :a)
                                 (outgoing-edges ?a g-knows ?e 42))))
          (is (null (select-flat (?e) (param ?a :a) (param ?e :likes)
                                 (outgoing-edges ?a g-knows ?e ?b))))
          (is (equal '("A" "C")
                     (pfp-names (select-flat (?a) (param ?b :b)
                                  (outgoing-edges ?a g-knows ?e ?b)))))
          (is (null (select-flat (?e) (param ?b :b)
                                 (outgoing-edges 42 g-knows ?e ?b))))
          (is (null (select-flat (?a) (param ?b :b) (param ?e :likes)
                                 (outgoing-edges ?a g-knows ?e ?b))))
          (is (null (select-flat (?e) (param ?a :a)
                                 (outgoing-edges ?a ?t ?e ?b)))))))))

(test view-functors-read-a-view-by-key-or-whole
  "invoke-view/4 and /5 and invoke-reduced-view/4, the key bound and
unbound."
  (with-test-graph (g)
    (declare (ignore g))
    (define-test-views)
    (multiple-value-bind (a b) (pfp-people)
      (declare (ignore a))
      (is (equal '("A") (pfp-names (select-flat (?n)
                                     (invoke-view g-person people-by-name
                                                  "A" ?n)))))
      (is (null (select-flat (?n)
                  (invoke-view g-person people-by-name "Z" ?n))))
      (is (equal '("A" "B" "C")
                 (pfp-names (select-flat (?k)
                              (invoke-view g-person people-by-name ?k ?n)))))
      (is (equal '(("A" nil "A"))
                 (pfp-names (select (:flat nil) (?k ?v ?n)
                              (= ?k "A")
                              (invoke-view g-person people-by-name
                                           ?k ?n ?v)))))
      (is (= 3 (length (select-flat (?n)
                         (invoke-view g-person people-by-name ?k ?n ?v)))))
      (let ((key (string-id b)))
        (with-pfp-params (:key key)
          (is (equal (list (list key 1))
                     (select (:flat nil) (?k ?v)
                       (invoke-reduced-view g-likes likes-received ?k ?v))))
          (is (equal '(1) (select-flat (?v) (param ?k :key)
                            (invoke-reduced-view g-likes likes-received
                                                 ?k ?v))))
          (is (null (select-flat (?r) (param ?k :key)
                      (invoke-reduced-view g-likes likes-received ?k 2)
                      (= ?r :ok))))
          (is (null (select-flat (?v)
                      (invoke-reduced-view g-likes likes-received
                                           "no-such-key" ?v))))
          (is (null (select-flat (?k)
                      (invoke-reduced-view g-likes likes-received
                                           ?k 2)))))))))

(test node-reading-functors-fail-where-they-cannot-read
  "node-slot-value/3 on a non-node fails, its read error logged; with
the slot unbound it fails where the value does not unify.  weight/2
reads an edge only.  unique/1 passes every non-node: its table holds
nodes."
  (with-test-graph (g)
    (declare (ignore g))
    (multiple-value-bind (a) (pfp-people)
      (with-pfp-params (:a a)
        (is (null (select-flat (?v) (node-slot-value 42 name ?v))))
        (is (null (select-flat (?s) (param ?a :a)
                               (node-slot-value ?a ?s "nobody"))))
        (is (equal '(:name) (select-flat (?s) (param ?a :a)
                                         (node-slot-value ?a ?s "A"))))
        (is (equal '(2.5) (select-flat (?w) (param ?a :a)
                                       (outgoing-edges ?a g-knows ?e ?b)
                                       (weight ?e ?w))))
        (is (null (select-flat (?w) (weight 42 ?w))))
        (is (equal '(1 1 2) (select-flat (?x) (or (= ?x 1) (= ?x 1) (= ?x 2))
                                         (unique ?x))))))))

(test is-a-checks-a-bound-vertex
  "is-a/2 with the vertex bound: against a type, or naming it; with a
type that names no vertex type it fails (GH #626: by a scan)."
  (with-test-graph (g)
    (declare (ignore g))
    (multiple-value-bind (a) (pfp-people)
      (with-pfp-params (:a a)
        (is (equal '(:ok) (select-flat (?r) (param ?a :a) (is-a ?a g-person)
                                       (= ?r :ok))))
        (is (null (select-flat (?r) (param ?a :a) (is-a ?a g-employee)
                               (= ?r :ok))))
        (is (equal '(g-person) (select-flat (?t) (param ?a :a)
                                            (is-a ?a ?t))))
        (is (null (select-flat (?r) (param ?a :a) (is-a ?a "g-person")
                               (= ?r :ok))))
        (is (null (select-flat (?n) (is-a ?n "g-person"))))
        (is (null (select-flat (?n) (is-a ?n no-such-type))))
        (is (null (select-flat (?r) (is-a 42 g-person) (= ?r :ok))))
        (is (null (select-flat (?t) (is-a 42 ?t))))))))

(test retract-takes-only-what-it-can-delete
  "retract/1 of a non-node fails; retract/3 refuses an edge type that
is no symbol, and deletes nothing when the free end's binding is no
vertex."
  (with-test-graph (g)
    (declare (ignore g))
    (multiple-value-bind (a b) (pfp-people)
      (is (null (select-flat (?r) (retract 42) (= ?r :ok))))
      (with-pfp-params (:a a :b b)
        (signals graph-db:prolog-error
          (do-query (param ?a :a) (retract "g-knows" ?a ?y)))
        (do-query (param ?a :a) (retract g-knows ?a 42))
        (do-query (param ?b :b) (retract g-knows 42 ?b)))
      (is (equal '(("A" . "B") ("C" . "B"))
                 (sort (knows-pairs) #'string< :key #'car))))))

(test geo-functors-fail-on-a-non-number-or-a-mismatch
  "geo-distance/5, geo-near/5 and geo-within/3 fail on a coordinate
that is no number; geo-distance/5 when ?DIST does not unify."
  (with-test-graph (g)
    (declare (ignore g))
    (dotimes (i 4)
      (let ((args (list 0 0 1 0)))
        (setf (nth i args) "0")
        (is-false (pfp-holds-p `(geo-distance ,@args ?d)) "~D" i)))
    (dotimes (i 5)
      (let ((args (list 0 0 0 0 1)))
        (setf (nth i args) "0")
        (is-false (pfp-holds-p `(geo-near ,@args)) "~D" i)))
    (is (null (select-flat (?r) (geo-distance 0 0 1 0 5) (= ?r :ok))))
    (is (null (select-flat (?r)
                (is ?area (make-polygon '(((0d0 0d0) (1d0 0d0) (1d0 1d0)
                                           (0d0 1d0) (0d0 0d0)))))
                (geo-within "0.5" 0.5d0 ?area)
                (= ?r :ok))))
    (is (null (select-flat (?r)
                (is ?area (make-polygon '(((0d0 0d0) (1d0 0d0) (1d0 1d0)
                                           (0d0 1d0) (0d0 0d0)))))
                (geo-within 0.5d0 "0.5" ?area)
                (= ?r :ok))))))

(test point-functors-take-each-kind-of-argument
  "A list point with an unbound coordinate fails; a radius that is no
real or string signals; float coordinates give a double-float
distance; a bound distance that does not unify fails."
  (with-test-graph (g)
    (declare (ignore g))
    (is (null (select-flat (?d) (point-distance (?x 0) (0 0) ?d))))
    (signals graph-db::query-precondition-error
      (select-flat (?r) (point-within (0 0) (1 1) (1)) (= ?r :ok)))
    (is (equal '(1.5d0) (select-flat (?d) (point-distance (1.5d0 0) (0 0)
                                                          ?d))))
    (is (null (select-flat (?r) (point-distance (3 0) (0 0) 4)
                           (= ?r :ok))))
    ;; an infinity comes back without a trap: refused, not returned
    (let ((inf (pfp-infinity)))
      (if inf
          (with-pfp-params (:p (list inf 0))
            (signals graph-db::query-precondition-error
              (select-flat (?d) (param ?p :p) (point-distance ?p (0 0) ?d))))
          (skip "no plain double-float infinity on this Lisp")))))

(test edge-type-functors-take-each-binding
  "<TYPE>/2 with both ends bound, and <TYPE>/3 from each end, both and
neither, unifying the weight."
  (with-test-graph (g)
    (declare (ignore g))
    (multiple-value-bind (a b c) (pfp-people)
      (with-pfp-params (:a a :b b :c c)
        (is (equal '(:ok) (select-flat (?r) (param ?a :a) (param ?b :b)
                                       (g-knows ?a ?b) (= ?r :ok))))
        (is (null (select-flat (?r) (param ?a :a) (param ?c :c)
                               (g-knows ?a ?c) (= ?r :ok))))
        (is (equal '(2.5) (select-flat (?w) (param ?a :a) (param ?b :b)
                                       (g-knows ?a ?b ?w))))
        (is (equal '(("B" 2.5)) (pfp-names (select (:flat nil) (?b ?w)
                                             (param ?a :a)
                                             (g-knows ?a ?b ?w)))))
        (is (equal '(("A" 2.5) ("C" 1.0))
                   (pfp-names (select (:flat nil) (?a ?w) (param ?b :b)
                                (g-knows ?a ?b ?w)))))
        (is (= 2 (length (select (:flat nil) (?a ?b ?w)
                           (g-knows ?a ?b ?w)))))
        (is (null (select-flat (?r) (param ?a :a) (g-knows ?a ?b 9)
                               (= ?r :ok))))
        (is (null (select-flat (?r) (param ?b :b) (g-knows ?a ?b 9)
                               (= ?r :ok))))
        (is (null (select-flat (?r) (param ?a :a) (param ?b :b)
                               (g-knows ?a ?b 9) (= ?r :ok))))
        ;; no edge is a self-loop
        (is (null (select-flat (?a) (g-knows ?a ?a))))
        (is (null (select-flat (?a) (g-knows ?a ?a ?w))))))))

(test edge-functors-skip-a-locked-package
  "An edge type named in KEYWORD gets no functors, and a warning that
names it (GH #172)."
  (signals warning (graph-db::%install-edge-functors :pfp-edge))
  (is (null (find-symbol "PFP-EDGE/2" :keyword))))

(test traced-functors-say-what-they-were-called-with
  "Under *PROLOG-TRACE* each traced functor prints its name."
  (with-test-graph (g)
    (declare (ignore g))
    (define-test-views)
    (multiple-value-bind (a b) (pfp-people)
      (let ((out
              (with-pfp-params (:a a :b b)
                (with-output-to-string (*standard-output*)
                  (let ((graph-db::*prolog-trace* t))
                    (select-flat (?x) (lisp ?x 1) (lispp 1)
                                 (= ?g (if (true) (true))) (call ?g)
                                 (= ?h (if (true) (true) (true))) (call ?h)
                                 (param ?a :a) (param ?b :b)
                                 (outgoing-edges ?a ?e1)
                                 (outgoing-edges ?a g-knows ?e2)
                                 (outgoing-edges ?a g-knows ?e3 ?b)
                                 (incoming-edges ?b ?e4)
                                 (incoming-edges ?b g-knows ?e5)
                                 (incoming-edges ?b g-knows ?e6 ?v6)
                                 (invoke-view g-person people-by-name
                                              "A" ?n7)
                                 (invoke-view g-person people-by-name
                                              "A" ?n8 ?v8)
                                 (invoke-reduced-view g-likes likes-received
                                                      ?k9 ?v9)
                                 (g-knows ?a ?b) (g-knows ?a ?b ?w)))))))
        (dolist (label '("LISP/2" "LISPP/1" "IF/2" "IF/3"
                         "outgoing-edges/2" "outgoing-edges/3"
                         "outgoing-edges/4" "incoming-edges/2"
                         "incoming-edges/3" "incoming-edges/4"
                         "INVOKE-VIEW/4" "INVOKE-VIEW/5"
                         "INVOKE-REDUCED-VIEW/4" "G-KNOWS/2" "G-KNOWS/3"))
          (is (search label out) "~A" label))))))

;;; ---------------------------------------------------------------------
;;; The defects the triage found
;;; ---------------------------------------------------------------------

(test if-2-commits-to-the-first-solution-of-its-test
  "(if Test Then) takes Test's first solution only, however it is
reached: compiled, through a meta-call, or with a variable Then, which
the compiler macro declines (GH #621).  Then's own solutions are all
taken."
  (with-test-graph (g)
    (declare (ignore g))
    (is (equal '(1) (select-flat (?x)
                      (if (or (= ?x 1) (= ?x 2)) (numberp ?x)))))
    (is (equal '(1) (select-flat (?x)
                      (= ?g (if (or (= ?x 1) (= ?x 2)) (numberp ?x)))
                      (call ?g))))
    (is (equal '(1) (select-flat (?x)
                      (= ?then (numberp ?x))
                      (if (or (= ?x 1) (= ?x 2)) ?then))))
    (is (equal '(1 2) (select-flat (?y)
                        (= ?g (if (or (= ?x 1) (= ?x 2))
                                  (or (= ?y 1) (= ?y 2))))
                        (call ?g))))
    (is (null (select-flat (?x) (= ?g (if (fail) (= ?x 1))) (call ?g))))))

(test outgoing-edges-4-reads-a-type-with-neither-end-bound
  "With an edge type and neither end bound, outgoing-edges/4 answers
every edge of the type with both ends, compiled or meta-called; it
signalled no-applicable-method before (GH #622)."
  (with-test-graph (g)
    (declare (ignore g))
    (pfp-people)
    (let ((want '(("A" "B") ("C" "B"))))
      (is (equal want (pfp-names
                       (select (:flat nil) (?a ?b)
                         (outgoing-edges ?a g-knows ?e ?b)))))
      (is (equal want (pfp-names
                       (select (:flat nil) (?a ?b)
                         (= ?g (outgoing-edges ?a g-knows ?e ?b))
                         (call ?g)))))
      ;; a bound edge of another type, and a self-loop, neither of
      ;; which exists
      (let ((likes (first (select-flat (?e) (g-likes ?x ?y)
                                       (outgoing-edges ?x g-likes ?e ?y)))))
        (with-pfp-params (:likes likes)
          (is (null (select-flat (?b) (param ?e :likes)
                                 (outgoing-edges ?a g-knows ?e ?b))))))
      (is (null (select-flat (?e) (outgoing-edges ?a g-knows ?e ?a))))
      ;; with the type unbound too there is nothing to read by
      (is (null (select-flat (?e) (outgoing-edges ?a ?t ?e ?b)))))))

(test a-meta-call-of-a-non-callable-term-signals-type-error
  "A goal that is no variable, symbol or cons signals
type_error(callable), as a non-symbol head does, and catch/3 recovers
from it; NIL stays a goal that fails (GH #623)."
  (with-test-graph (g)
    (declare (ignore g))
    (dolist (term (list 42 "goal" (vector 1)))
      (is (equalp (list :error (list :type-error :callable term) nil)
                  (pfp-error-ball
                   (lambda ()
                     (with-pfp-params (:g term)
                       (select-flat (?r) (param ?g :g) (call ?g)
                                    (= ?r :ok))))))
          "~S" term))
    (is (equal '(42)
               (with-pfp-params (:g 42)
                 (select-flat (?c)
                   (param ?g :g)
                   (catch (call ?g) (:error (:type-error :callable ?c) ?k)
                     true)))))
    (is (null (with-pfp-params (:g nil)
                (select-flat (?r) (param ?g :g) (call ?g) (= ?r :ok)))))))

(test unique-takes-a-literal
  "unique/1 given a literal, as (= ?x 3) leaves it at compile time,
passes it; it signalled a Lisp TYPE-ERROR before (GH #624)."
  (with-test-graph (g)
    (declare (ignore g))
    (is (equal '(:ok) (select-flat (?r) (= ?x 3) (unique ?x) (= ?r :ok))))))

(test top-level-query-prints-solutions-and-asks-for-more
  "?- prints each solution's bindings, or Yes when the query has no
variables, and reads ; for the next solution and . to stop; it
signalled UNBOUND-VARIABLE after every query (GH #627)."
  (with-test-graph (g)
    (declare (ignore g))
    (let ((out (with-input-from-string (*standard-input* ";.")
                 (with-output-to-string (*standard-output*)
                   (graph-db:?- (or (= ?x 1) (= ?x 2) (= ?x 3)))))))
      (is (search "= 1" out))
      (is (search "= 2" out))
      (is (not (search "= 3" out))))
    (let ((out (with-input-from-string (*standard-input* ".")
                 (with-output-to-string (*standard-output*)
                   (graph-db:?- (= 1 1))))))
      (is (search "Yes" out)))))

(test edge-type-functors-refuse-an-end-that-is-no-vertex
  "<TYPE>/2 and <TYPE>/3 refuse an end bound to something that is no
vertex with QUERY-PRECONDITION-ERROR, as outgoing-edges/2 does; it was
a no-applicable-method error (GH #629)."
  (with-test-graph (g)
    (declare (ignore g))
    (pfp-people)
    (dolist (goal '((g-knows 42 ?b) (g-knows ?a 42) (g-knows 42 42)
                    (g-knows 42 ?b ?w) (g-knows ?a 42 ?w)
                    (g-knows 42 42 ?w)))
      (is (eq :refused
              (handler-case (progn (pfp-holds-p goal) :no-error)
                (graph-db::query-precondition-error () :refused)
                (error (c) (type-of c))))
          "~S" goal))))

;;; invoke-view's key (GH #625): views of the shared graph name, kept to
;;; these tests as tests/view-walk-tests.lisp keeps its own.

(defun pfp-views ()
  "The views below, and DEFINE-TEST-VIEWS's: one keyed by a keyword,
one map-reduce view counting each name."
  (define-test-views)
  (def-view pfp-by-keyword :lessp (g-person :graph-db-integration-test)
    (:map (lambda (p)
            (yield (intern (string-upcase (slot-value p 'name)) :keyword)
                   nil))))
  (def-view pfp-name-count :lessp (g-person :graph-db-integration-test)
    (:map (lambda (p) (yield (slot-value p 'name) 1)))
    (:reduce (lambda (keys vals) (declare (ignore keys)) (apply #'+ vals)))))

(defmacro with-pfp-view-graph (&body body)
  "BODY in a new graph with PFP-VIEWS.  The definitions leave with it:
the registry is the image's, and later graphs have this name."
  (let ((dir (gensym "DIR")) (g (gensym "G")) (specs (gensym "SPECS")))
    `(let ((,specs (gethash *integration-graph-name*
                            graph-db::*schema-view-metadata*)))
       (unwind-protect
            (with-temp-directory (,dir)
              (let ((,g (make-graph *integration-graph-name* (namestring ,dir)
                                    :buffer-pool-size 1000)))
                (unwind-protect
                     (let ((*graph* ,g))
                       (pfp-views)
                       ,@body)
                  (ignore-errors (close-graph ,g :snapshot-p nil))
                  (collect-garbage))))
         (setf (gethash *integration-graph-name*
                        graph-db::*schema-view-metadata*)
               ,specs)))))

(defvar *pfp-view-keys* nil
  "When a cons, every INVOKE-GRAPH-VIEW of G-PERSON pushes its :KEY onto
its car: what a view functor asked the view for.")

(defmethod graph-db::invoke-graph-view :around
    ((class-name (eql 'g-person)) view-name &key key &allow-other-keys)
  (declare (ignore view-name))
  (when *pfp-view-keys*
    (push key (car *pfp-view-keys*)))
  (call-next-method))

(defmacro pfp-asked-keys (&body body)
  "The :KEYs BODY's view functors asked G-PERSON's views for, in order."
  `(let ((*pfp-view-keys* (list nil)))
     ,@body
     (reverse (car *pfp-view-keys*))))

(test invoke-view-reads-a-ground-key-through-the-view-index
  "invoke-view/4 and /5 read a key with no unbound variable in it
through the view's index, and compare it as the view compares keys: a
string finds no keyword key.  An unbound key, or one with an unbound
variable inside, reads the whole view and unifies (GH #625)."
  (with-pfp-view-graph
    (pfp-people)
    (is (equal '("A")
               (pfp-asked-keys
                 (is (equal '("A")
                            (pfp-names
                             (select-flat (?n)
                               (invoke-view g-person people-by-name
                                            "A" ?n))))))))
    (is (equal '("A")
               (pfp-asked-keys
                 (with-pfp-params (:k "A")
                   (is (= 1 (length (select-flat (?n)
                                      (param ?k :k)
                                      (invoke-view g-person people-by-name
                                                   ?k ?n ?v)))))))))
    (is (equal '(nil)
               (pfp-asked-keys
                 (is (= 3 (length (select-flat (?k)
                                    (invoke-view g-person people-by-name
                                                 ?k ?n))))))))
    (is (equal '(nil)
               (pfp-asked-keys
                 (is (null (select-flat (?n)
                             (invoke-view g-person people-by-name
                                          (?x) ?n)))))))
    ;; a variable bound inside the key is read through it
    (is (equal '(("A"))
               (pfp-asked-keys
                 (is (null (select-flat (?n)
                             (lisp ?x "A")
                             (invoke-view g-person people-by-name
                                          (?x) ?n)))))))
    ;; the view's comparison, not unify's: "A" is no :A to the index,
    ;; though the two unify
    (is (null (select-flat (?n) (invoke-view g-person pfp-by-keyword
                                             "A" ?n))))
    (is (equal '("A") (pfp-names (select-flat (?n)
                                   (invoke-view g-person pfp-by-keyword
                                                ?k ?n)
                                   (= ?k "A")))))))

(test invoke-view-reads-a-map-reduce-view-s-map-entries
  "On a map-reduce view invoke-view reads the map entries whether the
key is bound or not, so binding it only filters; invoke-reduced-view
reads the reduced values (GH #625)."
  (with-pfp-view-graph
    (pfp-people)
    (is (equal '(("A" 1 "A") ("B" 1 "B") ("C" 1 "C"))
               (pfp-names (select (:flat nil) (?k ?v ?n)
                            (invoke-view g-person pfp-name-count
                                         ?k ?n ?v)))))
    (is (equal '(("A" 1))
               (pfp-names (select (:flat nil) (?n ?v)
                            (invoke-view g-person pfp-name-count
                                         "A" ?n ?v)))))
    (is (equal '(("A" 1) ("B" 1) ("C" 1))
               (pfp-names (select (:flat nil) (?k ?v)
                            (invoke-reduced-view g-person pfp-name-count
                                                 ?k ?v)))))))
