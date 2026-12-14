(in-package #:graph-db)

(defvar *prolog-global-functors*
  #+sbcl (make-hash-table :synchronized t :test 'equalp)
  #+ccl (make-hash-table :shared t :test 'equalp)
  #+lispworks (make-hash-table :single-thread nil :test 'equalp)
  #+ecl (make-hash-table :test 'equalp
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t))

(defmacro def-global-prolog-functor (name lambda-list &body body)
  "Define a global Prolog functor (query predicate) NAME, which must be of the
form PREDICATE/ARITY (e.g. divisible-by/2).  LAMBDA-LIST is the predicate's
arguments followed by a final CONT continuation argument.  In BODY, VAR-DEREF
each argument to get its value, and FUNCALL CONT once for each solution to
signal success (not calling CONT means the goal fails).  To bind an unbound
argument, UNIFY it and undo with UNDO-BINDINGS on backtracking.  In a query you
write the predicate WITHOUT the /arity suffix; the compiler appends it from the
goal's argument count."
  `(prog1
       (defun ,name ,lambda-list ,@body)
     (export ',name)
     (setf (gethash ',name *prolog-global-functors*) #',name)))

(defun default-functor-p (symbol)
  (gethash symbol *prolog-global-functors*))

;;; Cost-boundedness classification (GH #285).  %TICK preempts at goal
;;; boundaries only, so a functor that can burn arbitrary time in ONE
;;; atomic Lisp call is invisible to the rails.  Classify such functors
;;; here, engine-side, so every caller -- not just the GUI whitelist --
;;; can know; SELECT refuses them when a resource bound is in effect.
(defvar *cost-unbounded-functors*
  #+sbcl (make-hash-table :test 'eq :synchronized t)
  #+ccl (make-hash-table :test 'eq :shared t)
  #+lispworks (make-hash-table :test 'eq :single-thread nil)
  #+ecl (make-hash-table :test 'eq
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t)
  "NAME/ARITY functor symbols whose worst-case cost is bounded neither
by the graph nor by the query length (GH #285).")

(defun declare-functor-cost-unbounded (functor-symbol)
  "Classify FUNCTOR-SYMBOL (a NAME/ARITY symbol, e.g. REGEX-MATCH/2) as
cost-unbounded: %TICK cannot preempt inside it, so SELECT refuses goals
naming it whenever :MAX-INFERENCES or :TIMEOUT is in effect, unless the
caller passes :ALLOW-COST-UNBOUNDED T (GH #285)."
  (setf (gethash functor-symbol *cost-unbounded-functors*) t)
  functor-symbol)

(defun functor-cost-unbounded-p (functor-symbol)
  (values (gethash functor-symbol *cost-unbounded-functors*)))

(defun cost-unbounded-predicate-names ()
  "The classified predicates as bare name strings (sans /arity) -- the
form surface whitelists compare against (GH #285; the GUI's category
derives from this, single source)."
  (let ((names '()))
    (maphash (lambda (k v)
               (declare (ignore v))
               (let* ((s (symbol-name k))
                      (slash (position #\/ s :from-end t)))
                 (pushnew (subseq s 0 (or slash (length s))) names
                          :test #'string=)))
             *cost-unbounded-functors*)
    names))

(def-global-prolog-functor read/1 (exp cont)
  (require-effect :io)
  (if (unify exp (read)) (funcall cont)))

(def-global-prolog-functor write/1 (exp cont)
  (require-effect :io)
  (format t "~A" (deref-exp exp)) (funcall cont))

(def-global-prolog-functor nl/0 (cont)
  (require-effect :io)
  (terpri) (funcall cont))

(def-global-prolog-functor repeat/0 (cont)
  ;; %tick each iteration so an enclosing :timeout / :max-inferences can break
  ;; an otherwise-unbounded (repeat ... fail) loop, which never re-enters
  ;; compile-call and so would not otherwise be accounted.
  (loop (%tick) (funcall cont)))

(def-global-prolog-functor fail/0 (cont)
  (declare (ignore cont))
  nil)

(def-global-prolog-functor =/2 (?arg1 ?arg2 cont)
  "Unifies two prolog variables."
  (if (unify ?arg1 ?arg2) (funcall cont)))

(def-global-prolog-functor ==/2 (?arg1 ?arg2 cont)
  "Checks equality of the values of two prolog variables."
  (if (deref-equal ?arg1 ?arg2) (funcall cont)))

(def-global-prolog-functor /=/2 (?arg1 ?arg2 cont)
  "Checks inequality of the values of two prolog variables."
  (if (not (deref-equal ?arg1 ?arg2)) (funcall cont)))

;; The four order functors compare two numbers numerically and two
;; strings lexically (STRING<'s order); any other pair fails.  Strings
;; are what lets a caller page an indexed route by bounding its key
;; (GH #387, docs/guarded-query.md "Solution order").
(defun %ordered-p (num-op string-op a b)
  (cond ((and (numberp a) (numberp b)) (funcall num-op a b))
        ((and (stringp a) (stringp b)) (and (funcall string-op a b) t))
        (t nil)))

(def-global-prolog-functor >/2 (?arg1 ?arg2 cont)
  "Prolog greater than: two numbers, or two strings lexically."
  (when (%ordered-p #'> #'string> (var-deref ?arg1) (var-deref ?arg2))
    (funcall cont)))

(def-global-prolog-functor </2 (?arg1 ?arg2 cont)
  "Prolog less than: two numbers, or two strings lexically."
  (when (%ordered-p #'< #'string< (var-deref ?arg1) (var-deref ?arg2))
    (funcall cont)))

(def-global-prolog-functor >=/2 (?arg1 ?arg2 cont)
  "Prolog greater than or equal: two numbers, or two strings lexically."
  (when (%ordered-p #'>= #'string>= (var-deref ?arg1) (var-deref ?arg2))
    (funcall cont)))

(def-global-prolog-functor <=/2 (?arg1 ?arg2 cont)
  "Prolog less than or equal: two numbers, or two strings lexically."
  (when (%ordered-p #'<= #'string<= (var-deref ?arg1) (var-deref ?arg2))
    (funcall cont)))

;;; NUMBER</2 and friends compare two numbers by value, each a number
;;; or a string that spells one, where </2 on two strings is lexical
;;; (GH #609).  A side that is neither fails the goal: one stray value
;;; in a store leaves its row out, it does not refuse the query.

(defparameter *spelled-number-max-length* 4096
  "The longest string NUMBER</2 and its kin read as a number.  Reading
N digits is N bignum steps that %TICK cannot preempt, so the length is
bounded; a longer string is no number.")

(defun %spelled-digits (string start end)
  "The integer STRING spells in ASCII digits from START below END, or
NIL when that stretch is empty or holds anything else.  DIGIT-CHAR-P
would take the digits of other scripts."
  (and (< start end)
       (loop with value = 0
             for i from start below end
             for code = (char-code (char string i))
             unless (<= 48 code 57) return nil
             do (setf value (+ (* value 10) (- code 48)))
             finally (return value))))

(defun %spelled-number (x)
  "X's exact value as a rational, or NIL: a real number, or a string of
an optional -, one or more ASCII digits and optionally a . and one or
more ASCII digits.  No exponent, no other sign, no spaces; no reader
and no float is used."
  (cond ((rationalp x) x)
        ((floatp x) (ignore-errors (rational x)))
        ((and (stringp x) (<= (length x) *spelled-number-max-length*))
         (let* ((end (length x))
                (start (if (and (plusp end) (char= #\- (char x 0))) 1 0))
                (dot (position #\. x :start start))
                (whole (%spelled-digits x start (or dot end)))
                (fraction (if dot (%spelled-digits x (1+ dot) end) 0)))
           (and whole fraction
                (let ((value (if dot
                                 (+ whole (/ fraction
                                             (expt 10 (- end dot 1))))
                                 whole)))
                  (if (= start 1) (- value) value)))))
        (t nil)))

(defmacro %def-number-compare (name op doc)
  `(def-global-prolog-functor ,name (?arg1 ?arg2 cont)
     ,doc
     (let ((a (%spelled-number (var-deref ?arg1)))
           (b (%spelled-number (var-deref ?arg2))))
       (when (and a b (,op a b))
         (funcall cont)))))

(%def-number-compare number</2 <
  "True when number ?ARG1 is less than ?ARG2, each a number or a string
that spells one (GH #609).")
(%def-number-compare number>/2 >
  "True when number ?ARG1 is greater than ?ARG2 (GH #609).")
(%def-number-compare number<=/2 <=
  "True when number ?ARG1 is not greater than ?ARG2 (GH #609).")
(%def-number-compare number>=/2 >=
  "True when number ?ARG1 is not less than ?ARG2 (GH #609).")
(%def-number-compare number=/2 =
  "True when ?ARG1 and ?ARG2 spell the same number, whatever their
spelling: \"2.50\" and \"2.5\" (GH #609).")

(def-global-prolog-functor numberp/1 (x cont)
  (when (numberp (var-deref x))
    (funcall cont)))

(def-global-prolog-functor atom/1 (x cont)
  (when (atom (var-deref x))
    (funcall cont)))

(def-global-prolog-functor not-in-list/2 (item list cont)
  (when (null (find (var-deref item) (var-deref list) :test 'node-equal))
    (funcall cont)))

(def-global-prolog-functor lisp/2 (?result exp cont)
  "Call out to lisp from within a Prolog query.  Assigns result to the
 supplied Prolog var.  (lisp ?result (+ 1 2)).  Any lisp variables that you
 wish to access within a prolog query using the lisp functor should be
 declared special."
  (require-effect :eval)
  (let ((exp (deref-exp exp)))
    (when *prolog-trace* (format t "TRACE: LISP/2 ?result <- ~A~%" exp))
    (cond ((consp exp)
           (if (unify ?result (eval exp))
           ;;(if (unify ?result (apply (first exp) (rest exp)))
               (funcall cont)))
          ((symbolp exp)
           ;;(if (unify ?result (eval exp))
           (if (unify ?result (funcall #'symbol-value exp))
               (funcall cont)))
          (t
           (if (unify ?result exp)
               (funcall cont))))))

(def-global-prolog-functor lispp/1 (exp cont)
  "Call out to lisp from within a Prolog query and throws away the result.
 Any lisp variables that you wish to access within a prolog query using the
 lisp functor should be declared special."
  (require-effect :eval)
  (let ((exp (deref-exp exp)))
    (when *prolog-trace* (format t "TRACE: LISPP/1 ~A~%" exp))
    (cond ((consp exp)
           ;;(format t "applying ~A to ~A~%" (first exp) (rest exp))
           (eval exp))
           ;;(apply (first exp) (rest exp)))
          ((and (symbolp exp) (boundp exp)) (funcall #'identity exp))
          (t exp))
    (funcall cont)))

(def-global-prolog-functor regex-match/2 (?arg1 ?arg2 cont)
  "Functor that treats first arg as a regex and uses cl-ppcre:scan to check
 for the pattern in the second arg.  Cost-unbounded (GH #285): a
catastrophically backtracking pattern costs ~2^n in one atomic call
%TICK cannot preempt, so SELECT refuses it under resource bounds."
  (if (and (stringp (var-deref ?arg1))
           (stringp (var-deref ?arg2))
           (cl-ppcre:scan ?arg1 ?arg2))
      (funcall cont)))
(declare-functor-cost-unbounded 'regex-match/2)

(def-global-prolog-functor var/1 (?arg1 cont)
  (if (unbound-var-p ?arg1) (funcall cont)))

(def-global-prolog-functor param/2 (?var key cont)
  "Unify ?VAR with the value bound to KEY in *QUERY-PARAMS* (the parameters of a
DEF-QUERY, or any SELECT run with *QUERY-PARAMS* bound).  A pure read -- it
injects a runtime value into a query without arbitrary evaluation, so it is
permitted even under the strictest effect policy (:effects nil)."
  (setq key (var-deref key))
  (let ((cell (assoc key *query-params* :test #'equal)))
    (when (and cell (unify ?var (cdr cell)))
      (funcall cont))))

(def-global-prolog-functor is/2 (var exp cont)
  "Similar to lisp/2, but unifies instead of assigns the lisp return value."
  (require-effect :eval)
  (if (and (not (find-if-anywhere #'unbound-var-p exp))
           (unify var (eval (deref-exp exp))))
      (funcall cont)))

;;; ---------------------------------------------------------------------------
;;; Runtime meta-call solver (#45 Phase 0.2).
;;;
;;; %SOLVE is the runtime counterpart of COMPILE-BODY: it proves a goal whose
;;; structure (and possibly whose functor) is only known at run time -- the
;;; dynamic meta-call case, (call ?G).  Statically-known meta-calls compile
;;; inline via the CALL compiler macro and never reach here.
;;;
;;; It handles conjunction, disjunction, call/N (argument appending) and the
;;; true/fail atoms directly; not/if/once/forall and ordinary predicates resolve
;;; through the functor tables (their runtime functors route their sub-goals back
;;; through here via call/1).  An UNKNOWN predicate (or an uninstantiated goal)
;;; signals a PROLOG-ERROR -- deliberately noisy, so a mistyped predicate surfaces
;;; rather than silently yielding no answers.  (A future catch/3 + ISO
;;; existence_error/instantiation_error will make this recoverable; see #45.)
;;; ---------------------------------------------------------------------------

(defun control-head-p (head name)
  "True when symbol HEAD names the control construct NAME, regardless of package
(goal heads are read in the caller's package)."
  (and (symbolp head)
       (string-equal (symbol-name head) (symbol-name name))))

(defun %solve-conj (goals cont)
  "Prove a conjunction of GOALS, threading the continuation."
  (if (null goals)
      (funcall cont)
      (%solve (first goals)
              (lambda () (%solve-conj (rest goals) cont)))))

(defun %solve-disj (goals cont)
  "Prove a disjunction of GOALS, enumerating every branch (undoing bindings
between branches).  Unlike the legacy or/2 functor this does not truncate."
  (dolist (g goals)
    (let ((old-trail (fill-pointer *trail*)))
      (%solve g cont)
      (undo-bindings old-trail))))

(defun %solve (goal cont)
  "Prove GOAL at run time, invoking CONT once per solution.  GOAL may be atomic,
compound, or a control construct; its variables are runtime VAR structs."
  (%tick)                               ; account one inference / enforce bounds
  (setf goal (var-deref goal))
  (cond
    ((var-p goal)
     (error 'prolog-error :reason "meta-call of an uninstantiated goal"
            :ball (instantiation-error-ball)))
    ((null goal) nil)
    ((symbolp goal) (%solve (list goal) cont)) ; bare atom goal -> 0-arity form
    ((consp goal)
     (let ((head (var-deref (first goal)))
           (gargs (rest goal)))
       (cond
         ((not (symbolp head))
          (error 'prolog-error
                 :reason (format nil "meta-call goal with non-symbol head ~S" head)
                 :ball (type-error-ball :callable head)))
         ((control-head-p head 'true) (funcall cont))
         ((control-head-p head 'fail) nil)
         ;; cut inside a *dynamic* meta-call is opaque and not honored (call is
         ;; a cut barrier); it simply succeeds.  Static call honors cut.
         ((or (control-head-p head '!) (control-head-p head 'cut)) (funcall cont))
         ((control-head-p head 'and) (%solve-conj gargs cont))
         ((control-head-p head 'or) (%solve-disj gargs cont))
         ((control-head-p head 'call) (%solve-call (first gargs) (rest gargs) cont))
         (t
          (let* ((functor (make-functor-symbol head (length gargs)))
                 (fn (or (get-functor-fn functor)
                         (gethash functor *prolog-global-functors*))))
            (if (functionp fn)
                (let ((hook *prolog-port-hook*))
                  (if hook
                      (%ported-call hook functor fn gargs cont)
                      (apply fn (append gargs (list cont)))))
                ;; Unknown predicate: noisy, but with an existence_error ball so
                ;; catch/3 can recover from it.
                (error 'prolog-error
                       :reason (format nil "unknown Prolog functor ~A" functor)
                       :ball (existence-error-ball :procedure functor))))))))
    ;; A number, a string or any other non-callable term (GH #623).
    (t
     (error 'prolog-error
            :reason (format nil "meta-call of a non-callable goal ~S" goal)
            :ball (type-error-ball :callable goal)))))

(defun %solve-call (goal extra cont)
  "Prove (call GOAL . EXTRA): append the EXTRA arguments to GOAL's argument list
(call/N), then solve.  GOAL is dereferenced first."
  (setf goal (var-deref goal))
  (%solve (cond ((null extra) goal)
                ((consp goal) (append goal extra))
                (t (cons goal extra)))
          cont))

(def-global-prolog-functor call/1 (goal cont)
  "Meta-call GOAL -- atomic, compound, or a control construct.  An unknown
predicate signals a PROLOG-ERROR (deliberately noisy).  Delegates to %SOLVE, the
shared runtime solver."
  (%solve goal cont))

;;; ---------------------------------------------------------------------------
;;; ISO exceptions: throw/1 and catch/3 (#45).
;;; ---------------------------------------------------------------------------

(def-global-prolog-functor throw/1 (ball cont)
  "throw(Ball): raise BALL as a Prolog exception for an enclosing catch/3 whose
Catcher unifies with it.  An uninstantiated BALL is an instantiation_error."
  (declare (ignore cont))               ; throw never returns to its continuation
  (let ((b (var-deref ball)))
    (if (var-p b)
        (error 'prolog-error :reason "throw of an uninstantiated ball"
               :ball (instantiation-error-ball))
        ;; copy the ball (resolve bindings, rename remaining vars apart) so it
        ;; survives the trail unwind back to the catching frame
        (error 'prolog-throw :ball (deref-copy (deref-exp ball))))))

(def-global-prolog-functor catch/3 (goal catcher recovery cont)
  "catch(Goal, Catcher, Recovery): prove GOAL; if it throws a ball that unifies
with CATCHER, undo GOAL's bindings and prove RECOVERY instead.  A ball that does
not unify propagates to an outer catch.  Errors raised by the CONTINUATION after
GOAL succeeds are not caught here (only GOAL is protected).  Resource,
permission and unstratified errors are NOT catchable -- they must abort the
query so a bounded, untrusted query cannot swallow its own enforcement."
  (let ((marker (list :catch))
        (entry (fill-pointer *trail*))
        (caught nil))
    (block solve
      (handler-bind
          ((prolog-error
             (lambda (c)
               (when (and (member marker *active-catches* :test #'eq)
                          (not (typep c 'prolog-resource-error))
                          (not (typep c 'prolog-permission-error))
                          (not (typep c 'prolog-unstratified-error)))
                 (let ((ball (or (prolog-error-ball c)
                                 (iso-ball (list :system-error (princ-to-string c))))))
                   (undo-bindings entry)
                   (cond ((unify catcher ball)
                          (setf caught t)
                          (return-from solve)) ; unwind, then run recovery below
                         (t (undo-bindings entry))))))))  ; decline -> propagate
        (let ((*active-catches* (cons marker *active-catches*)))
          (%solve goal
                  (lambda ()
                    ;; the continuation runs outside this catch's protection
                    (let ((*active-catches*
                            (remove marker *active-catches* :test #'eq)))
                      (funcall cont)))))))
    ;; reached when GOAL exhausted with no caught throw, or after one unwinds
    (when caught
      (%solve recovery cont))))

(def-global-prolog-functor if/2 (?test ?then cont)
  "(if Test Then): commit to Test's first solution and run Then; fail
when Test has none.  The runtime counterpart of the IF compiler macro,
which it must agree with (GH #621)."
  (when *prolog-trace* (format t "TRACE: IF/2(~A ~A)~%" ?test ?then))
  (block done
    (call/1 ?test #'(lambda () (call/1 ?then cont) (return-from done)))))

(def-global-prolog-functor if/3 (?test ?then ?else cont)
  "(if Test Then Else): ISO soft cut.  Commit to the first solution of Test; if
Test has a solution run Then, otherwise run Else.  Else runs ONLY when Test has
no solution -- not when Test succeeds but Then fails.  This is the runtime
(meta-call) counterpart of the IF compiler macro; the two must agree."
  (when *prolog-trace* (format t "TRACE: IF/3(~A ~A ~A)~%" ?test ?then ?else))
  (let ((old-trail (fill-pointer *trail*))
        (floor *negation-floor*)
        (cond-met nil))
    (block done
      ;; Test is read as closed (tabling design D4); Then is not.
      (with-negation-floor ()
        (call/1 ?test #'(lambda ()
                          (setf cond-met t)
                          (let ((*negation-floor* floor))
                            (call/1 ?then cont))
                          (return-from done)))))
    (unless cond-met
      (undo-bindings old-trail)
      (call/1 ?else cont))))

(def-global-prolog-functor once/1 (goal cont)
  "(once Goal): succeed at most once -- commit to Goal's first solution.  Runtime
(meta-call) counterpart of the ONCE compiler macro."
  (block done
    (call/1 goal #'(lambda () (funcall cont) (return-from done)))))

(def-global-prolog-functor forall/2 (cond action cont)
  "(forall Cond Action): succeed iff Action succeeds for every solution of Cond.
Runtime (meta-call) counterpart of the FORALL compiler macro."
  (let ((old-trail (fill-pointer *trail*))
        (ok t))
    (block done
      ;; Cond and Action are read as closed (tabling design D4).
      (with-negation-floor ()
        (call/1 cond
                #'(lambda ()
                    (let ((inner-trail (fill-pointer *trail*))
                          (act nil))
                      (block inner
                        (call/1 action
                                #'(lambda () (setf act t) (return-from inner))))
                      (undo-bindings inner-trail)
                      (unless act (setf ok nil) (return-from done)))))))
    (undo-bindings old-trail)
    (when ok (funcall cont))))

(let ((date-regex
       "^(19|20)\\d\\d[\-\ \/\.](0[1-9]|1[012])[\-\ \/\.](0[1-9]|[12][0-9]|3[01])$"))
  (def-global-prolog-functor valid-date-p/1 (date cont)
    "Date validation functor. FIXME: This needs to be fleshed out with a
 more comprehensive regex."
    (var-deref date)
    (if (and (stringp date)
             (cl-ppcre:scan date-regex date))
        (funcall cont))))

(def-global-prolog-functor trigger/1 (exp cont)
  "Call out to lisp ignoring the return value."
  (require-effect :eval)
  (eval (deref-exp exp))
  ;;(let ((exp (deref-exp exp)))
    ;;(typecase exp
      ;;(cons   (apply (first exp) (rest exp)))
      ;;(symbol (symbol-value exp))))
  (funcall cont))

(def-global-prolog-functor not/1 (relation cont)
  "Prolog negation.  Does not retract, simply negates in the context of the
query."
  (with-undo-bindings
    ;; RELATION is read as closed (tabling design D4).
    (with-negation-floor ()
      (call/1 relation #'(lambda () (return-from not/1 nil))))
    (funcall cont)))

(def-global-prolog-functor or/2 (goal1 goal2 cont)
  (call/1 goal1 #'(lambda () (funcall cont) (return-from or/2 t)))
  (call/1 goal2 #'(lambda () (funcall cont) (return-from or/2 t))))

;;; ---------------------------------------------------------------------------
;;; All-solutions aggregation (#45 Phase 0.3): findall/3, bagof/3, setof/3.
;;;
;;; findall collects every TEMPLATE instance (always succeeds; [] on none, no
;;; grouping).  bagof/setof additionally fail on no solutions and GROUP by the
;;; goal's free (witness) variables -- those in Goal but not in Template and not
;;; existentially quantified by ^ -- producing one solution per witness binding.
;;; setof sorts each group by the standard order of terms and removes duplicates.
;;; ---------------------------------------------------------------------------

(defun %term-vars (term &optional acc)
  "Distinct unbound VAR structs occurring in TERM (post-deref), prepended to ACC."
  (setf term (var-deref term))
  (cond ((var-p term) (if (member term acc) acc (cons term acc)))
        ((consp term) (%term-vars (rest term) (%term-vars (first term) acc)))
        (t acc)))

(defun %strip-existential (goal)
  "Strip leading ^ quantifiers.  Returns (values inner-goal existential-vars).
Supports (^ Var Goal) and (^ (Var...) Goal), nestable."
  (let ((evars nil))
    (loop
      (setf goal (var-deref goal))
      (if (and (consp goal)
               (control-head-p (var-deref (first goal)) '^)
               (= 2 (length (rest goal))))
          (let ((v (var-deref (second goal))))
            (dolist (x (if (consp v) v (list v)))
              (setf evars (%term-vars x evars)))
            (setf goal (var-deref (third goal))))
          (return)))
    (values goal evars)))

(defun %findall-list (template goal)
  "Run GOAL, snapshotting TEMPLATE per solution; return the snapshots in solution
order.  Bindings are undone before returning.  DEREF-EXP (not DEREF-COPY)
resolves bound variables to their values so the snapshot survives the undo --
DEREF-COPY renames variables apart and would drop the bindings."
  (let ((acc nil)
        (old-trail (fill-pointer *trail*)))
    ;; GOAL is read as closed (tabling design D4): findall, bagof, setof.
    (with-negation-floor ()
      (%solve goal (lambda () (push (deref-exp template) acc))))
    (undo-bindings old-trail)
    (nreverse acc)))

(defun %group-by-witness (pairs)
  "PAIRS is a list of (Witness . Template) snapshots.  Group by Witness
(structural equality), preserving first-appearance order; return a list of
(Witness . list-of-Template)."
  (let ((groups nil))
    (dolist (p pairs)
      (let ((entry (assoc (car p) groups :test #'deref-equal)))
        (if entry
            (push (cdr p) (cdr entry))
            (setf groups (nconc groups (list (list (car p) (cdr p))))))))
    (mapcar (lambda (g) (cons (car g) (nreverse (cdr g)))) groups)))

(defun %term-rank (x)
  (cond ((var-p x) 0) ((numberp x) 1) ((characterp x) 2)
        ((symbolp x) 3) ((stringp x) 4) ((node-p x) 5) ((consp x) 6) (t 7)))

(defun %bytes< (a b)
  (let ((la (length a)) (lb (length b)))
    (dotimes (i (min la lb) (< la lb))
      (let ((x (aref a i)) (y (aref b i)))
        (when (/= x y) (return (< x y)))))))

(defun %term-< (a b)
  "A partial standard order of terms: Var < Number < Char < Symbol < String <
Node < Cons.  Used to sort setof results."
  (setf a (var-deref a) b (var-deref b))
  (let ((ra (%term-rank a)) (rb (%term-rank b)))
    (if (/= ra rb)
        (< ra rb)
        (case ra
          (0 (< (var-name a) (var-name b)))
          (1 (< a b))
          (2 (char< a b))
          (3 (string< (symbol-name a) (symbol-name b)))
          (4 (string< a b))
          (5 (%bytes< (id a) (id b)))
          (6 (cond ((%term-< (car a) (car b)) t)
                   ((%term-< (car b) (car a)) nil)
                   (t (%term-< (cdr a) (cdr b)))))
          (t nil)))))

(defun %sort-unique (items)
  "Sort ITEMS by the standard order of terms and drop duplicates (deref-equal)."
  (let ((result nil))
    (dolist (x (stable-sort (copy-list items) #'%term-<) (nreverse result))
      (unless (and result (deref-equal (first result) x))
        (push x result)))))

(def-global-prolog-functor findall/3 (template goal result cont)
  "findall(Template, Goal, List): List is the list of Template instances, one per
solution of Goal, in order ([] if none).  Always succeeds and does not bind
Goal's free variables."
  (if (unify result (%findall-list template (var-deref goal)))
      (funcall cont)))

(defun %solve-aggregate (template goal result cont sort-p)
  "Shared core of bagof/setof: collect Template per solution of GOAL, grouped by
GOAL's witness variables.  Fails when GOAL has no solutions.  When SORT-P, each
group's list is sorted and de-duplicated (setof); otherwise order/dups are kept
(bagof)."
  (multiple-value-bind (inner evars) (%strip-existential goal)
    (let* ((tmpl-vars (%term-vars template))
           (witnesses (remove-if (lambda (v) (or (member v tmpl-vars)
                                                 (member v evars)))
                                 (%term-vars inner)))
           (pairs (%findall-list (cons witnesses template) inner)))
      (dolist (group (%group-by-witness pairs))
        (let ((old-trail (fill-pointer *trail*))
              (items (if sort-p (%sort-unique (cdr group)) (cdr group))))
          (when (and (unify witnesses (car group))
                     (unify result items))
            (funcall cont))
          (undo-bindings old-trail))))))

(def-global-prolog-functor bagof/3 (template goal result cont)
  "bagof(Template, Goal, Bag): Bag is the list of Template instances for one
binding of Goal's witness variables (free vars not in Template, not bound by ^),
backtracking over witness bindings.  Fails when Goal has no solutions; keeps
order and duplicates."
  (%solve-aggregate template goal result cont nil))

(def-global-prolog-functor setof/3 (template goal result cont)
  "setof(Template, Goal, Set): like bagof, but each Set is sorted by the standard
order of terms with duplicates removed."
  (%solve-aggregate template goal result cont t))

(def-global-prolog-functor aggregate-all/3 (spec goal result cont)
  "(aggregate-all Spec Goal Result): count, (sum E), (min E), (max E),
(bag T), (set T), (min E W) or (max E W) over every solution of GOAL,
binding nothing of GOAL's; min and max fail over no solution.  The
runtime form; a static GOAL compiles inline (GH #123, design D1)."
  (multiple-value-bind (kind template) (%aggregate-spec (deref-exp spec))
    (multiple-value-bind (value ok)
        (%aggregate-result kind (%findall-list template (var-deref goal)))
      (when ok
        (let ((old-trail (fill-pointer *trail*)))
          (when (unify result value) (funcall cont))
          (undo-bindings old-trail))))))

(def-global-prolog-functor show-prolog-vars/2 (var-names vars cont)
  (if (null vars)
      (format t "~&Yes")
      (loop for name in var-names
         for var in vars do
           (format t "~&~a = ~a" name (deref-exp var))))
  (if (continue-p)
      (funcall cont)
      (throw 'top-level-prove nil)))

(let ((graph-pkg (find-package :graph-db)))
#|
  (def-global-prolog-functor select/2 (var-names vars cont)
    (if (null vars)
        nil
        (push (loop for name in var-names
                 for var in vars
                 collect (let ((var (deref-exp var)))
                           (cond ((and (symbolp var)
                                       (eq graph-pkg (symbol-package var)))
                                  (symbol-name var))
                                 ((and (consp var)
                                       (eq (first var) name)
                                       (symbolp (second var))
                                       (eq graph-pkg
                                           (symbol-package (second var))))
                                  (list name (symbol-name (second var))))
                                 (t var))))
              *select-list*))
    (funcall cont))
|#

  (def-global-prolog-functor select/2 (var-names vars cont)
    (when *prolog-trace*
      (dbg "TRACE: SELECT/2(~A ~A)~%" var-names vars)
      (dbg "TRACE: SELECT/2 COUNT: ~A, SKIP: ~A" *select-current-count* *select-current-skip*)
      (dbg "TRACE: SELECT/2 SELECT-LIST: ~{~A~^ ~}" *select-list*))
    ;; :COUNT mode -- tally solutions (honoring :skip/:limit) without projecting
    ;; or consing any bindings.
    (when *select-count-only*
      (return-from select/2 (%count-tick cont)))
    (when (or (null *select-limit*)
              (< *select-current-count* *select-limit*))
      (when (not (null vars))
        (let ((r (loop for name in var-names
                    for var in vars
                    collect (let ((var (deref-exp var)))
                              (cond ((and (symbolp var)
                                          (eq graph-pkg (symbol-package var)))
                                     (symbol-name var))
                                    ((and (consp var)
                                          (eq (first var) name)
                                          (symbolp (second var))
                                          (eq graph-pkg
                                              (symbol-package (second var))))
                                     (list name (symbol-name (second var))))
                                    (t var))))))
          (when (and *select-skip* (<= *select-current-skip* *select-skip*))
            (incf *select-current-skip*))
          (when (or (null *select-skip*)
                    (> *select-current-skip* *select-skip*))
            (incf *select-current-count*)
            (cond (*select-callback*
                   ;; streaming: hand the row to the callback as it is produced,
                   ;; consing nothing onto *select-list*
                   (funcall *select-callback* (if *select-flat* (first r) r)))
                  (*select-flat*
                   (dolist (i r) (push i *select-list*)))
                  (t (push r *select-list*)))))))
    (if (or (null *select-limit*) (< *select-current-count* *select-limit*))
        (funcall cont)
        (throw :prolog-limit-reached nil)))

  (def-global-prolog-functor map-query/5
      (fn var-names vars collect-p remove-nulls-p cont)
    (when *prolog-trace*
      (format t "TRACE: MAP-QUERY/5 FN (~A) IS ~A~%COLLECT-P is ~A~%"
              (type-of fn) fn collect-p))
    (if (null vars)
        nil
        (let ((new-vars
               (loop for name in var-names
                  for var in vars
                  collect (let ((var (deref-exp var)))
                            (cond ((and (symbolp var)
                                        (eq graph-pkg (symbol-package var)))
                                   (symbol-name var))
                                  ((and (consp var)
                                        (eq (first var) name)
                                        (symbolp (second var))
                                        (eq graph-pkg
                                            (symbol-package (second var))))
                                   (list name (symbol-name (second var))))
                                  (t var))))))
          (let ((result (eval `(apply ,fn ',new-vars))))
            (when collect-p
              (unless (and remove-nulls-p (null result))
                (push result *select-list*))))))
    (funcall cont)))

;; GH #309: an unbound or non-vertex source arg must be the client's
;; error (QUERY-PRECONDITION-ERROR -> a GUI 400), not a
;; no-applicable-method deep inside MAP-EDGES -- ECL reports those as
;; bare SIMPLE-ERRORs no classifier can tell from a defect.
;; OUTGOING-EDGES/4 already guarded with VERTEX-P; these joined at #309.
(defun %require-vertex-arg (functor v)
  (unless (vertex-p v)
    (error 'query-precondition-error
           :reason (format nil "~A needs its vertex argument bound to ~
a vertex" functor))))

(def-global-prolog-functor outgoing-edges/2 (vertex var cont)
  (setq vertex (var-deref vertex)
        var (var-deref var))
  (when *prolog-trace*
    (format t "TRACE: outgoing-edges/2(~S ~S)~%" vertex var))
  (%require-vertex-arg 'outgoing-edges vertex)
  (map-edges (lambda (edge)
              (let ((old-trail (fill-pointer *trail*)))
                (when (unify var edge)
                  (funcall cont))
                (undo-bindings old-trail)))
             *graph* :vertex vertex :direction :out))

(def-global-prolog-functor outgoing-edges/3 (vertex edge-type var cont)
  (setq vertex (var-deref vertex)
        edge-type (var-deref edge-type)
        var (var-deref var))
  (when *prolog-trace*
    (format t "TRACE: outgoing-edges/3(~S ~S ~S)~%" vertex edge-type var))
  (%require-vertex-arg 'outgoing-edges vertex)
  (map-edges (lambda (edge)
              (let ((old-trail (fill-pointer *trail*)))
                (when (unify var edge)
                  (funcall cont))
                (undo-bindings old-trail)))
             *graph* :vertex vertex :direction :out :edge-type edge-type))

(def-global-prolog-functor incoming-edges/2 (vertex var cont)
  (setq vertex (var-deref vertex)
        var (var-deref var))
  (when *prolog-trace*
    (format t "TRACE: incoming-edges/2(~S ~S)~%" vertex var))
  (%require-vertex-arg 'incoming-edges vertex)
  (map-edges (lambda (edge)
              (let ((old-trail (fill-pointer *trail*)))
                (when (unify var edge)
                  (funcall cont))
                (undo-bindings old-trail)))
             *graph* :vertex vertex :direction :in))

(def-global-prolog-functor incoming-edges/3 (vertex edge-type var cont)
  (setq vertex (var-deref vertex)
        edge-type (var-deref edge-type)
        var (var-deref var))
  (when *prolog-trace*
    (format t "TRACE: incoming-edges/3(~S ~S ~S)~%" vertex edge-type var))
  (%require-vertex-arg 'incoming-edges vertex)
  (map-edges (lambda (edge)
               (let ((old-trail (fill-pointer *trail*)))
                 (when (unify var edge)
                   (funcall cont))
                 (undo-bindings old-trail)))
             *graph* :vertex vertex :direction :in :edge-type edge-type))

(def-global-prolog-functor incoming-edges/4 (vertex edge-type edge-var vertex-var
                                                    cont)
  (setq vertex (var-deref vertex)
        edge-type (var-deref edge-type)
        edge-var (var-deref edge-var)
        vertex-var (var-deref vertex-var))
  (when *prolog-trace*
    (format t "TRACE: incoming-edges/4(~S ~S ~S ~S)~%"
            vertex edge-type edge-var vertex-var))
  (%require-vertex-arg 'incoming-edges vertex)
  (map-edges (lambda (edge)
                 (let ((old-trail (fill-pointer *trail*)))
                   (when (unify edge-var edge)
                     (let ((v2 (lookup-vertex (from edge))))
                       (when (unify vertex-var v2)
                         (funcall cont))))
                   (undo-bindings old-trail)))
               *graph* :vertex vertex :direction :in :edge-type edge-type))

(def-global-prolog-functor outgoing-edges/4 (from edge-type edge-var to cont)
  (setq from (var-deref from)
        edge-type (var-deref edge-type)
        edge-var (var-deref edge-var)
        to (var-deref to))
  (when *prolog-trace*
    (format t "TRACE: outgoing-edges/4(~S ~S ~S ~S)~%"
            from edge-type edge-var to))
  (cond ((and (vertex-p from) (vertex-p to) (symbolp edge-type))
         (map-edges (lambda (edge)
                      (let ((old-trail (fill-pointer *trail*)))
                        (when (unify edge-var edge)
                          (funcall cont))
                        (undo-bindings old-trail)))
                    *graph*
                    :from-vertex from
                    :to-vertex to
                    :edge-type edge-type))
        ((and (vertex-p from) (vertex-p to))
         (map-edges (lambda (edge)
                      (let ((old-trail (fill-pointer *trail*)))
                        (when (unify edge-var edge)
                          (funcall cont))
                        (undo-bindings old-trail)))
                    *graph*
                    :from-vertex from
                    :to-vertex to))
        ((and (vertex-p from) (symbolp edge-type))
         (map-edges (lambda (edge)
                      (let ((old-trail (fill-pointer *trail*)))
                        (when (unify edge-var edge)
                          (let ((v2 (lookup-vertex (to edge))))
                            (when (unify to v2)
                              (funcall cont))))
                        (undo-bindings old-trail)))
                    *graph* :vertex from :direction :out :edge-type edge-type))
        ((and (vertex-p to) (symbolp edge-type))
         (map-edges (lambda (edge)
                      (let ((old-trail (fill-pointer *trail*)))
                        (when (unify edge-var edge)
                          (let ((v2 (lookup-vertex (from edge))))
                            (when (unify from v2)
                              (funcall cont))))
                        (undo-bindings old-trail)))
                    *graph* :vertex to :direction :in :edge-type edge-type))
        ((symbolp edge-type)
         ;; Neither end is a vertex: every edge of the type (GH #622).
         (map-edges (lambda (edge)
                      (let ((old-trail (fill-pointer *trail*)))
                        (when (unify edge-var edge)
                          (let ((v1 (lookup-vertex (from edge)))
                                (v2 (lookup-vertex (to edge))))
                            (when (and (unify from v1) (unify to v2))
                              (funcall cont))))
                        (undo-bindings old-trail)))
                    *graph* :edge-type edge-type))))

(def-global-prolog-functor invoke-view/4 (class-name view-name key node cont)
  ;; FIXME: does it make more sense to return the key/value or the key/node?
  (when *prolog-trace*
    (format t "TRACE: INVOKE-VIEW/4(~A ~A ~A ~A)~%" class-name view-name key node))
  (setq class-name (var-deref class-name)
        view-name (var-deref view-name)
        key (var-deref key)
        node (var-deref node))
  (dolist (pair (if (and (var-p key) (bound-p key))
                    (invoke-graph-view class-name view-name :key (var-deref key))
                    (invoke-graph-view class-name view-name)))
    (let ((old-trail (fill-pointer *trail*)))
      (when (and (unify key (cdr (assoc :key pair)))
                 (unify node (lookup-vertex (cdr (assoc :id pair)))))
        (funcall cont))
      (undo-bindings old-trail))))

(def-global-prolog-functor invoke-view/5 (class-name view-name key node value cont)
  (when *prolog-trace*
    (format t "TRACE: INVOKE-VIEW/5(~A ~A ~A ~A ~A)~%" class-name view-name key node value))
  (setq class-name (var-deref class-name)
        view-name (var-deref view-name)
        key (var-deref key)
        value (var-deref value)
        node (var-deref node))
  (dolist (pair (if (and (var-p key) (bound-p key))
                    (invoke-graph-view class-name view-name :key (var-deref key))
                    (invoke-graph-view class-name view-name)))
    (let ((old-trail (fill-pointer *trail*)))
      (when (and (unify key (cdr (assoc :key pair)))
                 (unify value (cdr (assoc :value pair)))
                 (unify node (lookup-vertex (cdr (assoc :id pair)))))
        (funcall cont))
      (undo-bindings old-trail))))

(def-global-prolog-functor invoke-reduced-view/4 (class-name view-name key value cont)
  (when *prolog-trace*
    (format t "TRACE: INVOKE-REDUCED-VIEW/4(~A ~A ~A ~A)~%" class-name view-name key value))
  (setq value (var-deref value)
        class-name (var-deref class-name)
        view-name (var-deref view-name)
        key (var-deref key))
  (if (not (var-p key))
      (let ((alist (invoke-graph-view class-name view-name :key key :group-p t)))
        (when (and alist
                   (unify key (cdr (assoc :key alist)))
                   (unify value (cdr (assoc :value alist))))
          (funcall cont)))
      (map-reduced-view (lambda (k i v)
                          (declare (ignore i))
                          (let ((old-trail (fill-pointer *trail*)))
                            (when (and (unify key k)
                                       (unify value v))
                              (funcall cont))
                            (undo-bindings old-trail)))
                        class-name view-name)))

(defun %slot-value-guarded (node slot)
  "Two values: NODE's SLOT and T, or NIL and NIL on a read error --
not the keyword :FAIL, which a slot may legitimately hold (GH #351).
Guards ONLY the read: the continuation is the rest of the query and
must keep its own errors."
  (handler-case (values (node-slot-value node slot) t)
    (error (c)
      (log:error "Problem reading (node-slot-value ~A ~A): ~A"
                 node slot c)
      (values nil nil))))

(defun %node-has-slot-p (node slot)
  "SLOT (a symbol from any package) names a data slot of NODE's type.
NIL, not an error, when SLOT is not a symbol at all (GH #351)."
  (and (symbolp slot)
       (member (symbol-name slot) (data-slots (class-of node))
               :key #'symbol-name :test #'string=)))

(defun %unify-slot (node slot var cont)
  "The bound-node cases of NODE-SLOT-VALUE/3 (GH #351): SLOT bound
reads it; SLOT unbound yields every data slot, keyword-named.  The
unbound-slot arm requires NODE to be a NODE-P (DATA-SLOTS has no
method for any other class); a non-node NODE, or a non-symbol bound
SLOT, fails the goal rather than reading."
  (cond ((var-p slot)
         (when (node-p node)
           (dolist (s (data-slots (class-of node)))
             (let ((old-trail (fill-pointer *trail*)))
               (multiple-value-bind (value read-p)
                   (%slot-value-guarded node s)
                 (when read-p
                   (when (and (unify slot (intern (symbol-name s) :keyword))
                              (unify var value))
                     (funcall cont))))
               (undo-bindings old-trail)))))
        ((symbolp slot)
         (multiple-value-bind (value read-p) (%slot-value-guarded node slot)
           (when read-p
             (when (unify var value)
               (funcall cont)))))))

(def-global-prolog-functor node-slot-value/3 (node slot var cont)
  "NODE-SLOT-VALUE(node, slot, value) (GH #351).  NODE bound, SLOT
bound: unifies VALUE with that data slot's reading.  NODE bound, SLOT
unbound: one solution per data slot, SLOT keyword-named.  NODE
unbound: a full scan of every vertex of every type -- one inference
per vertex against :MAX-INFERENCES/:TIMEOUT, same as IS-A/2's
both-unbound arm -- unifying NODE with each and recursing on SLOT as
above; a vertex whose type lacks a bound SLOT is skipped, not read as
NIL.  Trap: NODE unbound is O(every vertex), never call it unbounded
on a free-text surface without a resource budget."
  (setq node (var-deref node)
        slot (var-deref slot)
        var (var-deref var))
  (if (var-p node)
      ;; Enumerate as IS-A/2's both-unbound arm does: per-type scans,
      ;; each through LOOKUP-VERTEX, so a snapshot reader sees its own
      ;; epoch.  A vertex whose type lacks a bound SLOT is skipped, not
      ;; read as NIL (GH #351).
      (dolist (type-id (list-vertex-types *graph*))
        (when (lookup-node-type-by-id type-id :vertex)
          (map-vertices
           (lambda (vertex)
             ;; One inference per vertex visited: UNIFY fails silently
             ;; for most, so without this %TICK a bound scan never
             ;; hits a goal boundary and the budget can't stop it
             ;; (GH #351).
             (%tick)
             (when (or (var-p slot) (%node-has-slot-p vertex slot))
               (let ((old-trail (fill-pointer *trail*)))
                 (when (unify node vertex)
                   (%unify-slot vertex slot var cont))
                 (undo-bindings old-trail))))
           *graph* :vertex-type type-id :include-subclasses-p nil)))
      (%unify-slot node slot var cont)))

(def-global-prolog-functor weight/2 (edge var cont)
  (setq edge (var-deref edge)
        var (var-deref var))
  (when (and (typep edge 'edge)
             (unify var (weight edge)))
    (funcall cont)))

(def-global-prolog-functor unique/1 (node cont)
  "Succeed the first time NODE's variable is bound to a given node in
this query; a value that is no node always passes.  A literal, as
(= ?x 3) leaves one at compile time, keeps its table under NIL
(GH #624)."
  (let ((var-name (and (var-p node) (var-name node))))
    (let ((table (or (gethash var-name *seen-table*)
                     (setf (gethash var-name *seen-table*)
                           (make-node-table)))))
      (setq node (var-deref node))
      ;; On ECL MAKE-NODE-TABLE is an EQUALP table keyed by node-id (ECL has no
      ;; custom hash-table tests); elsewhere it is a NODE-EQUAL table keyed by
      ;; the node object.  NODE-EQUAL is (equalp (id x) (id y)), so keying by
      ;; (id node) under EQUALP is equivalent.
      (let ((key #+ecl (and (node-p node) (id node))
                 #-ecl node))
        (when (or (not (node-p node))
                  (null (gethash key table)))
          (when (node-p node)
            (setf (gethash key table) node))
          (funcall cont))))))

(def-global-prolog-functor is-a/2 (node type cont)
  (setq node (var-deref node)
        type (var-deref type))
  (cond ((and (vertex-p node) (symbolp type))
         (when (typep node type)
           (funcall cont)))
        ((vertex-p node)
         (when (unify type (type-of node))
           (funcall cont)))
        ((and (symbolp type) (lookup-node-type-by-name type :vertex))
         (map-vertices
          (lambda (vertex)
            (let ((old-trail (fill-pointer *trail*)))
              (when (unify node vertex)
                (funcall cont))
              (undo-bindings old-trail)))
          *graph* :vertex-type type))
        (t
         ;; Both NODE and TYPE unbound: enumerate every vertex.  Rather than a
         ;; single untyped lhash scan (which reads LIVE versions, bypassing
         ;; snapshot isolation), delegate to per-type scans -- each goes through
         ;; LOOKUP-VERTEX, so under a snapshot transaction every vertex resolves
         ;; at the reader's epoch.  :INCLUDE-SUBCLASSES-P NIL visits each vertex
         ;; exactly once, under its own type-id (vertex type-ids start at 1, so
         ;; the 0 sentinel from LIST-VERTEX-TYPES never resolves and is skipped).
         (dolist (type-id (list-vertex-types *graph*))
           (when (lookup-node-type-by-id type-id :vertex)
             (map-vertices
              (lambda (vertex)
                (let ((old-trail (fill-pointer *trail*)))
                  (when (unify node vertex)
                    (when (unify type (type-of vertex))
                      (funcall cont)))
                  (undo-bindings old-trail)))
              *graph* :vertex-type type-id :include-subclasses-p nil))))))

(def-global-prolog-functor retract/1 (node cont)
  (require-effect :write)
  (setq node (var-deref node))
  (when (node-p node)
    (mark-deleted node)
    (funcall cont)))

(def-global-prolog-functor retract/3 (edge-type from to cont)
  (require-effect :write)
  (setq edge-type (var-deref edge-type)
        from (var-deref from)
        to (var-deref to))
  (cond ((and (symbolp edge-type) (vertex-p from) (vertex-p to))
         ;; use vev-index and delete
         (map-edges (lambda (edge)
                      (let ((old-trail (fill-pointer *trail*)))
                        (dbg "1: retracting ~A" edge)
                        (mark-deleted edge)
                        (funcall cont)
                        (undo-bindings old-trail)))
                    *graph*
                    :edge-type edge-type
                    :from-vertex from
                    :to-vertex to))
        ((and (symbolp edge-type) (vertex-p from))
         ;; use ve-out-index and delete
         (map-edges (lambda (edge)
                      (let ((old-trail (fill-pointer *trail*)))
                        (when (unify to (lookup-vertex (to edge)))
                          (dbg "2: retracting ~A" edge)
                          (mark-deleted edge)
                          (funcall cont))
                        (undo-bindings old-trail)))
                    *graph*
                    :edge-type edge-type
                    :vertex from
                    :direction :out))
        ((and (symbolp edge-type) (vertex-p to))
         ;; use ve-in-index and delete
         (map-edges (lambda (edge)
                      (let ((old-trail (fill-pointer *trail*)))
                        (when (unify from (lookup-vertex (from edge)))
                          (dbg "3: retracting ~A" edge)
                          (mark-deleted edge)
                          (funcall cont))
                        (undo-bindings old-trail)))
                    *graph*
                    :edge-type edge-type
                    :vertex to
                    :direction :in))
        (t
         (error 'prolog-error
                :reason
                (format nil "retract/3: cowardly refusing to retract(~A ~A ~A)"
                        edge-type from to)))))

;;; ---------------------------------------------------------------------------
;;; Spatial predicates (part of the public spatial extension).
;;;
;;; These are pure geometric building blocks over bound coordinate/geometry
;;; values -- they carry no domain knowledge and need no spatial index.  Compose
;;; them with slot accessors to filter graph nodes by location, e.g.:
;;;   (select-flat (?n)
;;;     (is-a ?n sensor)
;;;     (node-slot-value ?n lon ?lon) (node-slot-value ?n lat ?lat)
;;;     (geo-near ?lat ?lon 45.67 12.34 500.0))
;;; Index-backed, node-yielding spatial functors come once the write-path hook
;;; populates the spatial index (deferred with the MVCC apply-path work).
;;; ---------------------------------------------------------------------------

(def-global-prolog-functor geo-distance/5 (?lat1 ?lon1 ?lat2 ?lon2 ?dist cont)
  "Unify ?DIST with the geodesic distance (metres) between (?LAT1,?LON1) and
(?LAT2,?LON2).  The four coordinates must be bound numbers."
  (let ((lat1 (var-deref ?lat1)) (lon1 (var-deref ?lon1))
        (lat2 (var-deref ?lat2)) (lon2 (var-deref ?lon2)))
    (when (and (numberp lat1) (numberp lon1) (numberp lat2) (numberp lon2))
      ;; Clamp to the globe before the trigonometry: a bignum or ratio
      ;; coordinate overflows on coercion, and NUMBERP admits both
      ;; (GH #279).  Same clamp the index path applies.
      (when (unify ?dist (geodesic-distance (clamp-latitude lat1)
                                            (clamp-longitude lon1)
                                            (clamp-latitude lat2)
                                            (clamp-longitude lon2)))
        (funcall cont)))))

(def-global-prolog-functor geo-near/5 (?lat1 ?lon1 ?lat2 ?lon2 ?radius cont)
  "Succeed when (?LAT1,?LON1) and (?LAT2,?LON2) are within ?RADIUS metres of one
another.  All five arguments must be bound numbers."
  (let ((lat1 (var-deref ?lat1)) (lon1 (var-deref ?lon1))
        (lat2 (var-deref ?lat2)) (lon2 (var-deref ?lon2)) (radius (var-deref ?radius)))
    (when (and (numberp lat1) (numberp lon1) (numberp lat2) (numberp lon2)
               (numberp radius))
      ;; See GEO-DISTANCE/5.  RADIUS stays exact: it is only compared
      ;; against, never coerced, so a bignum is harmless there.
      (when (<= (geodesic-distance (clamp-latitude lat1)
                                   (clamp-longitude lon1)
                                   (clamp-latitude lat2)
                                   (clamp-longitude lon2))
                radius)
        (funcall cont)))))

(def-global-prolog-functor geo-within/3 (?lon ?lat ?area cont)
  "Succeed when point (?LON, ?LAT) lies within the :POLYGON or :MULTIPOLYGON
geometry ?AREA.  ?LON/?LAT must be bound numbers and ?AREA a bound geometry."
  (let ((lon (var-deref ?lon)) (lat (var-deref ?lat)) (area (var-deref ?area)))
    (when (and (numberp lon) (numberp lat) (geometryp area))
      ;; See GEO-DISTANCE/5: clamp to the globe before any coercion.
      (when (geometry-contains-point-p area (clamp-longitude lon)
                                       (clamp-latitude lat))
        (funcall cont)))))

;;; ---------------------------------------------------------------------------
;;; Cartesian tests over bound values (GH #506): point-distance/3 and
;;; point-within/3.  A point is a list of reals, or a string of decimal
;;; numbers separated by commas -- a claim's keys are strings, and a
;;; premise binds nothing else.  They read no store, so a forward rule's
;;; delta sees everything they depend on (rules/standing.lisp: :TEST).
;;; ---------------------------------------------------------------------------

(defparameter *point-max-dimensions* 16
  "The most coordinates a point may have, so one call's cost is bounded
by the query's length.")

(defparameter *point-max-number-length* 40
  "The most characters one number of a point's string may have.")

(defun %point-refuse (control &rest args)
  "Signal QUERY-PRECONDITION-ERROR: a malformed point must not read as
\"not within\" (as a malformed instant must not, GH #388)."
  (error 'query-precondition-error
         :reason (apply #'format nil control args)))

(defun %parse-decimal (text)
  "TEXT -- an optional sign, digits, and an optional point with digits
after it, spaces around it ignored -- as an exact rational.  Never the
reader, and no exponent.  A digit is one of 0 to 9: DIGIT-CHAR-P takes
some of other scripts.  Signals QUERY-PRECONDITION-ERROR otherwise."
  (let* ((s (string-trim " " text))
         (n (length s)))
    (flet ((bad () (%point-refuse "~S is not a decimal number" text))
           (digit-p (c) (char<= #\0 c #\9)))
      (when (or (zerop n) (> n *point-max-number-length*))
        (bad))
      (let* ((signed (find (char s 0) "+-"))
             (dot (position #\. s))
             (whole (subseq s (if signed 1 0) (or dot n)))
             (fraction (if dot (subseq s (1+ dot)) "")))
        (unless (and (plusp (length whole))
                     (every #'digit-p whole)
                     (every #'digit-p fraction)
                     (or (null dot) (plusp (length fraction))))
          (bad))
        (let ((value (+ (parse-integer whole)
                        (if dot
                            (/ (parse-integer fraction)
                               (expt 10 (length fraction)))
                            0))))
          (if (char= (char s 0) #\-) (- value) value))))))

(defun %split-on-commas (string)
  "STRING's pieces between commas, empty ones kept."
  (loop with start = 0
        for comma = (position #\, string :start start)
        collect (subseq string start comma)
        while comma
        do (setf start (1+ comma))))

(defun %point-arg (arg)
  "ARG as a point: a list of reals, or :UNBOUND when ARG or one of its
coordinates is an unbound variable.  A string's numbers are exact
rationals.  Signals QUERY-PRECONDITION-ERROR for anything else, and for
a dimension outside 1 to *POINT-MAX-DIMENSIONS*."
  (let ((value (var-deref arg)))
    (flet ((checked (coordinates)
             (if (<= 1 (length coordinates) *point-max-dimensions*)
                 coordinates
                 (%point-refuse "a point has 1 to ~D coordinates, not ~D"
                                *point-max-dimensions*
                                (length coordinates)))))
      (cond ((var-p value) :unbound)
            ((stringp value)
             (checked (mapcar #'%parse-decimal (%split-on-commas value))))
            ((and (consp value) (alexandria:proper-list-p value))
             (let ((coordinates
                     (mapcar (lambda (x) (var-deref x)) value)))
               (cond ((some #'var-p coordinates) :unbound)
                     ((every #'realp coordinates) (checked coordinates))
                     (t (%point-refuse "~S is not a point" value)))))
            (t (%point-refuse "~S is not a point" value))))))

(defun %radius-arg (arg)
  "ARG as a radius: a real that is not negative, a decimal string read
exactly, or :UNBOUND.  Signals QUERY-PRECONDITION-ERROR otherwise."
  (let* ((value (var-deref arg))
         (radius (cond ((var-p value) :unbound)
                       ((realp value) value)
                       ((stringp value) (%parse-decimal value))
                       (t (%point-refuse "~S is not a radius" value)))))
    (when (and (realp radius) (minusp radius))
      (%point-refuse "a radius is not negative: ~S" value))
    radius))

(defun %in-range (thunk control &rest args)
  "THUNK's value, a real.  A float overflow is refused with CONTROL and
ARGS, whether it is signalled or, with float traps off as on CCL,
comes back as an infinity or a NaN (GH #533)."
  (or (handler-case
          (let ((value (funcall thunk)))
            (and (or (not (floatp value))
                     (<= most-negative-double-float value
                         most-positive-double-float))
                 value))
        (arithmetic-error () nil))
      (apply #'%point-refuse control args)))

(defun %point-distance-squared (a b)
  "The squared Euclidean distance between points A and B, exact when
every coordinate is rational.  Signals QUERY-PRECONDITION-ERROR when
their dimensions differ or the arithmetic overflows."
  (unless (= (length a) (length b))
    (%point-refuse "points of ~D and ~D coordinates" (length a) (length b)))
  (%in-range (lambda ()
               (loop for x in a
                     for y in b
                     sum (let ((d (- x y))) (* d d))))
             "the distance between the points is out of range"))

(defun %exact-sqrt (x)
  "The square root of X, a real that is not negative: exact when X is
the square of a rational, else a double-float."
  (flet ((float-sqrt ()
           (%in-range (lambda () (sqrt (coerce x 'double-float)))
                      "the distance is out of range")))
    (if (rationalp x)
        (let ((n (isqrt (numerator x)))
              (d (isqrt (denominator x))))
          (if (and (= (* n n) (numerator x)) (= (* d d) (denominator x)))
              (/ n d)
              (float-sqrt)))
        (float-sqrt))))

(def-global-prolog-functor point-distance/3 (?a ?b ?d cont)
  "Unify ?D with the Euclidean distance between points ?A and ?B: exact
when it is rational (3,4 from 0,0 is 5), else a double-float.  A point
is a list of reals or a string of decimal numbers separated by commas.
An unbound point fails; a malformed one, or two of different dimension,
signals QUERY-PRECONDITION-ERROR.  Compare the distance with <, not by
passing a bound ?D: 5 does not unify with 5.0d0 (GH #506)."
  (let ((a (%point-arg ?a))
        (b (%point-arg ?b)))
    (unless (or (eq a :unbound) (eq b :unbound))
      (when (unify ?d (%exact-sqrt (%point-distance-squared a b)))
        (funcall cont)))))

(def-global-prolog-functor point-within/3 (?a ?b ?r cont)
  "Succeed when points ?A and ?B are at most ?R apart, a point on the
boundary included.  Squares are compared, so with rational coordinates
and radius -- integers, or decimal strings -- the test is exact.  An
unbound argument fails; a malformed one signals
QUERY-PRECONDITION-ERROR (GH #506)."
  (let ((a (%point-arg ?a))
        (b (%point-arg ?b))
        (r (%radius-arg ?r)))
    (unless (or (eq a :unbound) (eq b :unbound) (eq r :unbound))
      (when (<= (%point-distance-squared a b)
                (%in-range (lambda () (* r r))
                           "the radius ~S is out of range" r))
        (funcall cont)))))

;;; Generated edge functors (GH #172, R1).  DEF-NODE-TYPE used to inline
;;; two DEF-GLOBAL-PROLOG-FUNCTOR forms per edge type; they live here as
;;; closure builders so the runtime schema path installs the identical
;;; behaviour.  They belong in this file, not schema.lisp: VAR-DEREF is a
;;; macro defined in prologc.lisp, which schema.lisp precedes.

(defun %require-bound-ends-vertices (label from to)
  "Refuse FROM or TO, dereferenced, when bound to something that is no
vertex, as %REQUIRE-VERTEX-ARG does (GH #629)."
  (unless (var-p from) (%require-vertex-arg label from))
  (unless (var-p to) (%require-vertex-arg label to)))

(defun %edge-functor/2 (name)
  "The <NAME>/2 functor for edge type NAME: solve (from to) over NAME
edges, whichever of FROM/TO is bound (GH #172)."
  (let ((label (format nil "~A/2" (symbol-name name))))
    (lambda (from to cont)
      (setq from (var-deref from)
            to (var-deref to))
      (when *prolog-trace*
        (format t "TRACE: ~A(~S ~S)~%" label from to))
      (%require-bound-ends-vertices label from to)
      (flet ((both (edge)
               (let ((old-trail (fill-pointer *trail*)))
                 (let ((v1 (lookup-vertex (from edge))))
                   (when (unify from v1)
                     (let ((v2 (lookup-vertex (to edge))))
                       (when (unify to v2)
                         (funcall cont)))))
                 (undo-bindings old-trail)))
             (bind-to (edge)
               (let ((old-trail (fill-pointer *trail*)))
                 (let ((v2 (lookup-vertex (to edge))))
                   (when (unify to v2)
                     (funcall cont)))
                 (undo-bindings old-trail)))
             (bind-from (edge)
               (let ((old-trail (fill-pointer *trail*)))
                 (let ((v2 (lookup-vertex (from edge))))
                   (when (unify from v2)
                     (funcall cont)))
                 (undo-bindings old-trail))))
        (cond ((and (not (var-p from)) (not (var-p to)))
               (map-edges #'both *graph* :from-vertex from
                          :to-vertex to :edge-type name))
              ((not (var-p from))
               (map-edges #'bind-to *graph* :vertex from
                          :direction :out :edge-type name))
              ((not (var-p to))
               (map-edges #'bind-from *graph* :vertex to
                          :direction :in :edge-type name))
              (t
               (map-edges #'both *graph* :edge-type name)))))))

(defun %edge-functor/3 (name)
  "The <NAME>/3 functor for edge type NAME: as <NAME>/2, also unifying
the edge weight (GH #172)."
  (let ((label (format nil "~A/3" (symbol-name name))))
    (lambda (from to weight cont)
      (setq from (var-deref from)
            to (var-deref to)
            weight (var-deref weight))
      (when *prolog-trace*
        (format t "TRACE: ~A(~S ~S ~S)~%" label from to weight))
      (%require-bound-ends-vertices label from to)
      (flet ((both (edge)
               (let ((old-trail (fill-pointer *trail*)))
                 (let ((v1 (lookup-vertex (from edge))))
                   (when (unify from v1)
                     (let ((v2 (lookup-vertex (to edge))))
                       (when (unify to v2)
                         (when (unify weight (weight edge))
                           (funcall cont))))))
                 (undo-bindings old-trail)))
             (bind-to (edge)
               (let ((old-trail (fill-pointer *trail*)))
                 (let ((v2 (lookup-vertex (to edge))))
                   (when (unify to v2)
                     (when (unify weight (weight edge))
                       (funcall cont))))
                 (undo-bindings old-trail)))
             (bind-from (edge)
               (let ((old-trail (fill-pointer *trail*)))
                 (let ((v2 (lookup-vertex (from edge))))
                   (when (unify from v2)
                     (when (unify weight (weight edge))
                       (funcall cont))))
                 (undo-bindings old-trail))))
        (cond ((and (not (var-p from)) (not (var-p to)))
               (map-edges #'both *graph* :from-vertex from
                          :to-vertex to :edge-type name))
              ((not (var-p from))
               (map-edges #'bind-to *graph* :vertex from
                          :direction :out :edge-type name))
              ((not (var-p to))
               (map-edges #'bind-from *graph* :vertex to
                          :direction :in :edge-type name))
              (t
               (map-edges #'both *graph* :edge-type name)))))))

(defun %install-edge-functors (name)
  "Install <NAME>/2 and <NAME>/3 for edge type NAME exactly as
DEF-GLOBAL-PROLOG-FUNCTOR would: FDEFINITION (the compiler's fallback),
export, and *PROLOG-GLOBAL-FUNCTORS* (what COMPILE-CALL reads).  The
symbols are interned in NAME's own package.  Skipped, with a warning
naming NAME, when that package is COMMON-LISP or KEYWORD -- neither
tolerates new symbols (GH #172)."
  (let ((pkg (%schema-symbol-package name)))
    ;; The compiled query cache keys on this (GH #376, design D3).
    (incf *functor-generation*)
    (if (member pkg (list (find-package :common-lisp)
                          (find-package :keyword)))
        (warn "Skipping edge functor install for ~S: its package ~A ~
is locked (GH #172)." name (package-name pkg))
        (flet ((install (suffix fn)
                 (let ((sym (intern (concatenate 'string
                                                 (symbol-name name)
                                                 suffix)
                                    pkg)))
                   (setf (fdefinition sym) fn)
                   (export sym pkg)
                   (setf (gethash sym *prolog-global-functors*) fn)
                   sym)))
          (let ((s2 (install "/2" (%edge-functor/2 name)))
                (s3 (install "/3" (%edge-functor/3 name)))
                (path (lambda (bound args graph)
                        (declare (ignore graph))
                        (destructuring-bind (from to &rest more) args
                          (declare (ignore more))
                          (cond ((and (first bound) (second bound))
                                 "vev index: one lookup")
                                ((first bound)
                                 (format nil "ve-out index of ~A" from))
                                ((second bound)
                                 (format nil "ve-in index of ~A" to))
                                (t (format nil "every ~A edge"
                                           (symbol-name name))))))))
            ;; What EXPLAIN-GOALS says of a call on this edge type
            ;; (design D3, GH #124): the index MAP-EDGES reads.
            (register-access-path s2 path)
            (register-access-path s3 path))))
    name))
