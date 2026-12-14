;;;; This is Kevin Raison's customization of Mr. Norvig's PAIP Prolog.
;;;; Thanks Mr. Norvig!
;;;; Copyright (c) 1991 Peter Norvig, (c) 2010 Kevin Raison
(in-package #:graph-db)

(defstruct (prolog-gensym
             (:conc-name pg-))
  (counter 0 :type (unsigned-byte 64))
  #+ccl (lock (ccl:make-lock))
  #+ecl (lock (mp:make-lock))
  (symbols nil :type list))

(defvar *prolog-gensym* (make-prolog-gensym))

(defun prolog-gensym (&optional (thing "PROVE"))
  #+sbcl
  (or (sb-ext:atomic-pop (pg-symbols *prolog-gensym*))
      (let ((num (sb-ext:atomic-incf (pg-counter *prolog-gensym*))))
        (make-symbol (format nil "~A~D" thing num))))
  #+lispworks
  (or (sys:atomic-pop (pg-symbols *prolog-gensym*))
      (let ((num (sys:atomic-incf (pg-counter *prolog-gensym*))))
        (make-symbol (format nil "~A~D" thing num))))
  #+ccl
  (with-lock ((pg-lock *prolog-gensym*))
    (or (pop (pg-symbols *prolog-gensym*))
        (let ((num (incf (pg-counter *prolog-gensym*))))
          (make-symbol (format nil "~A~D" thing num)))))
  #+ecl
  (with-lock ((pg-lock *prolog-gensym*))
    (or (pop (pg-symbols *prolog-gensym*))
        (let ((num (incf (pg-counter *prolog-gensym*))))
          (make-symbol (format nil "~A~D" thing num))))))

(defun release-prolog-symbol (symbol)
  #+sbcl
  (sb-ext:atomic-push symbol (pg-symbols *prolog-gensym*))
  #+lispworks
  (sys:atomic-push symbol (pg-symbols *prolog-gensym*))
  #+ccl
  (with-lock ((pg-lock *prolog-gensym*))
    (push symbol (pg-symbols *prolog-gensym*)))
  #+ecl
  (with-lock ((pg-lock *prolog-gensym*))
    (push symbol (pg-symbols *prolog-gensym*))))

(defvar *traced-functor-names* nil
  "NIL for every functor, else the names TRACE-PROLOG was given, as
strings: \"NAME/N\" for one arity, \"NAME/\" for every arity.")

(defun %traced-p (functor)
  (or (null *traced-functor-names*)
      (let ((name (symbol-name functor)))
        (some (lambda (pattern)
                (if (char= (char pattern (1- (length pattern))) #\/)
                    (and (> (length name) (length pattern))
                         (string= pattern name :end2 (length pattern)))
                    (string= pattern name)))
              *traced-functor-names*))))

(defun %print-port (port functor args depth)
  "One trace line per port to *TRACE-OUTPUT* (tracer design D2, GH
#124): [DEPTH], two spaces per level, the port, the functor, and the
arguments dereferenced; a :CLAUSE event as POS/N, 1-based; a :TABLE
event as its path word and count (tabling design D7, GH #122)."
  (when (%traced-p functor)
    (let ((*print-length* 8) (*print-level* 3) (*print-pretty* nil))
      (format *trace-output* "~&[~D] ~v@{  ~}~A ~A" depth depth
              (symbol-name port) (symbol-name functor))
      (case port
        (:clause
         (format *trace-output* " ~D/~D~%" (1+ (first args)) (second args)))
        ;; (:complete n), (:leader passes), (:follower n), (:consume n).
        (:table
         (format *trace-output* " ~(~A~) ~D~%" (first args) (second args)))
        (t
         (format *trace-output* " (~{~S~^ ~})~%" (mapcar #'deref-exp args))))
      (finish-output *trace-output*))))

(defun trace-prolog (&rest names)
  "Print the four ports of every goal call, or of the functors NAMES
name: a symbol with an arity suffix (TE-G/1) traces that functor, a
bare one (TE-G) every arity of it; matched by name, so a functor in a
schema package is named as written.  The compiler's own chatter is
*PROLOG-TRACE*, separate (GH #124)."
  (setf *traced-functor-names*
        (mapcar (lambda (n)
                  (let ((s (string-upcase (string n))))
                    (if (find #\/ s) s (concatenate 'string s "/"))))
                names))
  (setf *prolog-port-hook* #'%print-port)
  names)

(defun untrace-prolog ()
  "Stop printing the ports."
  (setf *prolog-port-hook* nil *traced-functor-names* nil))

(define-condition prolog-error (error)
  ((reason :initarg :reason :initform nil)
   ;; The ISO error term (the "ball") this condition carries, for catch/3 to
   ;; unify against.  NIL for a bare error (catch/3 then synthesizes one).
   (ball :initarg :ball :initform nil :reader prolog-error-ball))
  (:report (lambda (error stream)
             (with-slots (reason) error
               (format stream "Prolog error: ~A." reason)))))

;;; ---------------------------------------------------------------------------
;;; ISO error balls (#45).  Built-in errors carry an ISO-style term so a query
;;; can catch them with catch/3.  The error vocabulary is KEYWORDS so a ball
;;; unifies regardless of the query's package: (:error FORMAL CONTEXT), with
;;; FORMAL e.g. (:existence-error :procedure foo/2) or :instantiation-error.
;;; ---------------------------------------------------------------------------

(defun iso-ball (formal &optional context)
  "An ISO-style error ball (:error FORMAL CONTEXT)."
  (list :error formal context))

(defun existence-error-ball (kind what) (iso-ball (list :existence-error kind what)))
(defun instantiation-error-ball () (iso-ball :instantiation-error))
(defun resource-error-ball (resource) (iso-ball (list :resource-error resource)))
(defun permission-error-ball (operation type culprit)
  (iso-ball (list :permission-error operation type culprit)))
(defun type-error-ball (type culprit) (iso-ball (list :type-error type culprit)))

(define-condition prolog-throw (prolog-error)
  ()
  (:documentation "A ball thrown by throw/1, to be matched by an enclosing
catch/3.  A subclass of PROLOG-ERROR, so an uncaught throw aborts the query.")
  (:report (lambda (c stream)
             (format stream "Prolog ball thrown: ~S" (prolog-error-ball c)))))

(define-condition prolog-resource-error (prolog-error)
  ()
  (:documentation "Signaled when a query exceeds a resource bound -- its
inference budget (*INFERENCE-BUDGET* / the :MAX-INFERENCES select option) or its
wall-clock deadline (*QUERY-DEADLINE* / the :TIMEOUT option).  A subclass of
PROLOG-ERROR, so it aborts the query but is catchable; it lets a runaway or
cyclic recursion fail cleanly instead of crashing the Lisp control stack."))

(define-condition prolog-unstratified-error (prolog-error)
  ((functor :initarg :functor :reader prolog-unstratified-error-functor))
  (:documentation "Signaled when a tabled predicate is read as closed (not,
forall, if with an else arm, findall, bagof, setof) inside its own
recursive component (tabling design D4, GH #122).  A PROLOG-ERROR that
catch/3 declines, like the resource and permission errors: the program
is unstratified and no recovery branch may derive from the half table."))

(defun %unstratified (functor)
  "Signal PROLOG-UNSTRATIFIED-ERROR for the functor symbol FUNCTOR."
  (error 'prolog-unstratified-error
         :functor functor
         :reason (format nil "tabled ~A is read as closed inside its own ~
recursive component (unstratified)" functor)
         :ball (permission-error-ball :negate :procedure functor)))

(defvar *active-catches* nil
  "Markers of the catch/3 frames currently protecting their Goal (not their
continuation).  catch/3's handler only fires for a throw while its own marker is
present, so an error from the continuation after Goal succeeds is not caught.")

(defstruct (var (:constructor ? ())
                (:print-function print-var))
  (name (incf *var-counter*))
  (binding +unbound+))

(defun bound-p (var) (not (eq (var-binding var) +unbound+)))

(defmacro var-deref (exp)
  "Follow pointers for bound variables."
  `(progn (loop while (and (var-p ,exp) (bound-p ,exp))
             do (setf ,exp (var-binding ,exp)))
          ,exp))

(defun print-var (var stream depth)
  (if (or (and *print-level*
               (>= depth *print-level*))
          (var-p (var-deref var)))
      (format stream "?~a" (var-name var))
      (write var :stream stream)))

(defgeneric prolog-equal (x y)
  (:documentation "Generic equality operator for prolog unification.
 Specialize this for new types that will be stored in the db.")
  (:method ((x number) (y number)) (= x y))
  (:method ((x string) (y string)) (string= x y))
  ;; A keyword-valued slot has no keyword spelling in a guarded query
  ;; (the screen refuses every colon), so a string stands in for one,
  ;; case-insensitively; two strings stay STRING= (GH #351).
  ;; KEYWORD is a type, not a class: dispatch on SYMBOL.
  (:method ((x string) (y symbol))
    (if (keywordp y) (string-equal x (symbol-name y)) (call-next-method)))
  (:method ((x symbol) (y string))
    (if (keywordp x) (string-equal (symbol-name x) y) (call-next-method)))
  (:method ((x character) (y character)) (char= x y))
  (:method ((x timestamp) (y timestamp)) (timestamp= x y))
  ;;(:method ((x timestamp) (y integer)) (= (timestamp-to-universal x) y))
  ;;(:method ((x integer) (y timestamp)) (= (timestamp-to-universal y) x))
  ;;(:method ((x uuid:uuid) (y uuid:uuid)) (uuid:uuid-eql x y))
  (:method ((x array) (y array)) (equalp x y))
  (:method ((x node) (y node)) (equalp (id x) (id y)))
  (:method (x y) (equal x y)))

(defun unify (x y)
  "Destructively unify two expressions."
  (cond ((prolog-equal (var-deref x) (var-deref y)) t)
        ((var-p x) (set-binding x y))
        ((var-p y) (set-binding y x))
        ((and (consp x) (consp y))
         (and (unify (first x) (first y))
              (unify (rest x) (rest y))))
        (t nil)))

(defun set-binding (var value)
  "Set var's binding to value, after saving the variable
  in the trail.  Always returns t."
  (unless (eq var value)
    (vector-push-extend var *trail*)
    (setf (var-binding var) value))
  t)

(defun undo-bindings (old-trail)
  "Undo all bindings back to a given point in the trail."
  (loop until (= (fill-pointer *trail*) old-trail)
     do (setf (var-binding (vector-pop *trail*)) +unbound+)))

(defun prolog-predicate (lst)
  (first lst))

(defmethod clause-head ((list list))
  (first list))

(defun %clause-arity (functor clause)
  "CLAUSE's head arity, checked against FUNCTOR's; the first clause
sets it (design D6, GH #121)."
  (let ((n (relation-arity (clause-head clause)))
        (arity (functor-arity functor)))
    (cond ((null arity) (setf (functor-arity functor) n))
          ((/= n arity)
           (error 'prolog-error
                  :reason (format nil "clause ~S has arity ~D; functor ~A ~
has arity ~D" (clause-head clause) n (functor-name functor) arity))))
    n))

(defmethod prolog-compile ((functor functor))
  "FUNCTOR's clauses compiled afresh: none, the null function; else each
through %ADD-COMPILED-CLAUSE after one arity check over all of them, so
a mixed MAKE-FUNCTOR :CLAUSES list signals and leaves a registered
functor with no clauses (design D6, GH #121)."
  (let ((clauses (functor-clauses functor)))
    (setf (functor-clauses functor) nil
          (functor-arity functor) nil
          (functor-dispatcher functor) nil
          (functor-clause-set functor) (%make-clause-set))
    (prolog-compile-null functor)
    (when clauses
      (let ((arity (relation-arity (clause-head (first clauses)))))
        (dolist (clause clauses)
          (unless (= arity (relation-arity (clause-head clause)))
            (error 'prolog-error
                   :reason (format nil "clause ~S has arity ~D; functor ~
~A has arity ~D" (clause-head clause)
                                   (relation-arity (clause-head clause))
                                   (functor-name functor) arity)))))
      (dolist (clause clauses)
        (%add-compiled-clause functor clause)))))

(defun relation-arity (relation)
  "The number of arguments to a relation.
  Example: (relation-arity '(p a b c)) => 3"
  (length (args relation)))

(defun args (x) "The arguments of a relation" (rest x))

(defun make-parameters (arity)
  "Return the list (?arg1 ?arg2 ... ?arg-arity)"
  (loop for i from 1 to arity
        collect (new-interned-symbol '?arg i)))

(defun %registered-functor-p (symbol)
  "True when SYMBOL is a live functor -- a user clause (GET-FUNCTOR-FN)
or a global primitive (*PROLOG-GLOBAL-FUNCTORS*).  Both lookups are
read-only: no symbol is created or registered by asking (GH #322)."
  ;; GET-FUNCTOR-FN (compiled fn), not LOOKUP-FUNCTOR (struct): an
  ;; uncompiled registered functor falls through to the old rule.
  (or (get-functor-fn symbol)
      (nth-value 1 (gethash symbol *prolog-global-functors*))))

(defun %functor-name-string (symbol arity)
  "NAME/ARITY as a string, from SYMBOL's name (a string stands as is)
and ARITY in decimal -- independent of the printer's bindings (GH #342)."
  (concatenate 'string (string symbol) "/" (format nil "~D" arity)))

(defun make-functor-symbol (symbol arity &key define)
  "The NAME/ARITY functor symbol for SYMBOL.  DEFINE (true only from
the definition path -- <- via ADD-CLAUSE, and any other site minting
a symbol for a NEW functor) skips lookup and interns NAME straight
into *PACKAGE*, the rule those callers already depended on -- a
schema-package clause must not silently land on, or collide with, an
existing GRAPH-DB functor of the same name.  Otherwise resolved by
LOOKUP first: an already-registered functor in SYMBOL's own package,
then in GRAPH-DB -- so a goal list whose canonical heads span the
engine's package and a schema's resolves each in its home, and a head
inherited from COMMON-LISP (>, atom, write) still finds the engine's
functor.  A string SYMBOL never probes a package -- like DEFINE, it
interns exactly as before this rule existed.  NAME is spelled by
%FUNCTOR-NAME-STRING, never by the printer: a caller's *PRINT-CASE* or
*PRINT-BASE* used to mint claim/7 where CLAIM/7 was registered and every
goal was refused (GH #342).  NEW-INTERNED-SYMBOL (utilities.lisp) spells
its parts the same way, so every path spells the identical symbol
(GH #322)."
  (let ((name (%functor-name-string symbol arity)))
    (flet ((hit (pkg)
             (and pkg
                  (let ((s (find-symbol name pkg)))
                    (and s (%registered-functor-p s) s)))))
      (or (and (not define) (symbolp symbol)
               (or (hit (symbol-package symbol))
                   (hit (find-package :graph-db))))
          (intern name)))))

(defun make-= (x y) `(= ,x ,y))

(defun compile-call (predicate arity args cont)
  "Compile a call to a prolog predicate.  CONT, the code for the rest
of the body, is written once: twice, and every goal doubles the form
(GH #505)."
  (let* ((functor (make-functor-symbol predicate arity))
         (k (if (atom cont) cont (gensym "K"))))
    `(let ((func (or (get-functor-fn ',functor)
                     (gethash ',functor *prolog-global-functors*))))
       (%tick)                          ; account one inference / enforce bounds
       (if (functionp func)
           ;; The ports (GH #124): one special read where the old
           ;; *PROLOG-TRACE* check sat; the untraced call is as before.
           (let ((hook *prolog-port-hook*)
                 ,@(unless (atom cont) `((,k ,cont))))
             (if hook
                 (%ported-call hook ',functor func (list ,@args) ,k)
                 (funcall func ,@args ,k)))
           ;; Unknown predicate: stay noisy (a mistyped goal surfaces) but carry
           ;; an existence_error ball so catch/3 can recover from it.
           (error 'prolog-error
                  :reason (format nil "unknown Prolog functor ~A" ',functor)
                  :ball (existence-error-ball :procedure ',functor))))))

(defvar *access-paths*
  #+sbcl (make-hash-table :test 'eq :synchronized t)
  #+ccl (make-hash-table :test 'eq :shared t)
  #+lispworks (make-hash-table :test 'eq :single-thread nil)
  #+ecl (make-hash-table :test 'eq
                         #+graph-db-ecl-sync-hash :synchronized
                         #+graph-db-ecl-sync-hash t)
  "NAME/ARITY functor symbol -> a function of (BOUND ARGS GRAPH) naming
the access path the functor takes for a call whose arguments are bound
as BOUND says (explain design D3, GH #124).")

(defun register-access-path (functor-symbol function)
  "FUNCTION, of (BOUND ARGS GRAPH) returning a string, describes
FUNCTOR-SYMBOL's access path to EXPLAIN-GOALS: BOUND a list of
booleans, one per argument; ARGS the goal's arguments as written, a
variable's symbol where the walk has no value (GH #124)."
  (setf (gethash functor-symbol *access-paths*) function))

(defun %ported-call (hook functor func args cont)
  "FUNC applied to ARGS and a continuation, with HOOK's ports (tracer
design D1, GH #124): :CALL at the entry depth D, the callee's own goals
at D + 1, the continuation's goals back at D (siblings, not children),
:EXIT before and :REDO after CONT, :FAIL when FUNC returns; a non-local
exit (a cut, a budget error) fires the :FAIL it abandons on the way
out."
  (let ((d *prolog-port-depth*) (done nil))
    (funcall hook :call functor args d)
    (unwind-protect
         (let ((*prolog-port-depth* (1+ d)))
           (apply func
                  (append args
                          (list (lambda ()
                                  (let ((*prolog-port-depth* d))
                                    (funcall hook :exit functor args d)
                                    (funcall cont)
                                    (funcall hook :redo functor args d))))))
           (setf done t)
           (funcall hook :fail functor args d))
      (unless done
        (funcall hook :fail functor args d)))))

(defun call-with-prolog-ports (hook thunk)
  "THUNK with *PROLOG-PORT-HOOK* bound to HOOK and the depth at 0."
  (let ((*prolog-port-hook* hook) (*prolog-port-depth* 0))
    (funcall thunk)))

(defmacro with-prolog-ports ((lambda-list &body hook-body) &body body)
  "BODY with the port hook bound to (LAMBDA LAMBDA-LIST HOOK-BODY)."
  `(call-with-prolog-ports (lambda ,lambda-list ,@hook-body)
                           (lambda () ,@body)))

(defun prolog-compiler-macro (name)
  "Fetch the compiler macro for a Prolog predicate."
  ;; Note NAME is the raw name, not the name/arity.
  ;;
  ;; Goal heads are read in the caller's package, so a control word written in a
  ;; user package (e.g. GRAPH-DB/TEST::ONCE) is a *different* symbol from the
  ;; GRAPH-DB symbol the macro is defined on.  CL-inherited heads (=, and, or,
  ;; not, if) are the same symbol everywhere and hit directly; for the rest we
  ;; fall back to the same-named symbol interned in GRAPH-DB, by NAME.
  ;; Unrelated to MAKE-FUNCTOR-SYMBOL's routing, which since GH #322
  ;; looks up a registered functor in the head's OWN package before
  ;; falling back to GRAPH-DB -- a different question, asked by LOOKUP
  ;; rather than NAME alone.
  (flet ((canonical (sym)
           (let ((c (find-symbol (symbol-name sym) :graph-db)))
             (and c (not (eq c sym)) (get c 'prolog-compiler-macro)))))
    (typecase name
      (string (get (intern (string-upcase name) :graph-db) 'prolog-compiler-macro))
      (symbol (or (get name 'prolog-compiler-macro) (canonical name)))
      (otherwise nil))))

(defmacro def-prolog-compiler-macro (name arglist &body body)
  "Define a compiler macro for Prolog."
  `(setf (get ',name 'prolog-compiler-macro)
         #'(lambda ,arglist .,body)))

(defun binding-val (binding)
  (cdr binding))

(defun get-binding (var bindings)
  (assoc var bindings))

(defun variable-p (x)
  ;;(and (symbolp x) (not (eq x '??)) (equal (char (symbol-name x) 0) #\?)))
  (and (symbolp x) (equal (char (symbol-name x) 0) #\?)))

(defun compile-arg (arg bindings)
  "Generate code for an argument to a goal in the body."
  (cond ((eq arg '?) '(?))
        ((variable-p arg)
         (let ((binding (get-binding arg bindings)))
           (if (and (not (null binding))
                    (not (eq arg (binding-val binding))))
             (compile-arg (binding-val binding) bindings)
             arg)))
        ((not (find-if-anywhere #'variable-p arg)) `',arg)
        ((proper-listp arg)
         `(list .,(mapcar #'(lambda (a) (compile-arg a bindings))
                          arg)))
        (t `(cons ,(compile-arg (first arg) bindings)
                  ,(compile-arg (rest arg) bindings)))))

(defun has-variable-p (x)
  "Is there a variable anywhere in the expression x?"
  (find-if-anywhere #'variable-p x))

(defun maybe-add-undo-bindings (compiled-exps)
  "Undo any bindings that need undoing.
  If there are any, bind the trail before we start."
  (if (length=1 compiled-exps)
      compiled-exps
      `((let ((old-trail (fill-pointer *trail*)))
          ,(first compiled-exps)
          ,@(loop for exp in (rest compiled-exps)
                  collect '(undo-bindings old-trail)
                  collect exp)))))

(defmacro with-undo-bindings (&body body)
  (if (length=1 body)
      (first body)
      `(let ((old-trail (fill-pointer *trail*)))
         ,(first body)
         ,@(loop for exp in (rest body)
              collect '(undo-bindings old-trail)
              collect exp))))

(defun variables-in (exp)
  (unique-find-anywhere-if #'variable-p exp))

(defun unbound-var-p (exp)
  (and (var-p exp) (not (bound-p exp))))

(defun bind-unbound-vars (parameters exp)
  "If there are any variables in exp (besides the parameters)
  then bind them to new vars."
  (let ((exp-vars (remove '? (set-difference (variables-in exp)
                                             parameters))))
    (if exp-vars
        `(let ,(mapcar #'(lambda (var) `(,var (?)))
                       exp-vars)
           ,exp)
        exp)))

(defun make-anonymous (exp &optional (anon-vars (anonymous-variables-in exp)))
  "Replace variables that are only used once with ?."
  (cond ((consp exp)
         (reuse-cons (make-anonymous (first exp) anon-vars)
                     (make-anonymous (rest exp) anon-vars)
                     exp))
        ((member exp anon-vars) '?)
        (t exp)))

(defun anonymous-variables-in (tree)
  "Return a list of all variables that occur only once in tree."
  (values (anon-vars-in tree nil nil)))

(defun anon-vars-in (tree seen-once seen-more)
  "Walk the data structure TREE, returning a list of variabless
   seen once, and a list of variables seen more than once."
  (cond
    ((consp tree)
     (multiple-value-bind (new-seen-once new-seen-more)
         (anon-vars-in (first tree) seen-once seen-more)
       (anon-vars-in (rest tree) new-seen-once new-seen-more)))
    ((not (variable-p tree)) (values seen-once seen-more))
    ((member tree seen-once)
     (values (delete tree seen-once) (cons tree seen-more)))
    ((member tree seen-more)
     (values seen-once seen-more))
    (t (values (cons tree seen-once) seen-more))))

(defun compile-unify (x y bindings)
  "Return 2 values: code to test if x and y unify,
  and a new binding list."
  (cond
    ;; Unify constants and conses:                       ; Case
    ((not (or (has-variable-p x) (has-variable-p y)))    ; 1,2
     (values (prolog-equal x y) bindings))
    ((and (consp x) (consp y))                           ; 3
     (multiple-value-bind (code1 bindings1)
         (compile-unify (first x) (first y) bindings)
       (multiple-value-bind (code2 bindings2)
           (compile-unify (rest x) (rest y) bindings1)
         (values (compile-if code1 code2) bindings2))))
    ;; Here x or y is a variable.  Pick the right one:
    ((variable-p x) (compile-unify-variable x y bindings))
    (t              (compile-unify-variable y x bindings))))

(defun compile-if (pred then-part)
  "Compile a Lisp IF form. No else-part allowed."
  (case pred
    ((t) then-part)
    ((nil) nil)
    (otherwise `(if ,pred ,then-part))))

(defun extend-bindings (var val bindings)
  (cons (cons var val)
        (if (eq bindings +no-bindings+)
            nil
            bindings)))

(defun compile-unify-variable (x y bindings)
  "X is a variable, and Y may be."
  (let* ((xb (follow-binding x bindings))
         (x1 (if xb (cdr xb) x))
         (yb (if (variable-p y) (follow-binding y bindings)))
         (y1 (if yb (cdr yb) y)))
    (cond                                                  ; Case:
      ((or (eq x '?) (eq y '?)) (values t bindings))       ; 12
      ((not (and (prolog-equal x x1) (prolog-equal y y1))) ; deref
       (compile-unify x1 y1 bindings))
      ((eq x1 y1) (values t bindings))                     ; X = X, #482
      ((find-anywhere x1 y1) (values nil bindings))        ; 11
      ((consp y1)                                          ; 7,10
       (values `(unify ,x1 ,(compile-arg y1 bindings))
               (bind-variables-in y1 bindings)))
      ((not (null xb))
       ;; i.e. x is an ?arg variable
       (if (and (variable-p y1) (null yb))
           (values 't (extend-bindings y1 x1 bindings))    ; 4
           (values `(unify ,x1 ,(compile-arg y1 bindings))
                   (extend-bindings x1 y1 bindings))))     ; 5,6
      ((not (null yb))
       (compile-unify-variable y1 x1 bindings))
      (t (values 't (extend-bindings x1 y1 bindings))))))  ; 8,9

(defun self-bind (var bindings)
  "BINDINGS with VAR bound to itself, unless bound already.  An alias
is followed to the variable it stands for, which is the one the code
holds: bound by name alone, a later = on that variable compiles to
another alias and checks nothing (GH #508)."
  (let ((b (get-binding var bindings)))
    (cond ((null b) (extend-bindings var var bindings))
          ((eq (car b) (cdr b)) bindings)
          (t (dolist (v (variables-in (cdr b)) bindings)
               (setf bindings (self-bind v bindings)))))))

(defun bind-variables-in (exp bindings)
  "Bind all variables in exp to themselves, and add that to
  bindings (except for variables already bound; SELF-BIND)."
  (dolist (var (variables-in exp))
    (setf bindings (self-bind var bindings)))
  bindings)

(defun follow-binding (var bindings)
  "Get the ultimate binding of var according to bindings."
  (let ((b (get-binding var bindings)))
    (if (eq (car b) (cdr b))
        b
        (or (follow-binding (cdr b) bindings)
            b))))

(defun bind-new-variables (bindings goal)
  "Extend bindings to include any unbound variables in goal, and the
variables its aliased ones stand for (SELF-BIND)."
  (bind-variables-in goal bindings))

(defun self-cons (x) (cons x x))

(def-prolog-compiler-macro = (goal body cont bindings)
  "Compile a goal which is a call to =."
  (let ((args (args goal)))
    (if (/= (length args) 2)
        :pass ;; decline to handle this goal
        (multiple-value-bind (code1 bindings1)
            (compile-unify (first args) (second args) bindings)
          (compile-if
            code1
            (compile-body body cont bindings1))))))

(def-prolog-compiler-macro true (goal body cont bindings)
  (declare (ignore goal))
  (compile-body body cont bindings))

(def-prolog-compiler-macro fail (goal body cont bindings)
  (declare (ignore goal body cont bindings))
  nil)

(def-prolog-compiler-macro and (goal body cont bindings)
  (compile-body (append (args goal) body) cont bindings))

(def-prolog-compiler-macro or (goal body cont bindings)
  ;; The disjuncts share one continuation FN, so a binding made in a disjunct
  ;; must be visible to FN at RUNTIME -- compile-time aliasing (= optimizing a
  ;; fresh var to a no-op) would be lost across the shared continuation.  Seed
  ;; the or's fresh variables as self-bound so = compiles to a runtime UNIFY
  ;; (trail-backed) rather than a compile-time alias.
  (let* ((bindings (bind-new-variables bindings goal))
         (disjuncts (args goal)))
    (case (length disjuncts)
      (0 +fail+)
      (1 (compile-body (cons (first disjuncts) body) cont bindings))
      (t (let ((fn (prolog-gensym "F")))
           `(flet ((,fn () ,(compile-body body cont bindings)))
              .,(maybe-add-undo-bindings
                 (loop for g in disjuncts collect
                      (compile-body (list g) `#',fn bindings)))))))))

;;; ---------------------------------------------------------------------------
;;; Control-flow core (#45 Phase 0).
;;;
;;; not/\+, if (->), once and forall are compiled inline through COMPILE-BODY so
;;; they thread the continuation and compose with conjunction and cut, instead
;;; of routing through the runtime call/1 functors (which cannot see the
;;; compiler's continuations or cut barriers).  A sub-goal that is not statically
;;; compilable (a meta-call variable, e.g. (not ?G)) is declined with :PASS, so
;;; COMPILE-BODY falls back to the runtime functor and today's behavior is
;;; preserved for that case.
;;;
;;; Binding threading: the controlled goal and everything that depends on its
;;; bindings (Then, the tail of the body) are compiled in a SINGLE COMPILE-BODY
;;; walk, so = and other binders propagate to the continuation exactly as they
;;; do in an ordinary conjunction.  Pre-compiling the continuation separately
;;; would drop compile-time variable aliases (e.g. (if (= ?x 5) (foo ?x) ...)).
;;;
;;; Cut scoping: a fresh barrier BLOCK wraps the controlled goal so the commit
;;; (return-from BARRIER) discards its remaining choice points.  The controlled
;;; goal is compiled with *FUNCTOR* bound to the barrier, so a cut inside it is
;;; opaque (local to the construct).  The %COMMIT helper restores *FUNCTOR* to
;;; the enclosing clause while compiling Then/Else and the body tail, so a cut
;;; there still cuts the clause (returns from the real functor block, pruning
;;; sibling clauses) -- not merely the barrier.
;;; ---------------------------------------------------------------------------

(defun static-goal-p (goal)
  "True when GOAL is a goal COMPILE-BODY can expand inline: a compound whose
head is a non-variable symbol.  A bare variable (meta-call) is not static."
  (and (consp goal)
       (symbolp (first goal))
       (not (variable-p (first goal)))))

(defmacro with-negation-floor (() &body body)
  "BODY reads the tables it reaches as closed: *NEGATION-FLOOR* is the
table stack's depth here, and a tabled call inside that depends on a
table at or below it is refused (tabling design D4, GH #122)."
  `(let ((*negation-floor* (length *table-stack*)))
     ,@body))

(def-prolog-compiler-macro %unfloor (goal body cont bindings)
  "Internal: (%unfloor SAVED) compiles the remaining body with
*NEGATION-FLOOR* back to the Lisp variable SAVED, for a construct whose
continuation runs inside its test's extent (if with an else arm)."
  (destructuring-bind (saved) (args goal)
    `(let ((*negation-floor* ,saved))
       ,(compile-body body cont bindings))))

(def-prolog-compiler-macro %bind-literals (goal body cont bindings)
  "Internal: (%bind-literals ?L0 ... ?Ln) at the head of a cached query
form unifies each variable with the literal at its index in
*QUERY-LITERALS*, inline, then the body: no functor, so no tick (GH
#376, design D1)."
  (let ((vars (args goal)))
    (labels ((bind (vars i)
               (if (null vars)
                   (compile-body body cont
                                 (bind-variables-in (args goal) bindings))
                   `(when (unify ,(compile-arg (first vars) bindings)
                                 (svref *query-literals* ,i))
                      ,(bind (rest vars) (1+ i))))))
      (bind vars 0))))

(def-prolog-compiler-macro %commit (goal body cont bindings)
  "Internal control-macro helper -- not for use in user queries.
(%commit BARRIER OUTER) compiles the remaining body under OUTER's cut scope (so
a cut in a Then/Else or tail goal cuts the enclosing clause), then returns from
BARRIER, committing the preceding goal to its first solution."
  (destructuring-bind (barrier outer outer-flag) (args goal)
    `(progn
       ,(let ((*functor* outer) (*clause-cut-flag* outer-flag))
          (compile-body body cont bindings))
       (return-from ,barrier nil))))

(def-prolog-compiler-macro not (goal body cont bindings)
  "Negation as failure.  (not G) continues with the rest of the body exactly
when G has no solution; G is an opaque cut barrier and leaves no bindings (the
rest of the body does not depend on G's bindings)."
  (let ((args (args goal)))
    (if (or (/= 1 (length args)) (not (static-goal-p (first args))))
        :pass
        ;; FOUND and TRAIL are gensyms: nested nots (e.g. forall's expansion)
        ;; would otherwise capture a shared FOUND, and an inner continuation's
        ;; (setf found t) would hit the wrong binding.
        (let* ((barrier (prolog-gensym "NOT"))
               (found (prolog-gensym "FOUND"))
               (trail (prolog-gensym "TRAIL"))
               ;; rest compiled under the clause's *FUNCTOR* (cut after a not
               ;; cuts the clause); G compiled under the barrier (opaque).
               (rest-code (compile-body body cont bindings))
               (g-code (let ((*functor* barrier) (*clause-cut-flag* nil))
                         (compile-body (list (first args))
                                       `(lambda ()
                                          (setf ,found t)
                                          (return-from ,barrier))
                                       bindings))))
          `(let ((,trail (fill-pointer *trail*))
                 (,found nil))
             ;; G is read as closed (tabling design D4).
             (with-negation-floor () (block ,barrier ,g-code))
             (undo-bindings ,trail)
             (unless ,found ,rest-code))))))

(def-prolog-compiler-macro once (goal body cont bindings)
  "(once G): commit to G's first solution, then continue with the rest of the
body (which sees G's bindings).  G is an opaque cut barrier."
  (let ((args (args goal)))
    (if (or (/= 1 (length args)) (not (static-goal-p (first args))))
        :pass
        (let ((barrier (prolog-gensym "ONCE"))
              (outer *functor*)
              (outer-flag *clause-cut-flag*))
          `(block ,barrier
             ,(let ((*functor* barrier) (*clause-cut-flag* nil))
                (compile-body (list* (first args)
                                     (list '%commit barrier outer
                                           outer-flag)
                                     body)
                              cont bindings)))))))

(defun compile-if-else (test then else body cont bindings)
  "The code for (if TEST THEN ELSE) and BODY, the goals after it.  BODY
is compiled once, into a local function both arms continue into: twice,
and each such if doubles what follows it (GH #507).  The arms share it
as OR's disjuncts share theirs, so the if's variables are bound first
and a = in TEST or an arm unifies at run time, where BODY can see it."
  (let* ((barrier (prolog-gensym "IF"))
         (trail (prolog-gensym "TRAIL"))
         (floor (prolog-gensym "FLOOR"))
         (outer *functor*)
         (outer-flag *clause-cut-flag*)
         (tail (and body (prolog-gensym "F")))
         (k (if tail `#',tail cont))
         (bindings (if tail
                       (bind-new-variables bindings (list test then else))
                       bindings))
         (code
           `(let ((,trail (fill-pointer *trail*))
                  (,floor *negation-floor*))
              ;; BLOCK yields NIL when Test succeeded (return-from in
              ;; %commit), or :TEST-FAILED when it fell through -- the
              ;; latter is the only case in which Else runs.  With an
              ;; else arm Test is read as closed (tabling design D4):
              ;; the floor covers Test and %unfloor lifts it for Then
              ;; and, through Then, for BODY.
              (if (with-negation-floor ()
                    (block ,barrier
                      ,(let ((*functor* barrier) (*clause-cut-flag* nil))
                         (compile-body
                          (list test
                                (list '%commit barrier outer outer-flag)
                                (list '%unfloor floor)
                                then)
                          k bindings))
                      :test-failed))
                  (progn
                    (undo-bindings ,trail)
                    ,(compile-body (list else) k bindings))))))
    (if tail
        ;; BODY compiles here, under the clause's own cut scope.
        `(flet ((,tail () ,(compile-body body cont bindings)))
           ,code)
        code)))

(def-prolog-compiler-macro if (goal body cont bindings)
  "(if Test Then) and (if Test Then Else): ISO soft cut.  Commit to the first
solution of Test; if Test has a solution run Then (seeing Test's bindings),
otherwise run Else (or fail, for the two-argument form).  Test is an opaque cut
barrier; a cut in Then or Else cuts the enclosing clause."
  (let* ((args (args goal))
         (n (length args)))
    (if (or (not (<= 2 n 3)) (notevery #'static-goal-p args))
        :pass
        (destructuring-bind (test then &optional else) args
          (if (= n 3)
              (compile-if-else test then else body cont bindings)
              ;; The Test->commit->Then->tail path is one walk so Test's
              ;; bindings thread into Then.  %commit returns from BARRIER
              ;; after the first Test solution; if Test never succeeds
              ;; the block falls through.
              (let ((barrier (prolog-gensym "IF"))
                    (outer *functor*)
                    (outer-flag *clause-cut-flag*))
                `(block ,barrier
                   ,(let ((*functor* barrier) (*clause-cut-flag* nil))
                      (compile-body
                       (list* test (list '%commit barrier outer outer-flag)
                              then body)
                       cont bindings)))))))))

;;; aggregate-all/3 (GH #123, aggregation design D1).  The validator and
;;; the result function serve the compiler macro and the runtime functor.

(defun %aggregate-spec (spec)
  "SPEC's kind and template: (values KIND TEMPLATE) with KIND one of
:COUNT :SUM :MIN :MAX :BAG :SET :MIN-W :MAX-W and TEMPLATE the term
collected per solution (T for count, (E W) for the witness forms).
Words match by name from any package.  Anything else signals
PROLOG-ERROR with a domain-error ball."
  (let* ((head (if (consp spec) (first spec) spec))
         (name (and (symbolp head) (not (var-p head)) (symbol-name head)))
         (n (if (consp spec) (length (rest spec)) 0)))
    (flet ((word-p (w) (and name (string= name w))))
      (cond ((and (word-p "COUNT") (= n 0)) (values :count t))
            ((and (= n 1) (word-p "SUM")) (values :sum (second spec)))
            ((and (= n 1) (word-p "MIN")) (values :min (second spec)))
            ((and (= n 1) (word-p "MAX")) (values :max (second spec)))
            ((and (= n 1) (word-p "BAG")) (values :bag (second spec)))
            ((and (= n 1) (word-p "SET")) (values :set (second spec)))
            ((and (= n 2) (word-p "MIN"))
             (values :min-w (list (second spec) (third spec))))
            ((and (= n 2) (word-p "MAX"))
             (values :max-w (list (second spec) (third spec))))
            (t (error 'prolog-error
                      :reason (format nil "unknown aggregate spec ~S; one ~
of count, (sum e), (min e), (max e), (bag t), (set t), (min e w), (max e w)"
                                      spec)
                      :ball (iso-ball (list :domain-error :aggregate-spec
                                            spec))))))))

(defun %aggregate-number (x)
  "X dereferenced as a number, else PROLOG-ERROR with a type-error ball."
  (let ((x (var-deref x)))
    (if (numberp x)
        x
        (error 'prolog-error
               :reason (format nil "aggregate over a non-number ~S" x)
               :ball (type-error-ball :number x)))))

(defun %aggregate-result (kind items)
  "The aggregate of KIND over ITEMS, the collected templates in solution
order: (values RESULT OK), OK nil when min or max has nothing to pick."
  (flet ((extreme (less key)
           ;; Every item checked first: REDUCE over one item never
           ;; calls the key (the review's finding 3).
           (mapc key items)
           (if items
               (values (reduce (lambda (a b)
                                 (if (funcall less (funcall key b)
                                              (funcall key a))
                                     b
                                     a))
                               items)
                       t)
               (values nil nil))))
    (ecase kind
      (:count (values (length items) t))
      (:sum (values (reduce #'+ items :key #'%aggregate-number) t))
      (:min (extreme #'< #'%aggregate-number))
      (:max (extreme #'> #'%aggregate-number))
      (:bag (values items t))
      (:set (values (%sort-unique items) t))
      (:min-w (extreme #'< (lambda (i) (%aggregate-number (first i)))))
      (:max-w (extreme #'> (lambda (i) (%aggregate-number (first i))))))))

(def-prolog-compiler-macro aggregate-all (goal body cont bindings)
  "(aggregate-all SPEC GOAL RESULT) with GOAL static: GOAL under an
opaque barrier and the negation floor, every solution collected through
an internal %AGGREGATE-STEP goal compiled inside GOAL's walk (so a
compile-time alias reaches the template), bindings undone, the result
unified with RESULT, then the body.  A non-static GOAL passes to the
runtime functor (design D1)."
  (let ((args (args goal)))
    ;; A variable SPEC is the runtime functor's to validate.
    (if (or (/= 3 (length args))
            (variable-p (first args))
            (not (static-goal-p (second args))))
        :pass
        (destructuring-bind (spec inner result) args
          (multiple-value-bind (kind template) (%aggregate-spec spec)
            (let* ((barrier (prolog-gensym "AGG"))
                   (acc (prolog-gensym "ACC"))
                   (trail (prolog-gensym "TRAIL"))
                   (value (prolog-gensym "VALUE"))
                   (ok (prolog-gensym "OK"))
                   ;; The body sees RESULT's variables as bound, else a
                   ;; later = on them compiles to a no-op alias (the
                   ;; review's finding 1).
                   (rest-code (compile-body body cont
                                           (bind-variables-in result bindings)))
                   (g-code (let ((*functor* barrier) (*clause-cut-flag* nil))
                             (compile-body
                              (list inner
                                    (list '%aggregate-step acc kind template))
                              cont bindings))))
              `(let ((,trail (fill-pointer *trail*))
                     (,acc ,(if (eq kind :count) '(list 0) nil)))
                 (with-negation-floor () (block ,barrier ,g-code))
                 (undo-bindings ,trail)
                 (multiple-value-bind (,value ,ok)
                     ,(if (eq kind :count)
                          `(values (car ,acc) t)
                          `(%aggregate-result ,kind (nreverse ,acc)))
                   (when ,ok
                     (when (unify ,(compile-arg result bindings) ,value)
                       ,rest-code)
                     (undo-bindings ,trail))))))))))

(def-prolog-compiler-macro %aggregate-step (goal body cont bindings)
  "Internal: (%aggregate-step ACC KIND TEMPLATE) at the end of an
aggregate's goal counts a solution into the Lisp variable ACC or pushes
the template's snapshot, and returns NIL so the goal backtracks.
Compiled inside the goal's walk, hence BINDINGS (design D1)."
  (declare (ignore body cont))
  (destructuring-bind (acc kind template) (args goal)
    (if (eq kind :count)
        `(progn (incf (car ,acc)) nil)
        `(progn (push (deref-exp ,(compile-arg template bindings)) ,acc)
                nil))))

(def-prolog-compiler-macro forall (goal body cont bindings)
  "(forall Cond Action): succeed (continuing the body) iff Action succeeds for
every solution of Cond.  Compiled as (not (and Cond (not Action))), which reuses
the not/and macros' binding threading and cut scoping; forall leaves no bindings
and Cond/Action form an opaque barrier."
  (let ((args (args goal)))
    (if (or (/= 2 (length args)) (notevery #'static-goal-p args))
        :pass
        (destructuring-bind (cond action) args
          (compile-body
           (cons (list 'not (list 'and cond (list 'not action))) body)
           cont bindings)))))

(def-prolog-compiler-macro call (goal body cont bindings)
  "(call Goal Extra...): meta-call.  When Goal is a static goal template the
extra arguments are appended to it (compiled call/N) and the result is compiled
inline, composing with cut and the control constructs.  When Goal is a variable
(dynamic meta-call) it is solved at run time by %SOLVE-CALL."
  (let* ((cargs (args goal))
         (g (first cargs))
         (extra (rest cargs)))
    (cond
      ((null cargs) :pass)
      ;; (call (pred a b) x y) => compile (pred a b x y) directly.
      ((static-goal-p g)
       (compile-body (cons (append g extra) body) cont bindings))
      ;; Dynamic: resolve Goal at run time, appending the (compiled) extra args.
      (t
       (let ((k (if (null body)
                    cont
                    `(lambda ()
                       ,(compile-body body cont
                                      (bind-new-variables bindings goal))))))
         `(%solve-call ,(compile-arg g bindings)
                       (list ,@(mapcar (lambda (e) (compile-arg e bindings)) extra))
                       ,k))))))

(defmethod clause-body ((list list))
  (rest list))

(defvar *clause-body-rewriters* '()
  "Functions (GOALS) -> GOALS applied in list order -- PUSHNEW puts the
most recently registered first -- to a clause body before it compiles.
A rewriter returns an equivalent body: the same solutions in the same
order, except where the rewriter's own documentation says otherwise
(#392: order, and one shape that answered nothing before).
Subsystems register (rules/facts.lisp, #451); core registers none.")

(defun %rewrite-clause-body (goals)
  "GOALS through every registered rewriter, in list order."
  (reduce (lambda (goals f) (funcall f goals))
          *clause-body-rewriters* :initial-value goals))

(defun compile-clause (parms clause cont &key cut-flag)
  "Transform away the head, and compile the resulting body.  CUT-FLAG,
when given, is the symbol a cut in this clause sets before it returns
from the clause block (design D3, GH #121); the top-level query
builders pass none."
  (let ((body
         (bind-unbound-vars
          parms
          (let ((*clause-cut-flag* cut-flag))
            (compile-body
             (nconc
              (mapcar #'make-= parms (args (clause-head clause)))
              (%rewrite-clause-body (clause-body clause)))
             cont
             (mapcar #'self-cons parms))))))
    (when *prolog-trace*
      (format t "TRACE: ~A BODY:~% ~A~%" (clause-head clause) body))
    body))

(defun add-clause (clause)
  "add a user-defined functor.  :DEFINE T -- a clause always interns
in *PACKAGE*, never the lookup-first read path (GH #322)."
  (let* ((functor-name (first (clause-head clause))))
    (when *prolog-trace* (format t "TRACE:  Adding clause ~A~%" clause))
    (assert (and (atom functor-name) (not (variable-p functor-name))))
    (let* ((arity (relation-arity (clause-head clause)))
           (functor (make-functor-symbol functor-name arity
                                         :define t)))
      (if (gethash functor *prolog-global-functors*)
          (error 'prolog-error
                 :reason
                 (format nil "Cannot override default functor ~A." functor))
          (let ((f (lookup-functor functor)))
            (if (functor-p f)
                (add-functor-clause f clause)
                (make-functor :name functor :clauses (list clause))))))))

;(defun deref-copy (exp)
;  (sublis (mapcar #'(lambda (var) (cons (var-deref var) (?)))
;                 (unique-find-anywhere-if #'var-p exp))
;         exp))

(defun deref-copy (exp)
  "EXP with every unbound variable replaced by a fresh one, the same
fresh variable per occurrence, and bound variables followed.  (Before
GH #122 the walk discarded its dereference and copied a bound variable
as a fresh unbound one; its one caller pre-dereferenced.)"
  (let ((var-alist nil))
    (labels ((walk (exp)
               (var-deref exp)
               (cond ((consp exp)
                      (reuse-cons (walk (first exp))
                                  (walk (rest exp))
                                  exp))
                     ((var-p exp)
                      (let ((entry (assoc exp var-alist)))
                        (if (not (null entry))
                            (cdr entry)
                            (let ((var-copy (?)))
                              (push (cons exp var-copy) var-alist)
                              var-copy))))
                     (t exp))))
      (walk exp))))

(defun deref-exp (exp)
  "Build something equivalent to EXP with variables dereferenced."
  (if (atom (var-deref exp))
      exp
      (reuse-cons
        (deref-exp (first exp))
        (deref-exp (rest exp))
        exp)))

(defun deref-equal (x y)
  (or (prolog-equal (var-deref x) (var-deref y))
      (and (consp x)
           (consp y)
           (deref-equal (first x) (first y))
           (deref-equal (rest x) (rest y)))))

(defmethod prolog-compile-null ((functor functor))
  (%install-functor-fn functor))

(defun %null-functor-fn (&rest args)
  "The FN of a functor with no clauses: every call fails."
  (declare (ignore args))
  nil)

(defun %install-functor-fn (functor)
  "FUNCTOR's FN from its state: the tabled entry when TABLED (built once,
kept in ENTRY), else the dispatcher when one exists, else the null
function.  Every site that sets FN goes through here (GH #122, D1)."
  (setf (functor-fn functor)
        (cond ((functor-tabled functor)
               (or (functor-entry functor)
                   (setf (functor-entry functor)
                         (%make-tabled-entry functor))))
              ((functor-dispatcher functor))
              (t #'%null-functor-fn))))

(defun %compile-clause-fn (functor clause)
  "CLAUSE as its own closure of (CELL ARG1 .. ARGN CONT) (design D1,
GH #121).  CELL is the dispatcher's cut cell, a cons whose car a cut
in this clause sets, or NIL when the dispatcher will not look (its
last candidate); the body is the closure's last form, so a clause
whose last goal calls a functor keeps that call in tail position.
*FUNCTOR* is the clause's block while it compiles, so the cut returns
from it."
  (let* ((parameters (make-parameters (functor-arity functor)))
         (block-name (gensym "CLAUSE"))
         (cell (gensym "CELL"))
         (body (let ((*functor* block-name))
                 (compile-clause parameters clause 'cont :cut-flag cell)))
         (func `(lambda (,cell ,@parameters cont)
                  (block ,block-name ,body))))
    (when *prolog-trace*
      (format t "TRACE: clause ~A of ~A~%" func (functor-name functor)))
    (incf *clause-compile-count*)
    (eval func)))

(defun %clause-index-key (x)
  "X's first-argument index key (design D4): (VALUES KEY ALL-P).  ALL-P
means every clause is a candidate: an unbound variable, a non-string
array (EQUALP can equal a string) or a float RATIONAL refuses.  A KEY
of :OPAQUE reaches only the variable-headed clauses.  The keys are a
superset of PROLOG-EQUAL: 1 and 1.0 share one, a string and a keyword
share one case-insensitively."
  (let ((v x))
    (var-deref v)
    (cond ((var-p v) (values nil t))
          ((stringp v) (values (cons :text (string-upcase v)) nil))
          ((keywordp v) (values (cons :text (string-upcase (symbol-name v)))
                                nil))
          ((symbolp v) (values v nil))
          ((numberp v) (handler-case (values (cons :number (rational v)) nil)
                         (error () (values nil t))))
          ((characterp v) (values v nil))
          ((consp v) (values :cons nil))
          ((arrayp v) (values nil t))
          (t (values :opaque nil)))))

(defun %head-index-key (arg)
  "(VALUES KEY VAR-P) for a clause head's first argument: VAR-P when a
call of any key may reach the clause."
  (if (or (eq arg '?) (variable-p arg))
      (values nil t)
      (multiple-value-bind (key all-p) (%clause-index-key arg)
        (if (or all-p (eq key :opaque))
            (values nil t)
            (values key nil)))))

(defun %extend-clause-set (old clause fn)
  "OLD with CLAUSE's closure FN appended, as a fresh CLAUSE-SET (design
D4, D5): the closures vector copied and extended, the index table
copied with one bucket (or VARS) replaced by a fresh vector one longer,
every other bucket shared, since a published vector is never written.
No head but CLAUSE's is keyed again."
  (let* ((old-fns (clause-set-fns old))
         (pos (length old-fns))
         (fns (make-array (1+ pos)))
         (old-index (clause-set-index old))
         (index (make-hash-table :test 'equal
                                 :size (max 16 (* 2 (hash-table-count
                                                     old-index)))))
         (head-args (args (clause-head clause)))
         (vars (clause-set-vars old)))
    (replace fns old-fns)
    (setf (svref fns pos) fn)
    (maphash (lambda (key bucket) (setf (gethash key index) bucket))
             old-index)
    (flet ((extended (vector)
             (let ((new (make-array (1+ (length vector)))))
               (replace new vector)
               (setf (svref new (length vector)) pos)
               new)))
      (multiple-value-bind (key var-p)
          (if (null head-args)
              (values nil t)
              (%head-index-key (first head-args)))
        (if var-p
            (setf vars (extended vars))
            (setf (gethash key index)
                  (extended (or (gethash key old-index) #()))))))
    (%make-clause-set :fns fns :index index :vars vars)))

(defun %candidates (set first-arg first-arg-p)
  "(VALUES BUCKET ALL-P) for a call of SET with FIRST-ARG (design D4):
ALL-P means every clause, in order; else the candidates are BUCKET
merged with the set's VARS by position.  No FIRST-ARG (arity 0), the
index off, or a value no key covers: every clause."
  (if (or (not first-arg-p) (not *clause-indexing*))
      (values nil t)
      (multiple-value-bind (key all-p) (%clause-index-key first-arg)
        (cond (all-p (values nil t))
              ((eq key :opaque) (values #() nil))
              (t (values (or (gethash key (clause-set-index set)) #())
                         nil))))))

(defun %make-dispatcher (functor arity)
  "FUNCTOR's function, built once over ARITY (design D2): the current
clause set's candidates in order, bindings undone between them, no
further candidate after one that cut.  The walk is inline and the last
candidate is tail-called with no cut cell, so a Prolog call level
costs this frame and the clause closure's, and a clause whose last
goal recurses runs in constant stack as the old single function did
(GH #121)."
  (let ((parameters (make-parameters arity)))
    (funcall
     (eval
      `(lambda (functor)
         (lambda (,@parameters cont)
          (block dispatch
           (let* ((set (functor-clause-set functor))
                  (fns (clause-set-fns set))
                  (old-trail (fill-pointer *trail*)))
             (multiple-value-bind (bucket all-p)
                 (%candidates set ,@(if (plusp arity)
                                        (list (first parameters) t)
                                        (list nil nil)))
               (let* ((vars (clause-set-vars set))
                      (ni (if all-p (length fns) (length bucket)))
                      (nj (if all-p 0 (length vars)))
                      (n (+ ni nj))
                      (i 0) (j 0))
                 (declare (fixnum ni nj n i j))
                 ;; NEXT: the next candidate position, all of them in
                 ;; order when ALL-P, else BUCKET merged with VARS.
                 (flet ((next ()
                          (cond (all-p (prog1 i (incf i)))
                                ((and (< i ni)
                                      (or (>= j nj)
                                          (< (svref bucket i)
                                             (svref vars j))))
                                 (prog1 (svref bucket i) (incf i)))
                                (t (prog1 (svref vars j) (incf j))))))
                   (declare (inline next))
                   (cond
                     ((zerop n) nil)
                     ((= n 1)
                      (let ((pos (next)))
                        (let ((hook *prolog-port-hook*))
                        (when hook
                          (funcall hook :clause (functor-name functor)
                                   (list pos (length fns))
                                   *prolog-port-depth*)))
                        (funcall (svref fns pos) nil ,@parameters cont)))
                     (t
                      (let ((cell (list nil)))
                        (dotimes (k (1- n))
                          (unless (zerop k) (undo-bindings old-trail))
                          (let ((pos (next)))
                            (let ((hook *prolog-port-hook*))
                            (when hook
                              (funcall hook :clause (functor-name functor)
                                       (list pos (length fns))
                                   *prolog-port-depth*)))
                            (funcall (svref fns pos) cell ,@parameters cont))
                          (when (car cell)
                            (return-from dispatch nil)))
                        (undo-bindings old-trail)
                        (let ((pos (next)))
                          (let ((hook *prolog-port-hook*))
                          (when hook
                            (funcall hook :clause (functor-name functor)
                                     (list pos (length fns))
                                   *prolog-port-depth*)))
                          (funcall (svref fns pos) nil
                                   ,@parameters cont)))))))))))))
     functor)))

(defun %add-compiled-clause (functor clause)
  "Under FUNCTOR's lock: CLAUSE compiled, appended, a new clause set
published in one slot write, and FN reinstalled through
%INSTALL-FUNCTOR-FN (design D2, D5)."
  (%clause-arity functor clause)
  (let ((fn (%compile-clause-fn functor clause)))
    (setf (functor-clauses functor)
          (nconc (functor-clauses functor) (list clause)))
    (setf (functor-clause-set functor)
          (%extend-clause-set (functor-clause-set functor) clause fn))
    (unless (functor-dispatcher functor)
      (setf (functor-dispatcher functor)
            (%make-dispatcher functor (functor-arity functor))))
    ;; Every assert reinstalls FN: a SET-FUNCTOR-FN stand-in answers
    ;; only until the next assert (clause indexing design D2).
    (%install-functor-fn functor)
    ;; The compiled query cache keys on this (GH #376, design D3).  A
    ;; lost increment under a race only keeps a stale entry warm.
    (incf *functor-generation*)
    functor))

(defun compile-body (body cont bindings)
  "Compile the body of a clause."
  (when *prolog-trace*
    (format t "TRACE: compile-body (~A ~A ~A)~%" body cont bindings))
  (cond
    ((null body)
     `(funcall ,cont))
    ((or (eq (first body) '!) (eq (first body) 'cut)
         (equalp (first body) "cut"))
     `(progn ,(compile-body (rest body) cont bindings)
             ,@(when *clause-cut-flag*
                 `((when ,*clause-cut-flag* (setf (car ,*clause-cut-flag*) t))))
             (return-from ,(or *functor* :prolog-select) nil)))
    (t
     (when *prolog-trace*
       (format t "TRACE: GOAL: ~A~%" (first body)))
     (let* ((goal (first body))
            (macro (prolog-compiler-macro (prolog-predicate goal)))
            (macro-val (if macro
                           (funcall macro goal (rest body) cont bindings))))
       (if (and macro (not (eq macro-val :pass)))
           macro-val
           (compile-call
            (prolog-predicate goal) (relation-arity goal)
            (mapcar #'(lambda (arg)
                        (compile-arg arg bindings))
                    (args goal))
            (if (null (rest body))
                cont
                `#'(lambda ()
                     ,(compile-body
                       (rest body) cont
                       (bind-new-variables bindings goal))))))))))

(defun replace-?-vars (exp)
  "Replace any ? within exp with a var of the form ?123."
  (cond ((eq exp '?) (intern (symbol-name (gensym "?"))))
        ((atom exp) exp)
        (t (reuse-cons (replace-?-vars (first exp))
                       (replace-?-vars (rest exp))
                       exp))))

(defmacro <- (&rest clause)
  "Add a user-defined functor, or add clauses to an existing functor."
  `(let ((*functor* nil)) (add-clause ',(make-anonymous clause))))

(defun prolog-ignore (&rest args)
  (declare (ignore args))
  nil)

(defmacro ?- (&rest goals)
  "Execute an interactive prolog query."
  (let* ((goals (replace-?-vars goals))
         (vars (delete '? (variables-in goals)))
         (top-level-query (prolog-gensym "PROVE"))
         ;; New functor per invocation (GH #322): DEFINE T so this
         ;; never resolves onto an existing functor of the same name.
         (*functor* (make-functor-symbol top-level-query 0
                                         :define t)))
    `(let* ((*trail* (make-array 200 :fill-pointer 0 :adjustable t))
            (*var-counter* 0)
            (*functor* ',*functor*)
            ;; Tabling: fresh tables per query (GH #122, D6).
            (*tables* (make-hash-table :test 'equal))
            (*table-stack* nil)
            (*round* 0)
            (*answers-added* 0)
            (*negation-floor* 0)
            (*table-serial* 0)
            (functor (make-functor :name *functor* :clauses nil)))
       (unwind-protect
            (catch 'top-level-prove
              (let ((func #'(lambda (cont)
                              (handler-case
                                  (block ,*functor*
                                    .,(maybe-add-undo-bindings
                                       (mapcar
                                        #'(lambda (clause)
                                            (compile-clause nil clause 'cont))
                                        `(((,top-level-query)
                                           ,@goals
                                           (show-prolog-vars
                                            ,(mapcar #'symbol-name vars)
                                            ,vars))))))
                                (undefined-function (condition)
                                  (error 'prolog-error :reason condition))))))
                (set-functor-fn *functor* func)
                (funcall func #'prolog-ignore)
                (format t "~&No.~%")))
         (progn
           (delete-functor functor)
           ;; the gensym itself, not a variable of the expansion (GH #627)
           (release-prolog-symbol ',top-level-query)))
       (values))))

#|
(defmacro select (vars &rest goals)
  "Select specific variables as a list of lists using the following form:
 (select (?x ?y) (is-a ?x ?y)) could return ((Joe Human) (Spot Dog)) and
 (select ((:entity ?x) (:species ?y)) could return
 (((:entity Joe) (:species Human))
  ((:entity Spot) (:species Dog)))"
  (let* ((goals (replace-?-vars goals)))
    `(let* ((top-level-query (prolog-gensym "PROVE"))
            (*functor* (make-functor-symbol top-level-query 0
                                            :define t))
            (*trail* (make-array 200 :fill-pointer 0 :adjustable t))
            (*var-counter* 0)
            (*select-list* nil)
            (functor (make-functor :name *functor* :clauses nil)))
       (unwind-protect
            (let ((func
                   #'(lambda (cont)
                       (handler-case
                           (block ,*functor*
                             .,(maybe-add-undo-bindings
                                (mapcar #'(lambda (clause)
                                            (compile-clause nil clause 'cont))
                                        `(((top-level-query)
                                           ,@goals
                                           (select
                                            ,(mapcar
                                              #'(lambda (var)
                                                  (typecase var
                                                    (symbol (symbol-name var))
                                                    (list (first var))))
                                              vars) ,vars))))))
                         (undefined-function (condition)
                           (error 'prolog-error :reason condition))))))
              (set-functor-fn *functor* func)
              (funcall func #'prolog-ignore))
         (delete-functor functor))
       (nreverse *select-list*))))
|#

(defvar *select-limit* nil)
(defvar *select-skip* nil)
(defvar *select-current-count* 0)
(defvar *select-current-skip* 0)
(defvar *prolog-block-name* nil)
(defvar *select-flat* nil)
(defvar *seen-table* nil)
(defvar *select-count-only* nil
  "When true (SELECT :COUNT t / SELECT-COUNT), the query counts solutions
without projecting or consing their bindings.")

(defvar *query-params* nil
  "Alist of (KEY . VALUE) parameter bindings for the current query, read by the
PARAM/2 functor.  Bound by DEF-QUERY (and bindable around any SELECT) to inject
runtime values into a query without an arbitrary-eval functor.")

(defvar *select-callback* nil
  "When set (SELECT :CALLBACK), each result row is passed to this function as it
is produced -- streaming -- instead of being consed into *SELECT-LIST*.  SELECT
then returns the number of rows streamed.  Honors :LIMIT and :SKIP.")

(defun %count-tick (cont)
  "Account one solution under the active :SKIP/:LIMIT window without consing any
bindings, then continue (or stop once :LIMIT is reached).  The :COUNT-mode
counterpart of the SELECT/2 collector; the running total is *SELECT-CURRENT-COUNT*."
  (when (or (null *select-limit*) (< *select-current-count* *select-limit*))
    (when (and *select-skip* (<= *select-current-skip* *select-skip*))
      (incf *select-current-skip*))
    (when (or (null *select-skip*) (> *select-current-skip* *select-skip*))
      (incf *select-current-count*)))
  (if (or (null *select-limit*) (< *select-current-count* *select-limit*))
      (funcall cont)
      (throw :prolog-limit-reached nil)))

;;; ---------------------------------------------------------------------------
;;; Query resource bounds (#45 Phase 0.4 / Phase 1).
;;;
;;; Opt-in safety for untrusted or possibly-runaway queries (the #44 web surface
;;; is the motivating case): bound a query by a maximum number of inferences and
;;; a wall-clock deadline, so a non-terminating or cyclic-recursive query fails
;;; with a catchable PROLOG-RESOURCE-ERROR instead of looping forever or crashing
;;; the Lisp control stack.  Both default to nil (unlimited), so trusted queries
;;; keep their current behavior; per-query :MAX-INFERENCES / :TIMEOUT options (or
;;; the *DEFAULT-* globals) turn them on.
;;; ---------------------------------------------------------------------------

(defvar *inference-budget* nil
  "Maximum number of inferences (compiled goal calls / meta-call steps) allowed
for the current query, or nil for unlimited.")
(defvar *inference-count* 0
  "Inferences accounted so far in the current query.")
(defvar *query-deadline* nil
  "INTERNAL-REAL-TIME after which the current query aborts, or nil for none.")
(defvar *default-inference-budget* nil
  "Inference budget applied to queries that don't specify :MAX-INFERENCES.")
(defvar *default-query-timeout* nil
  "Default query timeout in seconds for queries that don't specify :TIMEOUT.")
(defvar *allow-cost-unbounded* nil
  "True while a query whose :ALLOW-COST-UNBOUNDED option was set is running.
Read it in a functor that is unbounded per GOAL rather than per functor --
cheap with an argument bound to an indexed value, unbounded with nothing
bound -- so its own run-time refusal honours the same escape hatch
DECLARE-FUNCTOR-COST-UNBOUNDED's static one does (GH #334).")

(defun %deadline (seconds)
  "Translate a timeout in SECONDS into an INTERNAL-REAL-TIME deadline (or nil)."
  (when seconds
    (+ (get-internal-real-time)
       (round (* seconds internal-time-units-per-second)))))

(defun %query-stopped (control)
  "Signal the PROLOG-RESOURCE-ERROR of a stop requested through CONTROL
(GH #519).  Out of line: %TICK is inlined into every clause."
  (error 'prolog-resource-error
         :reason (format nil "query stopped~@[: ~A~]"
                         (let ((why (query-control-stop control)))
                           (and (not (eq why t)) why)))
         :ball (resource-error-ball :stopped)))

(defun query-stopped-p (condition)
  "True when CONDITION is the PROLOG-RESOURCE-ERROR of a requested stop
(REQUEST-QUERY-STOP), not of a budget or a deadline (GH #519)."
  (and (typep condition 'prolog-resource-error)
       (equal (second (prolog-error-ball condition))
              '(:resource-error :stopped))))

#+ecl
(defvar *stack-guard-p* nil
  "True inside CALL-EXTENDING-STACKS (GH #495).")

#+ecl
(defvar *stack-outgrown* nil
  "True once this query has outgrown the frame stack.  %TICK then
throws to CALL-EXTENDING-STACKS, which ends the query (GH #495).")

(declaim (inline %tick))
(defun %tick ()
  "Account one inference and abort the query (PROLOG-RESOURCE-ERROR) if a
resource bound is exceeded or its control's stop was requested.  With no
bound and no control, a no-op."
  #+ecl (when *stack-outgrown* (throw '%stack-outgrown nil))
  (let ((control *query-control*))
    (when control
      (setf (query-control-inferences control)
            (logand most-positive-fixnum
                    (1+ (query-control-inferences control))))
      (when (query-control-stop control)
        (%query-stopped control))))
  (when *inference-budget*
    (when (> (incf *inference-count*) *inference-budget*)
      (error 'prolog-resource-error
             :reason (format nil "inference budget exceeded (~D)" *inference-budget*)
             :ball (resource-error-ball :inferences))))
  (when (and *query-deadline* (>= (get-internal-real-time) *query-deadline*))
    (error 'prolog-resource-error :reason "query timeout exceeded"
           :ball (resource-error-ball :time))))

;;; ---------------------------------------------------------------------------
;;; Effect partitioning (#45 Phase 1).
;;;
;;; Goals are partitioned into pure logic + graph READS (always permitted -- a
;;; query is for reading) and a few SIDE-EFFECTING functors, each tagged with an
;;; effect: :write (mutates the graph -- retract), :eval (evaluates arbitrary
;;; Lisp -- lisp/lispp/is/trigger), :io (stream input/output -- read/write/nl).
;;; A side-effecting functor calls REQUIRE-EFFECT at entry; if its effect is not
;;; permitted by the current policy it signals a catchable
;;; PROLOG-PERMISSION-ERROR before performing the effect.
;;;
;;; *ALLOWED-EFFECTS* is T (everything -- the default, so trusted queries are
;;; unchanged) or a list of permitted effect tags; (:effects ...) on SELECT sets
;;; it per query.  An untrusted surface (e.g. the #44 web layer) runs read-only
;;; queries with :effects nil, which still allows all reads and pure logic but
;;; forbids mutation, arbitrary eval, and io.  The check is transitive: a
;;; side-effecting functor reached through a user rule or a meta-call is caught
;;; the same way, since the tag lives on the functor itself.
;;; ---------------------------------------------------------------------------

(define-condition prolog-cost-unbounded-error (prolog-error)
  ((functor :initarg :functor :reader prolog-cost-unbounded-functor))
  (:report
   (lambda (c s)
     (format s "Goal ~(~a~) is cost-unbounded: %TICK cannot preempt ~
                inside one functor call, so :MAX-INFERENCES/:TIMEOUT ~
                cannot bound it.  Run without resource bounds, or pass ~
                :ALLOW-COST-UNBOUNDED T to accept the risk (GH #285)."
             (prolog-cost-unbounded-functor c))))
  (:documentation "A resource-bounded SELECT refused a goal the rails
cannot actually bound (GH #285)."))

(defun %static-goal-functors (goals)
  "The NAME/ARITY functor symbols named by GOALS, walking the control
constructs (and/or/not/if/when/unless).  Conservative and static: a
meta-call through a variable is invisible here, exactly as it is to the
compile-time path (GH #285, #279)."
  (let ((acc '()))
    (labels ((walk (goal)
               (when (and (consp goal) (symbolp (first goal)))
                 (let ((head (first goal)))
                   (cond ((member head '(and or not if when unless))
                          (mapc #'walk (rest goal)))
                         ;; (aggregate-all spec GOAL result): the goal.
                         ((and (string= (symbol-name head) "AGGREGATE-ALL")
                               (= 3 (length (rest goal))))
                          (walk (third goal)))
                         (t (push (make-functor-symbol head
                                                       (length (rest goal)))
                                  acc)))))))
      (mapc #'walk goals))
    acc))

(defun %refuse-cost-unbounded (functors)
  "Signal for the first cost-unbounded functor in FUNCTORS when a
resource bound is in effect and the query did not opt out (GH #285).
Reads *ALLOW-COST-UNBOUNDED*, which SELECT binds, so this static refusal
and a functor's own run-time one answer to one value (GH #334)."
  (when (and (not *allow-cost-unbounded*)
             (or *inference-budget* *query-deadline*))
    (dolist (f functors)
      (when (functor-cost-unbounded-p f)
        (error 'prolog-cost-unbounded-error :functor f)))))

(define-condition prolog-permission-error (prolog-error)
  ()
  (:documentation "Signaled when a goal attempts a side effect (:write, :eval or
:io) that the current query's effect policy (*ALLOWED-EFFECTS* / the :EFFECTS
select option) does not permit.  A subclass of PROLOG-ERROR, so it aborts the
query but is catchable."))

(defvar *allowed-effects* t
  "Effects permitted for the current query: T = all (the default), or a list of
permitted tags drawn from (:write :eval :io).  Graph reads and pure logic are
always allowed and are not tagged.")
(defvar *default-allowed-effects* t
  "Effect policy applied to queries that don't specify :EFFECTS.")

(defun require-effect (effect)
  "Signal PROLOG-PERMISSION-ERROR unless EFFECT is permitted by the current
*ALLOWED-EFFECTS* policy.  Called at entry by every side-effecting functor."
  (unless (or (eq *allowed-effects* t)
              (member effect *allowed-effects*))
    (error 'prolog-permission-error
           :reason (format nil "~A is not permitted in this query" effect)
           :ball (permission-error-ball effect :query nil))))

(defun plist-alist (plist)
  "Transform a plist into an alist."
  (iterate:iter (iterate:for k iterate:in plist iterate::by 'cddr)
                (iterate:for v iterate:in (cdr plist) iterate::by 'cddr)
                (iterate:collect (cons k v))))

#+ecl
(defun %extend-stack (condition)
  "Extend the frame stack CONDITION reports full, and mark the query."
  (let ((extend (find-restart 'continue condition)))
    (when (and extend
               (eq (ext:stack-overflow-type condition) 'ext:frame-stack))
      (setf *stack-outgrown* t)
      (invoke-restart extend))))

#+ecl
(defun %guard-frame-stack (thunk limit)
  "Call THUNK, extending the frame stack when it fills.  => THUNK's
values in a list, or :OUTGROWN when %TICK ended the query.  The
stack's limit goes back to LIMIT here, after the throw has landed: a
resize moves the stack under an unwind in flight (GH #495)."
  (let ((*stack-guard-p* t)
        (*stack-outgrown* nil)
        (values :outgrown))
    (catch '%stack-outgrown
      (setf values
            (multiple-value-list
             (handler-bind ((ext:stack-overflow #'%extend-stack))
               (funcall thunk)))))
    (when *stack-outgrown*
      (ignore-errors (ext:set-limit 'ext:frame-stack limit)))
    values))

(defun call-extending-stacks (thunk)
  "Call THUNK.  On ECL, a recursion that fills the frame stack ends
with a PROLOG-RESOURCE-ERROR at its next inference, signalled from
here, and the stack's limit is put back.  ECL takes a frame a level
and does not survive a non-local exit from the overflow itself:
manual Ch9, GH #495."
  #-ecl (funcall thunk)
  #+ecl
  (if *stack-guard-p*
      (funcall thunk)
      (let* ((limit (ext:get-limit 'ext:frame-stack))
             (values (%guard-frame-stack thunk limit)))
        (when (eq values :outgrown)
          (error 'prolog-resource-error
                 :reason (format nil "the recursion outgrew ECL's frame ~
stack (~D); raise it and EXT:C-STACK with EXT:SET-LIMIT" limit)
                 :ball (resource-error-ball :stack)))
        (values-list values))))

(defun %run-select (function)
  "Run FUNCTION, a SELECT's top-level functor, to its end."
  (call-extending-stacks
   (lambda () (funcall function #'prolog-ignore))))

(defmacro select (options vars &rest goals)
  "Run the Prolog query GOALS and collect the bindings of the result VARS.

VARS is a list of ?-variables (e.g. (?a ?b)).  GOALS are query goals such as
(is-a ?u user), an edge functor (follows ?a ?b), (node-slot-value ?n slot ?v),
or (lisp ?x form).  OPTIONS is a plist; the most useful are :FLAT (return a
flat list of the single var's values rather than a list of tuples), :LIMIT,
and :SKIP.  :MAX-INFERENCES bounds the number of inference steps and :TIMEOUT
bounds the wall-clock seconds; exceeding either aborts the query with a
PROLOG-RESOURCE-ERROR (both default to the *DEFAULT-INFERENCE-BUDGET* /
*DEFAULT-QUERY-TIMEOUT* globals, which are nil = unlimited).  When either
bound is in effect, a goal naming a COST-UNBOUNDED functor (one %TICK
cannot preempt mid-call -- REGEX-MATCH/2, and anything
DECLARE-FUNCTOR-COST-UNBOUNDED classifies) is refused up front with
PROLOG-COST-UNBOUNDED-ERROR; pass :ALLOW-COST-UNBOUNDED T to accept
that the bound cannot cover it (GH #285).  :EFFECTS sets the
side-effect policy -- T (all, the default) or a list of permitted tags drawn
from (:write :eval :io); a disallowed effect aborts with a
PROLOG-PERMISSION-ERROR.  Reads and pure logic are always allowed, so
:EFFECTS nil yields a safe read-only query.  :COUNT t returns the integer number
of solutions instead of the list, consing nothing per solution (see
SELECT-COUNT).  :SNAPSHOT t runs the query under one consistent MVCC read
snapshot, so all of its reads resolve at a single epoch -- stable against
concurrent writers (it inherits an enclosing transaction if one is active).
:AS-OF EPOCH runs the query as of that epoch (GH #115, WITH-AS-OF) -- exclusive
with :SNAPSHOT; :IF-REAPED :SKIP skips reaped versions instead of signalling.
:CALLBACK FN streams each result row to FN as it is produced (consing nothing
onto a result list) and returns the number of rows -- for unbounded or very
large result sets.  Returns a list of solutions (or, with :COUNT or :CALLBACK, a
count).

A query runs against the current *GRAPH*.  See SELECT-FLAT, SELECT-ONE and
SELECT-FIRST for common shorthands."
  (let* ((goals (replace-?-vars goals))
         (options (plist-alist options)))
    `(let* ((top-level-query (prolog-gensym "PROVE"))
            ;; New functor per invocation (GH #322): DEFINE T so
            ;; this never resolves onto an existing functor.
            (*functor* (make-functor-symbol top-level-query 0
                                            :define t))
            (*trail* (make-array 200 :fill-pointer 0 :adjustable t))
            (*var-counter* 0)
            (*select-list* nil)
            (*select-flat* ,(cdr (assoc :flat options)))
            (*select-limit* ,(cdr (assoc :limit options)))
            (*select-skip* ,(cdr (assoc :skip options)))
            (*select-current-count* 0)
            (*select-current-skip* 0)
            (*inference-budget* ,(if (assoc :max-inferences options)
                                     (cdr (assoc :max-inferences options))
                                     '*default-inference-budget*))
            (*inference-count* 0)
            (*query-deadline* (%deadline ,(if (assoc :timeout options)
                                              (cdr (assoc :timeout options))
                                              '*default-query-timeout*)))
            (*allowed-effects* ,(if (assoc :effects options)
                                    `',(cdr (assoc :effects options))
                                    '*default-allowed-effects*))
            (*allow-cost-unbounded* ,(cdr (assoc :allow-cost-unbounded
                                                 options)))
            (*select-count-only* ,(cdr (assoc :count options)))
            (*select-callback* ,(cdr (assoc :callback options)))
            (*seen-table* (make-hash-table)) ;; For unique values
            ;; Tabling: fresh tables per query (GH #122, D6).
            (*tables* (make-hash-table :test 'equal))
            (*table-stack* nil)
            (*round* 0)
            (*answers-added* 0)
            (*negation-floor* 0)
            (*table-serial* 0)
            (functor (make-functor :name *functor* :clauses nil)))
       ;; A resource-bounded query must not carry a goal the rails
       ;; cannot bound (GH #285).  Static over the goal list; checked
       ;; at runtime because the budgets default from runtime globals.
       (%refuse-cost-unbounded ',(%static-goal-functors goals))
       (unwind-protect
            (let ((func
                   (lambda (cont)
                     (handler-case
                         (block :prolog-select
                           (catch :prolog-limit-reached
                             .,(maybe-add-undo-bindings
                                (mapcar #'(lambda (clause)
                                            (compile-clause nil clause 'cont))
                                        `(((top-level-query)
                                           ,@goals
                                           (select
                                            ,(mapcar
                                              (lambda (var)
                                                (typecase var
                                                  (symbol (symbol-name var))
                                                  (list (first var))))
                                              vars) ,vars)))))))
                       (undefined-function (condition)
                         (error 'prolog-error :reason condition))))))
              (set-functor-fn *functor* func)
              ,(let ((as-of (cdr (assoc :as-of options)))
                     (snapshot (cdr (assoc :snapshot options))))
                 (when (and as-of snapshot)
                   (error ":SNAPSHOT and :AS-OF are exclusive on SELECT ~
(GH #115)"))
                 (cond
                   (as-of
                    ;; GH #115: the query at a named epoch.
                    `(call-with-read-snapshot
                      (lambda () (%run-select func)) *graph*
                      :as-of ,as-of
                      :if-reaped ,(or (cdr (assoc :if-reaped options))
                                      :error)))
                   (snapshot
                    ;; Run the query under one consistent MVCC read
                    ;; snapshot: all reads resolve at a single epoch
                    ;; (lock-free, stable against concurrent writers).
                    ;; Inherits an enclosing transaction if one is
                    ;; already active.
                    `(call-with-read-snapshot
                      (lambda () (%run-select func)) *graph*))
                   (t `(%run-select func)))))
         (progn
           (delete-functor functor)
           (release-prolog-symbol top-level-query)))
       (if (or *select-count-only* *select-callback*)
           *select-current-count*
           (nreverse *select-list*)))))

(defmacro select-flat (vars &rest goals)
  "Like SELECT with :FLAT t: return a flat list of values rather than a list of
tuples.  Most convenient with a single result variable."
  `(select (:flat t) ,vars ,@goals))

(defmacro select-count (vars &rest goals)
  "Run the query GOALS and return the NUMBER of solutions as an integer, without
projecting or consing any bindings.  VARS may be () when only the count matters.
For a capped or offset count use the SELECT (:count t :limit N :skip M ...) form;
SELECT-COUNT itself counts every solution."
  `(select (:count t) ,vars ,@goals))

(defmacro select-first (vars &rest goals)
  "Return only the first solution's tuple for VARS (cuts after the first
match)."
  `(first (select () ,vars ,@goals !)))

(defmacro select-one (vars &rest goals)
  "Return the first value of the first result variable from the first solution
-- ideal for single-result lookups (e.g. find one node by a property)."
  `(first (select (:flat t :limit 1) ,vars ,@goals !)))

(defmacro do-query (&rest goals)
  "Run GOALS purely for their side effects, collecting nothing.  Useful with
goals like (trigger ...) or (retract ...)."
  `(select () () ,@goals))

#|
(defmacro map-query (fn vars goals &key collect-p remove-nulls-p)
  "Select specific variables as a list of lists using the following form:
 (select (?x ?y) (is-a ?x ?y)) could return ((Joe Human) (Spot Dog)) and
 (select ((:entity ?x) (:species ?y)) could return
 (((:entity Joe) (:species Human))
  ((:entity Spot)(:species Dog)))"
  (let* ((goals (replace-?-vars goals)))
    `(let* ((top-level-query (prolog-gensym "PROVE"))
            (*functor* (make-functor-symbol top-level-query 0
                                            :define t))
            (*trail* (make-array 200 :fill-pointer 0 :adjustable t))
            (*var-counter* 0)
            (*select-list* nil)
            (functor (make-functor :name *functor* :clauses nil)))
       (unwind-protect
            (let ((func
                   #'(lambda (cont)
                       (handler-case
                           (block ,*functor*
                             .,(maybe-add-undo-bindings
                                (mapcar #'(lambda (clause)
                                            (compile-clause nil clause 'cont))
                                        `(((top-level-query)
                                           ,@goals
                                           (map-query
                                            ,fn
                                            ,(mapcar
                                              #'(lambda (var)
                                                  (typecase var
                                                    (symbol (symbol-name var))
                                                    (list (first var))))
                                              vars) ,vars
                                              ,collect-p ,remove-nulls-p))))))
                         (undefined-function (condition)
                           (error 'prolog-error :reason condition))))))
              (set-functor-fn *functor* func)
              (funcall func #'prolog-ignore))
         (delete-functor functor))
       (nreverse *select-list*))))
|#

(defmacro map-query (fn query &key collect-p)
  "Maps fn over the results of query. collect-p will return a list of the
 results of each application of fn."
  (with-gensyms (result)
    (if collect-p
        `(mapcar (lambda (,result)
                   (apply ,fn ,result))
                 ,query)
        `(dolist (,result ,query)
           (apply ,fn ,result)))))

(defun valid-prolog-query-p (form)
  (case (first form)
    (select t)
    (select-one t)
    (select-flat t)
    (select-first t)
    (<- t)
    (insertt)
    (otherwise nil)))
