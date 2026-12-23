;;;; tests/rules/things-tests.lisp -- a rule makes the thing it
;;;; concludes about (GH #649;
;;;; docs/superpowers/specs/2026-12-23-rule-made-things-design.md).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

;;; --- the key's spelling (section 2) -----------------------------------------

(test thing-key-joins-with-slashes
  (flet ((joined (&rest parts)
           (graph-db.rules::%join-thing-key parts)))
    (is (string= "disk-full/m-17" (joined "disk-full" "m-17")))
    (is (string= "a%2Fb/c" (joined "a/b" "c")))
    (is (string= "a/b/c" (joined "a" "b/c")))
    (is (string= "50%25/x" (joined "50%" "x")))
    (is (string= "x%2Fy" (joined "x%2Fy")))))

(test thing-key-splits-back
  "Splitting a join gives the parts, and no two lists of one length
join alike, whatever slashes and percent signs the parts hold."
  (let ((parts '("" "a" "/" "%" "%2F" "a/b" "%25"))
        (lists '()))
    (dolist (a parts)
      (dolist (b parts)
        (push (list a b) lists)
        (dolist (c parts)
          (push (list a b c) lists))))
    (let ((bad (remove-if
                (lambda (list)
                  (equal list
                         (graph-db.rules::%split-thing-key
                          (graph-db.rules::%join-thing-key list)
                          (length list))))
                lists)))
      (is (null bad) "not split back: ~S" bad))
    (dolist (n '(2 3))
      (let ((keys (loop for list in lists
                        when (= n (length list))
                          collect (graph-db.rules::%join-thing-key
                                   list))))
        (is (= (length keys)
               (length (remove-duplicates keys :test #'string=))))))))

(test thing-key-does-not-split-a-shorter-key
  (is (null (graph-db.rules::%split-thing-key "a" 2)))
  (is (equal '("a") (graph-db.rules::%split-thing-key "a" 1)))
  (is (null (graph-db.rules::%split-thing-key "a%2Fb" 2))))

;;; --- thing-key in a head (section 2) ----------------------------------------

;; The link tests' store (link-tests.lisp): RL-THINGS has a source, and
;; RTL-CLAIM has links.  TK-FULL is a fact about a thing; the rules
;; conclude TK-OPEN, a unary claim, about the thing full/KEY.

(defparameter *tk-head*
  "(claim ?c rtl-claim \"rl-things\" (thing-key \"full\" ?s)
          \"tk-open\" nil nil)")

(defparameter *tk-body*
  "(claim ?p rtl-claim \"rl-things\" ?s \"tk-full\" nil nil)
   (claim-current ?p)")

(defun tk-make-things (g &rest keys)
  (with-transaction ((graph-db::transaction-manager g))
    (dolist (key keys)
      (make-rl-thing :graph g :thing-id key))))

(defun tk-mark (g &rest keys)
  "The current fact TK-FULL about each of KEYS."
  (with-transaction ((graph-db::transaction-manager g))
    (dolist (key keys)
      (rl-claim g key "tk-full" nil))))

(defun tk-unmark (g key)
  (with-transaction ((graph-db::transaction-manager g))
    (dolist (c (graph-db.spacetime:claims-touching
                g 'rtl-claim :rl-things key :role :subject
                                            :relation "tk-full"))
      (retract-claim c))))

(defun tk-write (g &rest args)
  "The rule TK, ARGS over its own keywords."
  (apply #'write-rule g
         (append args (list :name "tk" :version "1" :family "rtl-claim"
                            :head *tk-head* :body *tk-body*))))

(defun tk-open (g &optional (relation "tk-open"))
  "The subject keys of the current claims of RELATION, sorted."
  (sort (loop for c in (graph-db.spacetime:claims-by-relation
                        g 'rtl-claim relation)
              when (claim-current-p c)
                collect (claim-subject-key c))
        #'string<))

(defun tk-refusal (g &rest args)
  "The text a rule of ARGS is refused with at compile, or NIL."
  (handler-case
      (progn
        (graph-db.rules:compile-rule
         g (apply #'graph-db.rules:make-rule-spec
                  (append args (list :name "tk" :version "1"
                                     :family "rtl-claim"
                                     :head *tk-head* :body *tk-body*))))
        nil)
    (graph-db.rules:rule-compile-error (c)
      (graph-db.rules:rule-compile-error-reason c))))

(test a-head-spells-a-key-from-its-parts
  "However the rule is written: a record, Lisp forms, or a spec."
  (with-link-rules-graph (g)
    (tk-make-things g "a" "b/c" "full/a" "full/b/c")
    (tk-mark g "a" "b/c")
    (let ((report (graph-db.rules:run-rule g (tk-write g))))
      (is (null (graph-db.rules:rule-report-refusals report)))
      (is (= 2 (graph-db.rules:rule-report-derived report)))
      (is (equal '("full/a" "full/b/c") (tk-open g))))
    (graph-db.rules:def-rule "tk-forms"
      :version "1" :family "rtl-claim"
      :head '(claim ?c rtl-claim "rl-things" (thing-key "full" ?s)
              "tk-forms" nil nil)
      :body '((claim ?p rtl-claim "rl-things" ?s "tk-full" nil nil)))
    (unwind-protect
         (progn
           (graph-db.rules:run-rule
            g (graph-db.rules:find-def-rule "tk-forms"))
           (is (equal '("full/a" "full/b/c") (tk-open g "tk-forms"))))
      (graph-db.rules:undef-rule "tk-forms"))
    (graph-db.rules:run-rule
     g (graph-db.rules:make-rule-spec
        :name "tk-spec" :version "1" :family "rtl-claim"
        :head "(claim ?c rtl-claim \"rl-things\" (thing-key ?s)
                      \"tk-spec\" nil nil)"
        :body *tk-body*))
    (is (equal '("a" "b/c") (tk-open g "tk-spec")))))

(test a-key-part-may-be-an-integer
  (with-link-rules-graph (g)
    (tk-make-things g "a" "full/a/7")
    (tk-mark g "a")
    (let ((report
            (graph-db.rules:run-rule
             g (tk-write
                g :head "(claim ?c rtl-claim \"rl-things\"
                                (thing-key \"full\" ?s ?n)
                                \"tk-open\" nil nil)"
                  :body (format nil "~A (= ?n 7)" *tk-body*)))))
      (is (null (graph-db.rules:rule-report-refusals report)))
      (is (equal '("full/a/7") (tk-open g))))))

(test a-key-part-that-is-no-key-is-refused
  (with-link-rules-graph (g)
    (tk-make-things g "a")
    (tk-mark g "a")
    (flet ((refused (head body)
             (let ((report (graph-db.rules:run-rule
                            g (graph-db.rules:make-rule-spec
                               :name "tk" :version "1"
                               :family "rtl-claim"
                               :head head :body body))))
               (is (eq :rule (refusal-tag report)))
               (refusal-text report))))
      (is (search "thing-key"
                  (refused *tk-head*
                           (format nil "~A (= ?s 1.5)"
                                   "(claim ?p rtl-claim \"rl-things\"
                                     \"a\" \"tk-full\" nil nil)"))))
      (is (search "empty"
                  (refused "(claim ?c rtl-claim \"rl-things\"
                                   (thing-key ?s) \"tk-open\" nil nil)"
                           "(claim ?p rtl-claim \"rl-things\"
                             \"a\" \"tk-full\" nil nil)
                            (= ?s \"\")"))))
    (is (null (tk-open g)))))

(test thing-key-is-refused-out-of-place
  (with-link-rules-graph (g)
    (flet ((head (key &optional (sns "\"rl-things\""))
             (format nil "(claim ?c rtl-claim ~A ~A \"tk-open\" nil nil)"
                     sns key)))
      (is (null (tk-refusal g)))
      ;; in the body, as a goal and as an argument
      (is (search "only in the head"
                  (tk-refusal g :body (format nil "~A (thing-key ?s)"
                                              *tk-body*))))
      (is (search "only in the head"
                  (tk-refusal g :body (format nil "~A (= ?s ~
(thing-key \"a\"))" *tk-body*))))
      ;; as a namespace
      (is (search "namespace"
                  (tk-refusal g :head (head "?s" "(thing-key \"x\")"))))
      ;; its parts
      (is (search "at least one part"
                  (tk-refusal g :head (head "(thing-key)"))))
      (is (search "not bound by the body"
                  (tk-refusal g :head (head "(thing-key \"x\" ?z)"))))
      (is (search "premise"
                  (tk-refusal g :head (head "(thing-key \"x\" ?p)"))))
      (is (search "string or a body variable"
                  (tk-refusal
                   g :head (head "(thing-key \"x\" (thing-key ?s))"))))
      (is (search "string or a body variable"
                  (tk-refusal g :head (head "(thing-key \"x\" 7)"))))
      (is (search "bare ?"
                  (tk-refusal g :head (head "(thing-key \"x\" ?)")))))))

(test a-rule-that-makes-things-may-not-read-its-own-conclusions
  "It could go on for ever (section 4): alone, or through a second
rule."
  (with-link-rules-graph (g)
    (is (search "its own"
                (tk-refusal g :body "(claim ?p rtl-claim \"rl-things\" ?s
                                            \"tk-open\" nil nil)")))
    (write-rule g :name "back" :version "1" :family "rtl-claim"
                  :head "(claim ?c rtl-claim \"rl-things\" ?s
                                \"tk-full\" nil nil)"
                  :body "(claim ?p rtl-claim \"rl-things\" ?s
                                \"tk-open\" nil nil)")
    (is (search "its own" (tk-refusal g)))))

(test thing-key-is-not-a-query-s-word
  "A one-off query and a standing one are refused, as before."
  (with-link-rules-graph (g)
    (signals graph-db.query:prolog-guard-error
      (graph-db.query:guard-query-text
       "(claim ?c rtl-claim \"rl-things\" (thing-key \"a\") ?r nil nil)"
       g))
    (is-true (graph-db.rules:standing-query-problems
              "(claim ?c rtl-claim \"rl-things\" (thing-key \"a\")
                      \"tk-full\" nil nil)" g))))

(defun tk-targeted-loss (g extra)
  "Forward mode over a, b/c and EXTRA more marked things; b/c loses its
mark.  => the step's report."
  (let ((keys (append (list "a" "b/c")
                      (loop for i below extra
                            collect (format nil "x~D" i)))))
    (apply #'tk-make-things g
           (append keys (mapcar (lambda (k) (format nil "full/~A" k))
                                keys)))
    (tk-write g)
    (graph-db.rules:enable-forward-rules g)
    (apply #'tk-mark g keys)
    (is (= (length keys) (length (tk-open g))))
    (tk-unmark g "b/c")
    (is (not (member "full/b/c" (tk-open g) :test #'string=)))
    (is (= (1- (length keys)) (length (tk-open g))))
    (first (graph-db.rules::forward-state-last-reports
            (graph-db.rules::%forward-state g)))))

(test a-lost-premise-re-derives-its-own-conclusion-alone
  "The key is split back into its parts, so the body runs bound: the
same work in a store with ten times the facts (section 5)."
  (let ((costs
          (loop for extra in '(8 98)
                collect (with-link-rules-graph (g)
                          (let ((report (tk-targeted-loss g extra)))
                            (is (eq :targeted
                                    (graph-db.rules:rule-report-path
                                     report)))
                            (is (= 1 (graph-db.rules:rule-report-swept
                                      report)))
                            (graph-db.rules:rule-report-inferences
                             report))))))
    (is (= (first costs) (second costs)) "inferences ~S" costs)))

(test a-key-the-head-cannot-have-spelled-re-derives-nothing
  "A stored key with other literal parts, or too few, gives goals that
fail at once, not a body run over the whole store."
  (with-link-rules-graph (g)
    (let ((compiled (graph-db.rules:compile-rule g (tk-write g))))
      (flet ((rows (key)
               (length (graph-db.rules::%solutions
                        compiled g
                        (graph-db.rules::%make-rule-report)
                        (append (graph-db.rules::%head-goals
                                 compiled :rl-things key nil nil)
                                (graph-db.rules::compiled-rule-goals
                                 compiled))
                        (graph-db.rules::compiled-rule-vars
                         compiled)))))
        (tk-make-things g "a")
        (tk-mark g "a")
        (is (= 1 (rows "full/a")))
        (is (= 0 (rows "empty/a")))
        (is (= 0 (rows "a")))))))

(test a-variable-spelled-twice-must-agree
  "One goal for the variable, and one that fails when its two parts
differ."
  (with-link-rules-graph (g)
    (let ((compiled (graph-db.rules:compile-rule
                     g (tk-write g :head "(claim ?c rtl-claim \"rl-things\"
                                                (thing-key ?s ?s)
                                                \"tk-open\" nil nil)"))))
      (flet ((goals (key)
               (length (graph-db.rules::%head-goals
                        compiled :rl-things key nil nil))))
        (is (= 1 (goals "a/a")))
        (is (= 1 (goals "a%2Fb/a/b")))
        (is (= 2 (goals "a/b")))))))

;;; --- the maker, and making in the run's write (section 3) -------------------

(defvar *tk-made* '()
  "The keys the test's maker was asked for, newest first.")

(defun tk-maker (graph namespace key)
  (declare (ignore namespace))
  (push key *tk-made*)
  (make-rl-thing :graph graph :thing-id key))

(defmacro with-tk-store ((g &optional (maker '#'tk-maker)) &body body)
  "The link tests' store, with MAKER for RL-THINGS."
  `(with-link-rules-graph (,g)
     (setf *tk-made* '())
     (graph-db.rules:register-thing-maker :rl-things ,maker)
     (unwind-protect (progn ,@body)
       (graph-db.rules:unregister-thing-maker :rl-things))))

(defun tk-thing (g key)
  (graph-db.spacetime:source-node g :rl-things key))

(defun tk-concluded (g relation)
  "The current claims of RELATION."
  (remove-if-not #'claim-current-p
                 (graph-db.spacetime:claims-by-relation
                  g 'rtl-claim relation)))

(defun tk-end-p (g claim role key)
  "True when CLAIM's ROLE end is the node of the thing KEY."
  (let ((end (graph-db.spacetime:claim-endpoint claim role))
        (thing (tk-thing g key)))
    (and end thing (equalp (graph-db:id end) (graph-db:id thing)))))

(defun tk-head-of (subject relation &optional (ons "nil") (okey "nil"))
  (format nil "(claim ?c rtl-claim \"rl-things\" ~A ~S ~A ~A)"
          subject relation ons okey))

(test a-rule-makes-the-thing-it-concludes-about
  "For each way a conclusion is stored -- a unary claim, a property, a
link -- and at either end.  The claim has its edge to the thing."
  (flet ((check (head relation subject object made)
           (with-tk-store (g)
             (tk-make-things g "a")
             (tk-mark g "a")
             (let* ((report (graph-db.rules:run-rule
                             g (tk-write g :head head)))
                    (claims (tk-concluded g relation)))
               (is (null (graph-db.rules:rule-report-refusals report))
                   "~A: ~S" head
                   (graph-db.rules:rule-report-refusals report))
               (is (= made (graph-db.rules:rule-report-made report)))
               (is (= made (length *tk-made*)))
               (is (= 1 (length claims)))
               (when claims
                 (is-true (tk-end-p g (first claims) :subject subject))
                 (when object
                   (is-true (tk-end-p g (first claims)
                                      :object object))))))))
    (check *tk-head* "tk-open" "full/a" nil 1)
    (check (tk-head-of "(thing-key \"full\" ?s)" "tk-says"
                       "\"tag\"" "\"x\"")
           "tk-says" "full/a" nil 1)
    (check (tk-head-of "(thing-key \"full\" ?s)" "rl-known-by"
                       "\"rl-things\"" "?s")
           "rl-known-by" "full/a" "a" 1)
    (check (tk-head-of "?s" "rl-known-by"
                       "\"rl-things\"" "(thing-key \"full\" ?s)")
           "rl-known-by" "a" "full/a" 1)
    (check (tk-head-of "(thing-key \"x\" ?s)" "rl-known-by"
                       "\"rl-things\"" "(thing-key \"y\" ?s)")
           "rl-known-by" "x/a" "y/a" 2)))

(test a-second-run-makes-nothing
  (with-tk-store (g)
    (tk-make-things g "a")
    (tk-mark g "a")
    (let ((rule (tk-write g)))
      (graph-db.rules:run-rule g rule)
      (let ((id (graph-db:id (tk-thing g "full/a")))
            (again (graph-db.rules:run-rule g rule)))
        (is (= 1 (graph-db.rules:rule-report-kept again)))
        (is (= 0 (graph-db.rules:rule-report-made again)))
        (is (equal '("full/a") *tk-made*))
        (is (equalp id (graph-db:id (tk-thing g "full/a"))))))))

(test conclusions-about-one-thing-make-it-once
  (with-tk-store (g)
    (rl-seed g)
    (with-transaction ((graph-db::transaction-manager g))
      (rl-claim g "a" "rl-knows" "c"))
    (let ((report
            (graph-db.rules:run-rule
             g (tk-write
                g :head (tk-head-of "(thing-key \"of\" ?s)" "rl-known-by"
                                    "\"rl-things\"" "?o")
                  :body *known-by-body*))))
      (is (= 3 (graph-db.rules:rule-report-derived report)))
      (is (= 2 (graph-db.rules:rule-report-made report)))
      (is (equal '("of/a" "of/b")
                 (sort (copy-list *tk-made*) #'string<))))))

(test a-thing-that-is-there-is-used
  (with-tk-store (g)
    (tk-make-things g "a" "full/a")
    (tk-mark g "a")
    (let ((report (graph-db.rules:run-rule g (tk-write g))))
      (is (= 1 (graph-db.rules:rule-report-derived report)))
      (is (= 0 (graph-db.rules:rule-report-made report)))
      (is (null *tk-made*)))))

(test a-deleted-thing-is-not-used
  (with-tk-store (g)
    (tk-make-things g "a" "full/a")
    (tk-mark g "a")
    (let ((old (graph-db:id (tk-thing g "full/a"))))
      (with-transaction ((graph-db::transaction-manager g))
        (graph-db:mark-deleted (tk-thing g "full/a")))
      (let ((report (graph-db.rules:run-rule g (tk-write g))))
        (is (= 1 (graph-db.rules:rule-report-made report)))
        (is (not (equalp old (graph-db:id (tk-thing g "full/a")))))
        (is-true (tk-end-p g (first (tk-concluded g "tk-open"))
                           :subject "full/a"))))))

(test an-end-not-spelled-with-thing-key-is-never-made
  "Today's refusal stands, a maker registered or not (section 2)."
  (with-tk-store (g)
    (rl-seed g)
    (let ((report
            (graph-db.rules:run-rule
             g (tk-write
                g :head *known-by-head*
                  :body "(claim ?p rtl-claim \"rl-things\" ?s
                                \"rl-ghost\" \"rl-things\" ?o)"))))
      (is (eq :link-endpoint (refusal-tag report)))
      (is (null *tk-made*)))))

(defun tk-refused-making (g)
  "A run over the marked things a and b, refused: nothing it wrote
stands.  => the refusal's text."
  (tk-make-things g "a" "b")
  (tk-mark g "a" "b")
  (let ((report (graph-db.rules:run-rule g (tk-write g))))
    (is (eq :refused (graph-db.rules:rule-report-outcome report)))
    (is (eq :thing-maker (refusal-tag report)))
    (is (= 0 (graph-db.rules:rule-report-made report)))
    (is (null (tk-concluded g "tk-open")))
    (is (null (tk-thing g "full/a")))
    (is (null (tk-thing g "full/b")))
    (refusal-text report)))

(test a-namespace-with-no-maker-refuses-the-run
  (with-link-rules-graph (g)
    (let ((text (tk-refused-making g)))
      (is (search "rl-things" text))
      (is (search "no maker" text)))))

(test a-maker-that-fails-refuses-the-run
  "It signals, or answers with something that is not the thing: each
under :THING-MAKER, the first thing made undone with the rest."
  (flet ((second-time (answer)
           ;; The first thing is made; the second asks ANSWER.
           (lambda (graph namespace key)
             (if *tk-made*
                 (funcall answer graph key)
                 (tk-maker graph namespace key)))))
    (with-tk-store (g (second-time (lambda (graph key)
                                     (declare (ignore graph key))
                                     (error "you may not"))))
      (is (search "you may not" (tk-refused-making g))))
    (with-tk-store (g (second-time (constantly nil)))
      (is (search "full/" (tk-refused-making g))))
    (with-tk-store (g (second-time (constantly "a string")))
      (is (search "full/" (tk-refused-making g))))
    (with-tk-store (g (second-time (lambda (graph key)
                                     (declare (ignore key))
                                     (tk-thing graph "a"))))
      (is (search "full/" (tk-refused-making g))))))

(test a-maker-runs-with-the-run-s-store-as-graph
  "Whatever the caller had bound: a bare constructor makes it there."
  (let ((bound '()))
    (with-tk-store (g (lambda (graph namespace key)
                        (declare (ignore namespace))
                        (push (eq graph graph-db:*graph*) bound)
                        (tk-maker graph nil key)))
      (tk-make-things g "a")
      (tk-mark g "a")
      (let ((rule (tk-write g))
            (graph-db:*graph* nil))
        (graph-db.rules:run-rule g rule))
      (is (equal '(t) bound)))))

(test makers-are-kept-by-namespace
  (is (null (graph-db.rules:thing-maker :tk-none)))
  (graph-db.rules:register-thing-maker :tk-none 'tk-maker)
  (is (eq 'tk-maker (graph-db.rules:thing-maker :tk-none)))
  (graph-db.rules:register-thing-maker :tk-none #'tk-maker)
  (is (eq #'tk-maker (graph-db.rules:thing-maker :tk-none)))
  (graph-db.rules:unregister-thing-maker :tk-none)
  (is (null (graph-db.rules:thing-maker :tk-none)))
  (signals type-error
    (graph-db.rules:register-thing-maker "rl-things" #'tk-maker))
  (signals type-error
    (graph-db.rules:register-thing-maker :tk-none 7))
  (signals type-error
    (graph-db.rules:register-thing-maker :tk-none nil)))

;;; --- two writers, one thing (section 4) -------------------------------------

(defun tk-rival (g key)
  "Another thread commits the thing KEY, and is done."
  (bordeaux-threads:join-thread
   (bordeaux-threads:make-thread
    (lambda () (tk-make-things g key)))))

(defun tk-rival-maker (&key (attempts 1))
  "A maker beaten by a rival at its first call in each of the first
ATTEMPTS transactions.  Second value: a function of no arguments, the
transactions it was called in."
  (let ((seen '()))
    (values (lambda (graph namespace key)
              (unless (member graph-db::*transaction* seen)
                (push graph-db::*transaction* seen)
                (when (<= (length seen) attempts)
                  (tk-rival graph key)))
              (tk-maker graph namespace key))
            (lambda () (length seen)))))

(test a-run-beaten-to-a-thing-is-tried-again
  (multiple-value-bind (maker tries) (tk-rival-maker)
    (with-tk-store (g maker)
      (tk-make-things g "a")
      (tk-mark g "a")
      (let ((report (graph-db.rules:run-rule g (tk-write g))))
        (is (eq :derived (graph-db.rules:rule-report-outcome report))
            "~S" (graph-db.rules:rule-report-refusals report))
        (is (= 1 (graph-db.rules:rule-report-derived report)))
        (is (= 0 (graph-db.rules:rule-report-made report)))
        (is (= 1 (funcall tries)))
        (is (= 1 (length (tk-concluded g "tk-open"))))
        (is-true (tk-end-p g (first (tk-concluded g "tk-open"))
                           :subject "full/a"))))))

(test a-forward-step-beaten-to-a-thing-is-tried-again
  "Else its conclusion is lost until the next full run."
  (with-tk-store (g (tk-rival-maker))
    (tk-make-things g "a")
    (tk-write g)
    (graph-db.rules:enable-forward-rules g)
    (tk-mark g "a")
    (is (equal '("full/a") (tk-open g)))
    (is (null (getf (graph-db.rules:forward-rules-status g) :failures)))
    (is-true (tk-end-p g (first (tk-concluded g "tk-open"))
                       :subject "full/a"))))

(test only-what-the-last-try-made-is-counted
  "Beaten twice: the third try finds two things and makes the other two."
  (multiple-value-bind (maker tries) (tk-rival-maker :attempts 2)
    (with-tk-store (g maker)
      (tk-make-things g "a" "b" "c" "d")
      (tk-mark g "a" "b" "c" "d")
      (let ((report (graph-db.rules:run-rule g (tk-write g))))
        (is (= 4 (graph-db.rules:rule-report-derived report)))
        (is (= 2 (graph-db.rules:rule-report-made report)))
        (is (= 3 (funcall tries)))
        (is (equal '("full/a" "full/b" "full/c" "full/d")
                   (tk-open g)))))))

(test a-run-beaten-three-times-is-refused
  (multiple-value-bind (maker tries) (tk-rival-maker :attempts 9)
    (with-tk-store (g maker)
      (tk-make-things g "a" "b" "c" "d" "e")
      (tk-mark g "a" "b" "c" "d" "e")
      (let ((report (graph-db.rules:run-rule g (tk-write g))))
        (is (eq :refused (graph-db.rules:rule-report-outcome report)))
        (is (eq :thing-maker (refusal-tag report)))
        (is (search "full/" (refusal-text report)))
        (is (= 0 (graph-db.rules:rule-report-made report)))
        (is (= 3 (funcall tries)))
        (is (null (tk-open g)))))))

(test another-unique-violation-is-refused-at-once
  "A key this attempt did not make a thing of, as before."
  (let ((calls 0))
    (with-tk-store (g (lambda (graph namespace key)
                        (incf calls)
                        (make-rl-thing :graph graph :thing-id "a")
                        (tk-maker graph namespace key)))
      (tk-make-things g "a")
      (tk-mark g "a")
      (let ((report (graph-db.rules:run-rule g (tk-write g))))
        (is (eq :refused (graph-db.rules:rule-report-outcome report)))
        (is (eq :thing-maker (refusal-tag report)))
        (is (= 1 calls))
        (is (null (tk-thing g "full/a")))))))

(test a-hook-that-fails-after-the-commit-does-not-repeat-the-run
  "The violation names this run's own node: nothing was lost."
  (let* ((calls 0)
         (hook (lambda (tx)
                 (declare (ignore tx))
                 (when (and *tk-made* (= 0 (shiftf calls 1)))
                   (error 'graph-db:unique-constraint-violation
                          :class-name 'rl-thing :slot-name '(thing-id)
                          :value (list (first *tk-made*))
                          :existing-id
                          (graph-db:id (tk-thing graph-db:*graph*
                                                 (first *tk-made*))))))))
    (with-tk-store (g)
      (tk-make-things g "a")
      (tk-mark g "a")
      (let ((rule (tk-write g))
            (graph-db::*after-commit-hooks*
              (append graph-db::*after-commit-hooks* (list hook))))
        (let ((report (graph-db.rules:run-rule g rule)))
          (is (eq :refused (graph-db.rules:rule-report-outcome report)))
          (is (= 1 calls))
          (is (equal '("full/a") (tk-open g))))))))

;;; --- every way into the write (section 8) -----------------------------------

;; Two stores of their own: a source, a second class of its namespace, a
;; plain family, a temporal one.
(eval-when (:load-toplevel :execute)
  (dolist (name '(:graph-db-rules-things-b :graph-db-rules-things))
    (setf (gethash name graph-db::*schema-node-metadata*) nil)))

(macrolet ((source (class slot name)
             `(graph-db.spacetime:def-source ,class ,name
                  ((,slot :initarg ,(intern (symbol-name slot) :keyword)
                          :accessor ,(intern (format nil "TW-~A" slot)))
                   (tw-state :initarg :tw-state))
                :identity     (:namespace :tw-items :key-slot ,slot)
                :space        :none
                :time         :none
                :attribution  (:licence "CC0-1.0" :citation "TW fixtures")
                :sensitivity  (:class :public)
                :registration :none
                :indexed-text :none))
           (schema (name)
             `(progn
                (source tw-item item-id ,name)
                (source tw-other other-id ,name)
                (graph-db:def-value-constraint tw-item tw-state ,name
                  :one-of '("new") :name tw-state-vocabulary)
                (def-claim-classes twp-claim ,name)
                (def-claim-classes twt-claim ,name :temporal t)
                (graph-db.rules:def-rules-schema ,name))))
  (schema :graph-db-rules-things-b)
  (schema :graph-db-rules-things))

(defun tw-maker (graph namespace key)
  (declare (ignore namespace))
  (push key *tk-made*)
  (make-tw-item :graph graph :item-id key))

(defun tw-open-store (name)
  "=> a fresh store NAME and its directory."
  (let ((dir (namestring (graph-db-test-scratch:make-scratch-directory
                          "graph-db-rules-things"))))
    (values (make-graph name dir :buffer-pool-size 1000) dir)))

(defmacro with-tw-store ((g &optional b) &body body)
  "A fresh store G, and B when named; the node cache off, the maker of
TW-ITEMS registered."
  `(let ((graph-db::*cache-enabled* nil)
         (,g (tw-open-store :graph-db-rules-things))
         ,@(when b `((,b (tw-open-store :graph-db-rules-things-b)))))
     (setf *tk-made* '())
     (graph-db.rules:register-thing-maker :tw-items #'tw-maker)
     (unwind-protect (let ((graph-db:*graph* ,g)) ,@body)
       (graph-db.rules:unregister-thing-maker :tw-items)
       ,@(when b `((ignore-errors (close-graph ,b))))
       (ignore-errors (close-graph ,g)))))

(defvar *tw-scan* 0
  "Numbers each fact's producer: a retracted fact keeps its identity, so
the same one again is another scan's.")

(defun tw-fact (g subject relation &optional object from to)
  "A fact about the item SUBJECT, over [FROM, TO] in the temporal
family when FROM is given."
  (with-transaction ((graph-db::transaction-manager g))
    (apply (cond ((and from object) #'make-twt-claim-binary)
                 (from #'make-twt-claim-unary)
                 (object #'make-twp-claim-binary)
                 (t #'make-twp-claim-unary))
           :graph g :subject-namespace :tw-items :subject-key subject
           :relation relation :standing :observed
           :producer (format nil "scan-~D" (incf *tw-scan*))
           (append (when object
                     (list :object-namespace :tw-items
                           :object-key object))
                   (when from (list :extent (interval from to)))))))

(defun tw-end (g subject relation &optional (family 'twp-claim) object)
  "Retract the current facts that say so."
  (with-transaction ((graph-db::transaction-manager g))
    (dolist (c (graph-db.spacetime:claims-touching
                g family :tw-items subject :role :subject
                                           :relation relation))
      (when (or (null object) (equal object (claim-object-key c)))
        (retract-claim c)))))

(defun tw-things (g)
  "The keys of G's live items, sorted."
  (sort (mapcar #'tw-item-id
                (graph-db:map-vertices #'identity g :vertex-type 'tw-item
                                                    :collect-p t))
        #'string<))

(defun tw-thing-id (g key)
  (graph-db:id (graph-db.spacetime:source-node g :tw-items key)))

(defun tw-said (g relation &optional (family 'twp-claim))
  "RELATION's current claims as (subject . object) keys, sorted; each is
checked to be linked to its subject's node."
  (let ((claims (remove-if-not #'claim-current-p
                               (graph-db.spacetime:claims-by-relation
                                g family relation))))
    (dolist (c claims)
      (let ((node (graph-db.spacetime:claim-endpoint c :subject)))
        (is (equal (claim-subject-key c) (and node (tw-item-id node)))
            "~A of ~A has no subject node" relation
            (claim-subject-key c))))
    (sort (mapcar (lambda (c)
                    (cons (claim-subject-key c)
                          (and (slot-exists-p
                                c 'graph-db.spacetime::object-key)
                               (claim-object-key c))))
                  claims)
          #'string< :key (lambda (pair)
                           (format nil "~A ~A" (car pair) (cdr pair))))))

(defparameter *tw-body*
  "(claim ?p twp-claim \"tw-items\" ?s \"full\" nil nil)
   (claim-current ?p)")

(defun tw-head (relation &optional (object "nil nil")
                           (key "(thing-key \"full\" ?s)")
                           (family "twp-claim"))
  (format nil "(claim ?c ~A \"tw-items\" ~A ~S ~A)"
          family key relation object))

(defun tw-rule (g name &rest args)
  "WRITE-RULE of NAME, whose relation it is; ARGS override."
  (apply #'write-rule g
         (append args (list :name name :version "1" :family "twp-claim"
                            :head (tw-head name) :body *tw-body*))))

(defun tw-incident-rules (g)
  "Three rules of one body about one incident: section 7's shape."
  (tw-rule g "open")
  (tw-rule g "about" :head (tw-head "about" "\"tw-items\" ?s"))
  (tw-rule g "severity" :head (tw-head "severity" "\"tag\" \"high\"")))

(defun tw-made (reports)
  (reduce #'+ reports :key #'graph-db.rules:rule-report-made))

(defun tw-last-reports (g)
  "The reports of G's last forward step."
  (graph-db.rules::forward-state-last-reports
   (graph-db.rules::%forward-state g)))

(test run-rules-makes-one-thing-for-several-rules
  (with-tw-store (g)
    (tw-incident-rules g)
    (tw-fact g "a" "full")
    (tw-fact g "b" "full")
    (is (= 2 (tw-made (graph-db.rules:run-rules g))))
    (is (equal '("full/a" "full/b") (tw-things g)))
    (is (equal '(("full/a") ("full/b")) (tw-said g "open")))
    (is (equal '(("full/a" . "a") ("full/b" . "b")) (tw-said g "about")))
    (is (equal '(("full/a" . "high") ("full/b" . "high"))
               (tw-said g "severity")))
    (is-true (run-rules-is-quiet g))
    (is (= 2 (length *tk-made*)))))

(test a-forward-step-makes-the-thing
  (with-tw-store (g)
    (tw-incident-rules g)
    (graph-db.rules:enable-forward-rules g)
    (tw-fact g "a" "full")
    (is (= 1 (tw-made (tw-last-reports g))))
    (is (equal '("full/a") (tw-things g)))
    (is (equal '(("full/a")) (tw-said g "open")))
    (is (equal '(("full/a" . "a")) (tw-said g "about")))
    (is-true (run-rules-is-quiet g))))

(test a-conclusion-that-ends-leaves-its-thing-and-returns-to-it
  "By a forward step and by full runs."
  (dolist (forward '(t nil))
    (with-tw-store (g)
      (tw-incident-rules g)
      (when forward (graph-db.rules:enable-forward-rules g))
      (flet ((settle ()
               (unless forward (graph-db.rules:run-rules g))))
        (tw-fact g "a" "full")
        (settle)
        (let ((id (tw-thing-id g "full/a")))
          (tw-end g "a" "full")
          (settle)
          (is (null (tw-said g "open")))
          (is (null (tw-said g "about")))
          (is (equal '("full/a") (tw-things g)))
          (tw-fact g "a" "full")
          (settle)
          (is (equal '(("full/a")) (tw-said g "open")))
          (is (equalp id (tw-thing-id g "full/a")))
          (is (equal '("full/a") *tk-made*)))))))

(test forward-and-full-runs-leave-the-same-things
  "Forty facts gained and lost at random; the full-run store runs every
rule after each."
  (let ((ops (let ((x 649))
               ;; Its own generator: the same facts on every Lisp.
               (flet ((pick (n)
                        (setf x (mod (+ (* x 1103515245) 12345)
                                     (expt 2 31)))
                        (mod (floor x 65536) n)))
                 (loop repeat 40
                       collect (cons (pick 2)
                                     (nth (pick 5) '("a" "b/c" "b" "50%"
                                                     "a/b")))))))
        (kept '()))
    (dolist (forward '(t nil))
      (with-tw-store (g)
        (tw-incident-rules g)
        (when forward (graph-db.rules:enable-forward-rules g))
        (let ((standing '()))
          (loop for (gain . key) in ops
                do (let ((stands (member key standing :test #'string=)))
                     (cond ((and (= 1 gain) (not stands))
                            (push key standing)
                            (tw-fact g key "full"))
                           ((and (= 0 gain) stands)
                            (setf standing (remove key standing
                                                   :test #'string=))
                            (tw-end g key "full"))))
                   (unless forward (graph-db.rules:run-rules g)))
          (is (= (length standing) (length (tw-said g "open")))))
        (push (list (tw-things g) (tw-said g "open") (tw-said g "about"))
              kept)))
    (is (equal (first kept) (second kept)))
    (is (= 5 (length (first (first kept)))))))

(defparameter *tw-merge-body*
  "(claim ?p twt-claim \"tw-items\" ?s \"on\" \"tw-items\" ?h)
   (claim-current ?p)")

(defun tw-merge-rule (g &optional (extra ""))
  "A merging rule: S is up while it is on some host.  Sequenced, unless
EXTRA keeps it out."
  (tw-rule g "up" :family "twt-claim"
                  :head (tw-head "up" "nil nil" "(thing-key \"up\" ?s)"
                                 "twt-claim")
                  :body (concatenate 'string *tw-merge-body* extra)))

(defparameter *tw-unsequenced*
  " (once (claim ?q twt-claim \"tw-items\" ?s \"on\" \"tw-items\" ?h))")

(defun tw-seed-merge (g)
  "a is on h1 and h2, overlapping; one run."
  (tw-fact g "a" "on" "h1" (ts 2020 1 1) (ts 2036 6 1))
  (tw-fact g "a" "on" "h2" (ts 2021 1 1) (ts 2037 6 1)))

(test a-merging-rule-makes-the-thing
  "On the present pass, over all time, and where it is not sequenced."
  (loop for (extra history) in `(("" nil) ("" t) (,*tw-unsequenced* nil))
        do (with-tw-store (g)
             (tw-seed-merge g)
             (let* ((rule (tw-merge-rule g extra))
                    (report (graph-db.rules:run-rule
                             g rule :history history)))
               (is (null (graph-db.rules:rule-report-refusals report)))
               (is (= 1 (graph-db.rules:rule-report-made report)))
               (is (equal '(("up/a")) (tw-said g "up" 'twt-claim)))
               (is (equal '("up/a") (tw-things g)))))))

(test a-merging-rule-s-forward-step-uses-the-one-thing
  "A lost premise splits the run in two: a new claim, the same thing."
  (with-tw-store (g)
    (tw-merge-rule g)
    (graph-db.rules:enable-forward-rules g)
    (tw-fact g "a" "on" "h1" (ts 2020 1 1) (ts 2021 1 1))
    (tw-fact g "a" "on" "h2" (ts 2020 6 1) (ts 2023 6 1))
    (tw-fact g "a" "on" "h3" (ts 2023 1 1) (ts 2036 1 1))
    (is (equal '(("up/a")) (tw-said g "up" 'twt-claim)))
    (tw-end g "a" "on" 'twt-claim "h2")
    (is (equal '(("up/a") ("up/a")) (tw-said g "up" 'twt-claim)))
    (is (equal '("up/a") *tk-made*))
    (is (equal '("up/a") (tw-things g)))))

(test a-stated-rule-makes-the-thing
  (dolist (history '(nil t))
    (with-tw-store (g)
      (tw-fact g "a" "digest" "d1" (ts 2026 2 1) (ts 2026 2 28))
      (tw-fact g "a" "digest" "d2" (ts 2026 3 1) (ts 2036 3 31))
      (let* ((rule (tw-rule
                    g "changed" :family "twt-claim"
                    :extent-policy :stated
                    :valid-from "?start" :valid-to "?until"
                    :head (tw-head "changed" "nil nil"
                                   "(thing-key \"changed\" ?s)"
                                   "twt-claim")
                    :body
                    "(claim ?new twt-claim \"tw-items\" ?s \"digest\"
                                           ?n2 ?d2)
                     (claim-current ?new) (claim-valid-from ?new ?start)
                     (claim ?old twt-claim \"tw-items\" ?s \"digest\"
                                           ?n1 ?d1)
                     (/= ?d1 ?d2)
                     (claim-valid-to ?old ?end) (instant< ?end ?start)
                     (claim-valid-to ?new ?until)"))
             (report (graph-db.rules:run-rule g rule :history history)))
        (is (null (graph-db.rules:rule-report-refusals report)))
        (is (= 1 (graph-db.rules:rule-report-made report)))
        (is (equal '(("changed/a")) (tw-said g "changed" 'twt-claim)))))))

(defun tw-closure-rules (g)
  "SET/A reaches what a leads to: the base makes the thing and shares the
recursive rule's stratum, reading none of its relation."
  (tw-rule g "tw-base"
           :head (tw-head "reaches" "\"tw-items\" ?b"
                          "(thing-key \"set\" ?a)")
           :body "(claim ?p twp-claim \"tw-items\" ?a \"next\"
                                      \"tw-items\" ?b)
                  (claim-current ?p)")
  (tw-rule g "tw-step"
           :head (tw-head "reaches" "\"tw-items\" ?b" "?a")
           :body "(claim ?q twp-claim \"tw-items\" ?a \"reaches\"
                                      \"tw-items\" ?m)
                  (claim-current ?q)
                  (claim ?p twp-claim \"tw-items\" ?m \"next\"
                                      \"tw-items\" ?b)
                  (claim-current ?p)"))

(test a-rule-in-a-recursive-stratum-makes-the-thing
  "In one store, forward, and round by round across stores."
  (flet ((check (g reports)
           (is (= 2 (tw-made reports)))
           (is (equal '("set/x" "set/y") (tw-things g)))
           (is (equal '(("set/x" . "y") ("set/x" . "z") ("set/y" . "z"))
                      (tw-said g "reaches")))))
    (with-tw-store (g)
      (tw-closure-rules g)
      (tw-fact g "x" "next" "y")
      (tw-fact g "y" "next" "z")
      (check g (graph-db.rules:run-rules g)))
    (with-tw-store (g)
      (tw-closure-rules g)
      (graph-db.rules:enable-forward-rules g)
      (tw-fact g "x" "next" "y")
      (let ((first (tw-last-reports g)))
        (tw-fact g "y" "next" "z")
        (check g (append first (tw-last-reports g)))))
    (with-tw-store (g b)
      (tw-closure-rules g)
      (tw-fact g "x" "next" "y")
      (tw-fact b "y" "next" "z")
      (check g (graph-db.rules:run-rules g :scope (list g b)))
      (is (null (tw-things b))))))

(test a-cross-store-run-makes-the-thing-in-its-own-store
  "The other store's node of that key is not used."
  (with-tw-store (g b)
    (tw-fact b "a" "full")
    (with-transaction ((graph-db::transaction-manager b))
      (make-tw-item :graph b :item-id "full/a"))
    (let ((report (graph-db.rules:run-rule g (tw-rule g "open")
                                           :scope (list g b))))
      (is (= 1 (graph-db.rules:rule-report-made report)))
      (is (equal '("full/a") (tw-things g)))
      (is (equal '(("full/a")) (tw-said g "open")))
      (is (not (equalp (tw-thing-id g "full/a")
                       (tw-thing-id b "full/a"))))))
  ;; the present pass of a merging rule
  (with-tw-store (g b)
    (tw-seed-merge b)
    (let ((report (graph-db.rules:run-rule g (tw-merge-rule g)
                                           :scope (list g b))))
      (is (= 1 (graph-db.rules:rule-report-made report)))
      (is (equal '("up/a") (tw-things g)))
      (is (equal '(("up/a")) (tw-said g "up" 'twt-claim))))))

(test a-maker-of-another-store-s-node-refuses-the-run
  (with-tw-store (g b)
    (tw-fact g "a" "full")
    (with-transaction ((graph-db::transaction-manager b))
      (make-tw-item :graph b :item-id "full/a"))
    ;; Read beforehand: in the run's transaction the read is refused.
    (graph-db.rules:register-thing-maker
     :tw-items (constantly (graph-db.spacetime:source-node
                            b :tw-items "full/a")))
    (let ((report (graph-db.rules:run-rule g (tw-rule g "open"))))
      (is (eq :thing-maker (refusal-tag report)))
      (is (search "another store" (refusal-text report))))))

(test two-nodes-of-one-key-refuse-the-run
  "Two source classes of one namespace may each hold the key."
  (with-tw-store (g)
    (tw-fact g "a" "full")
    (with-transaction ((graph-db::transaction-manager g))
      (make-tw-item :graph g :item-id "full/a")
      (make-tw-other :graph g :other-id "full/a"))
    (let ((report (graph-db.rules:run-rule g (tw-rule g "open"))))
      (is (eq :thing-maker (refusal-tag report)))
      (is (search "2 live nodes" (refusal-text report)))
      (is (null *tk-made*)))))

(test a-run-inside-a-transaction-commits-its-thing-alone
  "A run opens its own transaction: what it makes stands though the
caller's is given up."
  (with-tw-store (g)
    (tw-fact g "a" "full")
    (let ((rule (tw-rule g "open")))
      (block given-up
        (with-transaction ((graph-db::transaction-manager g))
          (is (= 1 (graph-db.rules:rule-report-made
                    (graph-db.rules:run-rule g rule))))
          (return-from given-up)))
      (is (equal '("full/a") (tw-things g)))
      (is (equal '(("full/a")) (tw-said g "open"))))))

(test a-retired-rule-s-things-stay
  (with-tw-store (g)
    (tw-incident-rules g)
    (tw-fact g "a" "full")
    (graph-db.rules:run-rules g)
    (graph-db.rules:retire-rule g "open")
    (is (null (tw-said g "open")))
    (is (equal '(("full/a" . "a")) (tw-said g "about")))
    (is (equal '("full/a") (tw-things g)))))

(defun tw-rewrite (g name head)
  "The stored rule NAME at version 2, with HEAD."
  (with-transaction ((graph-db::transaction-manager g))
    (let ((c (copy (graph-db.rules:find-rule g name))))
      (setf (graph-db.rules:rule-version c) "2"
            (graph-db.rules:rule-head c) head)
      (save c))))

(test a-rule-rewritten-to-thing-key
  "A new key ends the old conclusion and makes the thing.  The same key
keeps the claim as it stands, unlinked: section 7 leaves that to
LINK-CLAIM-ENDPOINTS."
  (with-tw-store (g)
    (tw-fact g "a" "full")
    (tw-rule g "open" :head (tw-head "open" "nil nil" "\"full/a\""))
    (graph-db.rules:run-rules g)
    (is (null (tw-things g)))
    (tw-rewrite g "open" (tw-head "open"))
    (let ((report (first (graph-db.rules:run-rules g))))
      (is (= 1 (graph-db.rules:rule-report-kept report)))
      (is (= 0 (graph-db.rules:rule-report-made report)))
      (is (null (tw-things g))))
    (tw-rewrite g "open" (tw-head "open" "nil nil"
                                  "(thing-key \"disk\" ?s)"))
    (let ((report (first (graph-db.rules:run-rules g))))
      (is (= 1 (graph-db.rules:rule-report-swept report)))
      (is (= 1 (graph-db.rules:rule-report-made report)))
      (is (equal '(("disk/a")) (tw-said g "open"))))))

(test things-outlive-the-process
  "Closed and opened again: found, not made; and forward rules go on."
  (let ((graph-db::*cache-enabled* nil))
    (multiple-value-bind (g dir) (tw-open-store :graph-db-rules-things)
      (setf *tk-made* '())
      (graph-db.rules:register-thing-maker :tw-items #'tw-maker)
      (unwind-protect
           (let (id)
             (tw-rule g "open")
             (graph-db.rules:enable-forward-rules g)
             (tw-fact g "a" "full")
             (setf id (tw-thing-id g "full/a"))
             (tw-end g "a" "full")
             (close-graph g)
             (setf g (open-graph :graph-db-rules-things dir))
             (graph-db.rules:enable-forward-rules g)
             (tw-fact g "a" "full")
             (tw-fact g "b" "full")
             (is (equalp id (tw-thing-id g "full/a")))
             (is (equal '("full/b" "full/a") *tk-made*))
             (is (equal '(("full/a") ("full/b")) (tw-said g "open")))
             (is-true (run-rules-is-quiet g)))
        (graph-db.rules:unregister-thing-maker :tw-items)
        (ignore-errors (close-graph g))))))

;;; --- a namespace variable as a part -----------------------------------------

(defparameter *tw-ns-body*
  "(claim ?p twp-claim ?ns ?m \"says\" \"tw-items\" ?s)
   (claim-current ?p)")

(test a-namespace-may-be-a-key-part
  "Its wire name is the part, and the same variable may stand as a
namespace of the head; one of three premises lost, and then the rest."
  (with-tw-store (g)
    (graph-db.rules:enable-forward-rules g)
    (tw-rule g "nsk" :head (tw-head "nsk" "?ns ?s" "(thing-key ?ns ?s)")
                     :body *tw-ns-body*)
    (tw-fact g "m1" "says" "a")
    (tw-fact g "m2" "says" "a")
    (tw-fact g "m3" "says" "b")
    (is (equal '(("tw-items/a" . "a") ("tw-items/b" . "b"))
               (tw-said g "nsk")))
    (with-transaction ((graph-db::transaction-manager g))
      (dolist (m '("m1" "m3"))
        (dolist (c (graph-db.spacetime:claims-touching
                    g 'twp-claim :tw-items m :role :subject
                                             :relation "says"))
          (retract-claim c))))
    (is (equal '(("tw-items/a" . "a")) (tw-said g "nsk")))
    (is-true (run-rules-is-quiet g))
    (tw-end g "m2" "says")
    (is (null (tw-said g "nsk")))))

(test a-merging-rule-may-spell-a-namespace
  (with-tw-store (g)
    (tw-rule g "up" :family "twt-claim"
                    :head (tw-head "up" "?ns ?h" "(thing-key ?ns ?s)"
                                   "twt-claim")
                    :body "(claim ?p twt-claim ?ns ?s \"on\"
                                  \"tw-items\" ?h)
                           (claim-current ?p)")
    (tw-fact g "a" "on" "h" (ts 2020 1 1) (ts 2036 1 1))
    (let ((report (first (graph-db.rules:run-rules g))))
      (is (eq :derived (graph-db.rules:rule-report-outcome report)))
      (is (equal '(("tw-items/a" . "h")) (tw-said g "up" 'twt-claim))))))

;;; --- reading its own conclusions, by any claim goal -------------------------

(defun tw-own-refusal (g body)
  "The text a rule \"mk\", of twp-claim, is refused with, or NIL."
  (tk-refusal g :name "mk" :family "twp-claim"
                :head (tw-head "mk" "nil nil" "(thing-key \"x\" ?s)")
                :body body))

(defparameter *tw-full* "(claim ?p twp-claim \"tw-items\" ?s \"full\"
                                nil nil)")
(defparameter *tw-mk* "(claim ?q twp-claim \"tw-items\" ?s \"mk\" nil nil)")

(test a-making-rule-s-own-conclusions-are-found-at-any-nesting
  (with-tw-store (g)
    (is (null (tw-own-refusal g *tw-full*)))
    (dolist (body (list
                   (format nil "(or ~A ~A)" *tw-full* *tw-mk*)
                   (format nil "~A (or (= ?s \"a\") (and ~A))"
                           *tw-full* *tw-mk*)
                   "(claim ?d derivation \"claim\" ?s \"derived-from\"
                           ?n ?k)"
                   (format nil "~A (claim-producer ?q \"rule/mk\")
                                (or ~A (= ?s \"a\"))"
                           *tw-full* *tw-mk*)
                   "(claim-producer ?q \"rule/mk\")
                    (node-slot-value ?q subject-key ?s)"
                   (format nil "(or ~A (claim ?q twp-claim \"tw-items\" ?s
                                              ?r nil nil))" *tw-full*)
                   (format nil "(or ~A (claim ?q ?f \"tw-items\" ?s ?r
                                              nil nil))" *tw-full*)
                   (format nil "(or ~A (claim ?d derivation \"claim\" ?s ?r
                                              ?n ?k))" *tw-full*)))
      (is (search "its own" (tw-own-refusal g body)) "~A" body))
    (is (null (tw-own-refusal
               g (format nil "(or ~A (claim ?q twp-claim \"tw-items\" ?s
                                            \"half\" nil nil))"
                         *tw-full*))))))

(test a-making-rule-s-own-conclusions-are-found-through-another-rule
  (dolist (other `(("full" "twp-claim"
                    ,(format nil "(or ~A (claim ?p twp-claim \"tw-items\"
                                    ?s \"half\" nil nil))" *tw-mk*)
                    ,*tw-full*)
                   ("wide" "twt-claim" ,*tw-mk*
                    "(claim ?p twt-claim \"tw-items\" ?s ?r nil nil)")
                   ("full" "twp-claim"
                    "(claim-producer ?q \"rule/mk\")
                     (node-slot-value ?q subject-key ?s)"
                    ,*tw-full*)
                   ("full" "twp-claim" ,*tw-mk*
                    "(claim-producer ?q \"rule/other\")
                     (node-slot-value ?q subject-key ?s)")))
    (destructuring-bind (relation family body mine) other
      (with-tw-store (g)
        (is (null (tw-own-refusal g mine)) "before: ~A" mine)
        (tw-rule g "other" :family family
                           :head (tw-head relation "nil nil" "?s" family)
                           :body body)
        (is (search "its own" (tw-own-refusal g mine)) "~A" body)))))

(test a-making-rule-s-own-conclusions-are-found-through-a-production
  "By what it declares it writes, its family named or not."
  (dolist (write '("full" ("twp-claim" "full")))
    (with-tw-store (g)
      (setf (gethash "tw-act" graph-db.rules:*production-actions*)
            (constantly nil))
      (unwind-protect
           (progn
             (with-transaction ((graph-db::transaction-manager g))
               (graph-db.rules:make-production
                :graph g :name "act" :version "1" :action "tw-act"
                :body *tw-mk* :writes (list write)))
             (is (search "its own" (tw-own-refusal g *tw-full*)))
             (is (search "its own"
                         (tw-own-refusal
                          g "(claim ?p twp-claim \"tw-items\" ?s \"full\"
                                    nil nil)
                             (or (= ?s \"a\") (claim ?q twp-claim
                                \"tw-items\" ?s ?r nil nil))"))))
        (remhash "tw-act" graph-db.rules:*production-actions*)))))

(test a-loop-elsewhere-does-not-refuse-a-making-rule
  "A recursive rule it reads, and a rule nothing leads back from."
  (with-tw-store (g)
    (tw-rule g "full" :head (tw-head "full" "nil nil" "?s")
                      :body (format nil "(or (claim ?p twp-claim
                         \"tw-items\" ?s \"half\" nil nil) ~A)" *tw-full*))
    (tw-rule g "after" :head (tw-head "after" "nil nil" "?s")
                       :body *tw-mk*)
    (is (null (tw-own-refusal g *tw-full*)))))

;;; --- the smaller ones -------------------------------------------------------

(test a-violation-of-another-class-is-not-a-lost-thing
  "An after-commit hook's own violation, of the same key: the run is not
done again."
  (with-tw-store (g)
    (tw-fact g "a" "full")
    (let* ((calls 0)
           (rule (tw-rule g "open"))
           (graph-db::*after-commit-hooks*
             (append graph-db::*after-commit-hooks*
                     (list (lambda (tx)
                             (declare (ignore tx))
                             (when (and *tk-made*
                                        (= 0 (shiftf calls (1+ calls))))
                               (error
                                'graph-db:unique-constraint-violation
                                :class-name 'tw-other
                                :slot-name '(other-id)
                                :value (list (first *tk-made*))
                                :existing-id (graph-db::gen-id))))))))
      (let ((report (graph-db.rules:run-rule g rule)))
        (is (eq :refused (graph-db.rules:rule-report-outcome report)))
        (is (equal '("full/a") *tk-made*))
        (is (equal '(("full/a")) (tw-said g "open")))))))

(test a-maker-s-own-transaction-refuses-the-run
  "WITH-TRANSACTION never joins the run's: what it makes is committed at
once, whatever becomes of the run."
  (with-tw-store (g)
    (graph-db.rules:register-thing-maker
     :tw-items (lambda (graph namespace key)
                 (declare (ignore namespace))
                 (with-transaction ((graph-db::transaction-manager graph))
                   (make-tw-item :graph graph :item-id key))))
    (tw-fact g "a" "full")
    (let ((report (graph-db.rules:run-rule g (tw-rule g "open"))))
      (is (eq :refused (graph-db.rules:rule-report-outcome report)))
      (is (search "transaction of its own"
                  (princ-to-string
                   (graph-db.rules:rule-report-refusals report)))))))

(test a-head-with-no-relation-hurts-no-other-rule
  "DEF-RULE does not check its text, so such a rule is refused at its own
run, and only there."
  (with-tw-store (g)
    (dolist (head '("(claim ?c twp-claim \"tw-items\" ?s (thing-key \"x\")
                            nil nil)"
                    "(claim ?c twp-claim \"tw-items\" ?s 5 nil nil)"
                    "(claim-current ?p)"))
      (unwind-protect
           (progn
             (graph-db.rules::%register-def-rule
              "bad" :version "1" :family 'twp-claim :head head
              :body *tw-full*)
             (is (null (tw-own-refusal g *tw-full*)) "~A" head))
        (remhash "bad" graph-db.rules::*def-rules*)))))

(test a-value-the-thing-may-not-have-refuses-the-run
  "As a unique key of the thing's class does: the commit is refused under
the maker's tag, and nothing is written."
  (with-tw-store (g)
    (graph-db.rules:register-thing-maker
     :tw-items (lambda (graph namespace key)
                 (declare (ignore namespace))
                 (make-tw-item :graph graph :item-id key
                               :tw-state "old")))
    (tw-fact g "a" "full")
    (let ((report (graph-db.rules:run-rule g (tw-rule g "open"))))
      (is (eq :refused (graph-db.rules:rule-report-outcome report)))
      (is (eq :thing-maker (refusal-tag report)))
      (is (null (tw-said g "open")))
      (is (null (tw-things g))))))

;;; --- a key that is an integer in the body (#10024) --------------------------

(defun ik-standing (g family)
  "The subject keys of FAMILY's current \"counted\" claims, sorted."
  (sort (loop for c in (claims-by-relation g family "counted")
              when (claim-current-p c)
                collect (claim-subject-key c))
        #'string<))

(defun ik-body (n)
  (format nil "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
               (claim-current ?p) (= ?n ~S)" n))

(test an-integer-key-is-re-derived
  "A key is stored as text; the body's value may be the integer it
renders.  One of two supports withdrawn, the conclusion stands; both,
and it ends.  A string of digits is itself, leading zeros and all."
  (dolist (n '(7 -7 "7" "007"))
    (with-rules-graph (g)
      (write-rule g :name "ik" :version "1" :family "rt-claim"
                    :head "(claim ?c rt-claim \"num\" ?n \"counted\"
                                  nil nil)"
                    :body (ik-body n))
      (graph-db.rules:enable-forward-rules g)
      (seed g)
      (let ((key (princ-to-string n)))
        (is (equal (list key) (ik-standing g 'rt-claim)))
        (retract-claim (runs-web-premise g "h2"))
        (is (equal (list key) (ik-standing g 'rt-claim)) "~S" n)
        (is-true (run-rules-is-quiet g))
        (retract-claim (runs-web-premise g "h1"))
        (is (null (ik-standing g 'rt-claim)))))))

(test a-merging-rule-derives-an-integer-key
  "It re-derives every tuple with its head bound, so it concluded
nothing."
  (with-rules-graph (g)
    (union-deploy g "web" "h1" (ts 2020 1 1) (ts 2036 1 1))
    (let ((report
            (graph-db.rules:run-rule
             g (write-rule g :name "ik" :version "1" :family "rtt-claim"
                             :head "(claim ?c rtt-claim \"app\" ?a
                                           \"counted\" \"num\" ?n)"
                             :body (concatenate 'string *union-body*
                                                " (= ?n 7)")))))
      (is (= 1 (graph-db.rules:rule-report-derived report)))
      (is (equal '("web") (ik-standing g 'rtt-claim))))))

(test an-integer-part-of-a-thing-key-is-re-derived
  (with-tw-store (g)
    (graph-db.rules:enable-forward-rules g)
    (tw-rule g "open"
             :head (tw-head "open" "nil nil"
                            "(thing-key \"full\" ?n ?s ?n)")
             :body (concatenate 'string *tw-body* " (= ?n 7)"))
    (tw-fact g "a" "full")
    (tw-fact g "a" "full")
    (is (equal '(("full/7/a/7")) (tw-said g "open")))
    (with-transaction ((graph-db::transaction-manager g))
      (retract-claim (first (graph-db.spacetime:claims-touching
                             g 'twp-claim :tw-items "a"
                             :role :subject :relation "full"))))
    (is (equal '(("full/7/a/7")) (tw-said g "open")))
    (tw-end g "a" "full")
    (is (null (tw-said g "open")))))
