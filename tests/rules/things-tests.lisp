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
