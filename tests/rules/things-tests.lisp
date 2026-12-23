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
