;;;; Rule text from Lisp forms (#531): RULE-TEXT, and every place that
;;;; takes a rule's or a production's text taking forms as well.

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *web-hosts-head-form*
  '(claim ?c rt-claim "app" "web" "hosted-on" "host" ?h)
  "*WEB-HOSTS-HEAD* (schema-tests.lisp) as a form.")

(defparameter *web-hosts-body-form*
  '(claim ?p rt-claim "host" ?h "runs" "app" "web")
  "*WEB-HOSTS-BODY* as a form.")

(defparameter *runs-app-body-forms*
  '((claim ?p rt-claim "host" ?h "runs" "app" ?a) (claim-current ?p))
  "*RUNS-APP-BODY* (forward-tests.lisp) as a list of goals.")

;;; RULE-TEXT

(test rule-text-passes-text-through
  (let ((text "(claim ?p rt-claim \"host\" ?h \"up\" nil nil)"))
    (is (eq text (graph-db.rules:rule-text text)))))

(test rule-text-prints-a-goal-as-the-text-it-stands-for
  (is (string= *web-hosts-head*
               (graph-db.rules:rule-text *web-hosts-head-form*)))
  (is (string= *web-hosts-body*
               (graph-db.rules:rule-text *web-hosts-body-form*))))

(test rule-text-joins-a-list-of-goals
  (is (string= *runs-app-body*
               (graph-db.rules:rule-text *runs-app-body-forms*))))

(test rule-text-prints-symbols-without-their-package
  ;; The guard reads the text in a package of its own.
  (is (string= "(foo-bar ?x nil)"
               (graph-db.rules:rule-text (list 'cl-user::foo-bar '?x nil)))))

(test rule-text-prints-strings-numbers-and-a-dotted-tail
  (is (string= "(f \"a\\\"b\" 1 2.5 1/3 (?h . ?t))"
               (graph-db.rules:rule-text
                '(f "a\"b" 1 2.5 1/3 (?h . ?t))))))

(test rule-text-refuses-what-the-guard-could-not-read
  ;; A keyword's colon above all: a namespace is written as a string.
  (signals graph-db.rules:rule-text-error
    (graph-db.rules:rule-text '(claim ?c rt-claim :host ?h "up" nil nil)))
  (signals graph-db.rules:rule-text-error
    (graph-db.rules:rule-text '(f #\a)))
  (signals graph-db.rules:rule-text-error
    (graph-db.rules:rule-text (list 'f (vector 1 2))))
  (signals graph-db.rules:rule-text-error
    (graph-db.rules:rule-text (list 'f '|a b|)))
  (signals graph-db.rules:rule-text-error
    (graph-db.rules:rule-text nil)))

;;; Every place that takes text

(test a-spec-from-forms-is-the-spec-from-text
  (with-rules-graph (g)
    (let* ((spec (graph-db.rules:make-rule-spec
                  :name "web-hosts" :version "1" :family "rt-claim"
                  :head *web-hosts-head-form* :body *web-hosts-body-form*))
           (c (graph-db.rules:compile-rule g spec)))
      (is (string= *web-hosts-head* (graph-db.rules:rule-spec-head spec)))
      (is (string= *web-hosts-body* (graph-db.rules:rule-spec-body spec)))
      (is (string= "hosted-on" (graph-db.rules:compiled-rule-relation c))))))

(test a-def-rule-from-forms-registers-its-text
  (unwind-protect
       (progn
         (graph-db.rules:def-rule "forms-rule" :version "1" :family rt-claim
           :head *web-hosts-head-form* :body *web-hosts-body-form*)
         (let ((spec (graph-db.rules:find-def-rule "forms-rule")))
           (is (string= *web-hosts-head*
                        (graph-db.rules:rule-spec-head spec)))
           (is (string= *web-hosts-body*
                        (graph-db.rules:rule-spec-body spec)))))
    (graph-db.rules:undef-rule "forms-rule")))

(test a-stored-rule-from-forms-stores-its-text
  ;; The commit compiles the stored text, so storing it is the check
  ;; that the text is a rule; a new version takes a form too.
  (with-rules-graph (g)
    (write-rule g :name "web-hosts" :version "1" :family "rt-claim"
                  :head *web-hosts-head-form* :body *web-hosts-body-form*)
    (let ((r (graph-db.rules:find-rule g "web-hosts")))
      (is (string= *web-hosts-head* (graph-db.rules:rule-head r)))
      (is (string= *web-hosts-body* (graph-db.rules:rule-body r)))
      (with-transaction ((graph-db::transaction-manager g))
        (let ((next (graph-db:copy r)))
          (setf (graph-db.rules:rule-version next) "2"
                (graph-db.rules:rule-body next) *runs-app-body-forms*)
          (graph-db:save next))))
    (let ((r (graph-db.rules:find-rule g "web-hosts")))
      (is (string= "2" (graph-db.rules:rule-version r)))
      (is (string= *runs-app-body* (graph-db.rules:rule-body r))))))

(test a-def-production-from-forms-registers-its-text
  (with-production ("forms-production" :version "1" :family rt-claim
                    :body *runs-app-body-forms*
                    :action (lambda (e m) (list e m)))
    (is (string= *runs-app-body*
                 (graph-db.rules:rule-spec-body
                  (graph-db.rules:find-def-production
                   "forms-production"))))))

(test a-stored-production-from-forms-stores-its-text
  (with-rules-graph (g)
    (setf (gethash "forms-action" graph-db.rules:*production-actions*)
          (lambda (e m) (list e m)))
    (unwind-protect
         (progn
           (with-transaction ((graph-db::transaction-manager g))
             (graph-db.rules:make-production
              :graph g :name "forms-stored" :version "1" :family "rt-claim"
              :body *runs-app-body-forms* :salience 0 :writes '()
              :action "forms-action"))
           (is (string= *runs-app-body*
                        (graph-db.rules:production-body
                         (graph-db.rules:find-production g
                                                         "forms-stored")))))
      (remhash "forms-action" graph-db.rules:*production-actions*))))
