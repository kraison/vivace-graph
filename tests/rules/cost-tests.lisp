;;;; A rule run costs its conclusions, not their square (GH #658): goals
;;;; with both of a claim's ends bound.  Counted in fields of claims read,
;;;; not in time, and held to what an unfiled read answers.

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defvar *rc-reads* 0 "Object keys of claims read.")

(macrolet ((counted (&rest classes)
             `(progn
                ,@(loop for class in classes
                        collect `(defmethod graph-db.spacetime:claim-object-key
                                     :around ((c ,class))
                                   (incf *rc-reads*)
                                   (call-next-method))))))
  (counted rt-claim-binary rtt-claim-binary))

(defun rc-growth (fn)
  "What (FN 80) reads over what (FN 40) does, FN returning the reads: 2
for a cost that follows N, 4 for one that follows its square."
  (/ (funcall fn 80) (funcall fn 40) 1.0))

(defun rc-rule (g name family head body)
  (with-transaction ((graph-db::transaction-manager g))
    (graph-db.rules:make-rule :graph g :name name :version "1"
                              :family family :head head :body body)))

(defun rc-run-reads (g rule n)
  "The reads of RULE's first run, which must conclude N things."
  (let ((*rc-reads* 0))
    (is (= n (graph-db.rules:rule-report-derived
              (graph-db.rules:run-rule g rule))))
    *rc-reads*))

(defun rc-join-rule (g &optional (family "rt-claim"))
  "A rule joining one subject's \"has\" and \"wants\" on the object."
  (flet ((goal (var relation)
           (format nil "(claim ~A ~A \"host\" ?h ~S \"app\" ?a)"
                   var family relation)))
    (rc-rule g "rc-join" family (goal "?c" "both")
             (format nil "~A ~A (claim-current ?q)"
                     (goal "?p" "has") (goal "?q" "wants")))))

(defun rc-premises (g n relation &key dated)
  "N claims of one subject under RELATION, in one transaction."
  (with-transaction ((graph-db::transaction-manager g))
    (loop for i below n
          for args = (list :graph g :subject-namespace :host
                           :subject-key "h" :relation relation
                           :object-namespace :app
                           :object-key (format nil "a~D" i)
                           :producer "p" :standing :observed)
          collect (if dated
                      (apply #'make-rtt-claim-binary
                             :extent (interval (ts 2020 1 1) (ts 2036 1 1))
                             args)
                      (apply #'make-rt-claim-binary args)))))

(test rc-a-join-on-both-ends-follows-the-claims
  "One subject with N objects under two relations, joined on the object:
the second goal has both ends bound, and read all N each time."
  (is (> 2.6 (rc-growth
              (lambda (n)
                (with-rules-graph (g)
                  (rc-premises g n "has")
                  (rc-premises g n "wants")
                  (rc-run-reads g (rc-join-rule g) n)))))))

(defun rc-dated-rule (g)
  (rc-rule g "rc-dated" "rtt-claim"
           "(claim ?c rtt-claim \"host\" ?h \"shows\" \"app\" ?a)"
           "(claim ?p rtt-claim \"host\" ?h \"has\" \"app\" ?a)
            (claim-current ?p)"))

(test rc-dated-conclusions-of-one-subject-follow-their-number
  "Each dated conclusion is derived again with its head bound: both ends
of the premise, so each read all N of the subject's claims."
  (is (> 2.6 (rc-growth
              (lambda (n)
                (with-rules-graph (g)
                  (rc-premises g n "has" :dated t)
                  (rc-run-reads g (rc-dated-rule g) n)))))))

(defun rc-solutions (g goal &optional files)
  "GOAL's ?C ids in order, read under FILES, *CLAIM-FILES* or NIL."
  (let ((graph-db::*claim-files* files))
    (loop for (c) in (eval `(select (:graph ,g) (?c) ,goal))
          collect (graph-db:string-id (graph-db:id c)))))

(test rc-a-filed-read-answers-what-a-plain-one-does
  "The same claims in the same order: a string key, one in another case,
none, one that a keyword or a number holds too, a relation bound or not,
unary claims among them, a subject with few claims and one with many.
The goals share their files, and are asked twice: to file and to find."
  (with-rules-graph (g)
    (with-transaction ((graph-db::transaction-manager g))
      (loop for (subject n odd) in '(("few" 3 nil) ("many" 40 nil)
                                     ("mixed" 40 t))
            do (dotimes (i n)
                 (dolist (rel '("has" "wants"))
                   (dolist (producer '("p" "q"))
                     (make-rt-claim-binary
                      :graph g :subject-namespace :host
                      :subject-key subject :relation rel
                      :object-namespace (if (evenp i) :app :ver)
                      :object-key (format nil "a~D" (floor i 2))
                      :producer producer :standing :observed))))
               (make-rt-claim-unary
                :graph g :subject-namespace :host :subject-key subject
                :relation "has" :producer "p" :standing :observed)
               (when odd
                 (dolist (key '(:a1 7))
                   (make-rt-claim-binary
                    :graph g :subject-namespace :host :subject-key subject
                    :relation "has" :object-namespace :app
                    :object-key key :producer "p" :standing :observed)))))
    (let ((found 0) (files (make-hash-table :test 'equal)))
      (dolist (subject '("few" "many" "mixed" "none"))
        (dolist (rel '("has" "wants" ?r))
          (dolist (ons '("app" ?ons))
            (dolist (key '("a1" "A1" "a19" "nope" "7" 7))
              (let* ((goal `(claim ?c rt-claim "host" ,subject ,rel
                                   ,ons ,key))
                     (plain (rc-solutions g goal)))
                (incf found (length plain))
                (is (equal plain (rc-solutions g goal files)) "~S" goal)
                (is (equal plain (rc-solutions g goal files))
                    "again, ~S" goal))))))
      (is (< 50 found) "the goals find claims: ~D" found))))

(test rc-a-run-reads-what-an-earlier-one-wrote
  "What a run files goes with the run: a claim added between two runs, or
retracted, counts in the next."
  (with-rules-graph (g)
    (rc-premises g 20 "has" :dated t)
    (let ((rule (rc-dated-rule g)))
      (rc-run-reads g rule 20)
      (let ((extra (with-transaction ((graph-db::transaction-manager g))
                     (make-rtt-claim-binary
                      :graph g :subject-namespace :host :subject-key "h"
                      :relation "has" :object-namespace :app
                      :object-key "late" :producer "p" :standing :observed
                      :extent (interval (ts 2020 1 1) (ts 2036 1 1))))))
        (is (= 1 (graph-db.rules:rule-report-derived
                  (graph-db.rules:run-rule g rule))))
        (with-transaction ((graph-db::transaction-manager g))
          (graph-db.spacetime:retract-claim extra))
        (is (= 1 (graph-db.rules:rule-report-swept
                  (graph-db.rules:run-rule g rule))))))))

(defun rc-current (g dated)
  (count-if #'graph-db.spacetime:claim-current-p
            (graph-db.spacetime:claims-by-producer
             g (if dated 'rtt-claim 'rt-claim) "rule/rc-join")))

(defun rc-step-reads (n &key dated)
  "The reads of the forward steps that add N conclusions of one subject
and that take them away, each step one transaction, as two values."
  (with-rules-graph (g)
    (rc-premises g n "has" :dated dated)
    (graph-db.rules:run-rule
     g (rc-join-rule g (if dated "rtt-claim" "rt-claim")))
    (graph-db.rules:enable-forward-rules g)
    (let ((wants '()) (added 0) (gone 0))
      (let ((*rc-reads* 0))
        (setf wants (rc-premises g n "wants" :dated dated)
              added *rc-reads*))
      (is (= n (rc-current g dated)))
      (let ((*rc-reads* 0))
        (with-transaction ((graph-db::transaction-manager g))
          (mapc #'graph-db.spacetime:retract-claim wants))
        (setf gone *rc-reads*))
      (is (zerop (rc-current g dated)))
      (values added gone))))

(test rc-a-forward-step-follows-what-it-concludes
  "N conclusions of one subject gained in one step, then lost in one,
undated and dated: each looked its own claim up, and each lost premise,
among all the subject's."
  (dolist (dated '(nil t))
    (multiple-value-bind (added gone) (rc-step-reads 40 :dated dated)
      (multiple-value-bind (added-2 gone-2) (rc-step-reads 80 :dated dated)
        (is (> (* 2.6 added) added-2) "added, dated ~A: ~D ~D"
            dated added added-2)
        (is (> (* 2.6 gone) gone-2) "gone, dated ~A: ~D ~D"
            dated gone gone-2)))))

(test rc-a-step-touches-only-its-own-conclusions
  "Two subjects in one step, one conclusion that another producer has
stated already, and half of the premises lost: what a subject's claims
are filed for belongs to one rule, one subject and one object."
  (dolist (dated '(nil t))
    (with-rules-graph (g)
      (let ((make (if dated #'make-rtt-claim-binary #'make-rt-claim-binary))
            (family (if dated 'rtt-claim 'rt-claim))
            (extent (and dated (list :extent (interval (ts 2020 1 1)
                                                       (ts 2036 1 1))))))
        (labels ((claim (subject relation object producer)
                   (apply make :graph g :subject-namespace :host
                          :subject-key subject :relation relation
                          :object-namespace :app :object-key object
                          :producer producer :standing :observed extent))
                 (add (relation)
                   (with-transaction ((graph-db::transaction-manager g))
                     (loop for s in '("h" "i")
                           nconc (loop for o in '("a" "b" "c" "d")
                                       collect (claim s relation o "p")))))
                 (current (producer)
                   (sort (loop for c in (graph-db.spacetime:claims-by-producer
                                         g family producer)
                               when (graph-db.spacetime:claim-current-p c)
                                 collect (concatenate
                                          'string
                                          (graph-db.spacetime:claim-subject-key
                                           c)
                                          (graph-db.spacetime:claim-object-key
                                           c)))
                         #'string<)))
          (add "has")
          (with-transaction ((graph-db::transaction-manager g))
            (claim "h" "both" "a" "hand"))
          (graph-db.rules:run-rule
           g (rc-join-rule g (string-downcase family)))
          (graph-db.rules:enable-forward-rules g)
          (let ((wants (add "wants")))
            (is (equal '("ha" "hb" "hc" "hd" "ia" "ib" "ic" "id")
                       (current "rule/rc-join")))
            (with-transaction ((graph-db::transaction-manager g))
              (dolist (c wants)
                (when (find (char (graph-db.spacetime:claim-object-key c) 0)
                            "ac")
                  (graph-db.spacetime:retract-claim c))))
            (is (equal '("hb" "hd" "ib" "id") (current "rule/rc-join")))
            (is (equal '("ha") (current "hand")))))))))

(test rc-a-current-claim-stands-before-a-retracted-one
  "Two claims of one key, which a replicated store may hold: the current
one is the conclusion that stands, whichever is read first."
  (with-rules-graph (g)
    (let* ((rule (rc-join-rule g))
           (compiled (graph-db.rules:compile-rule g rule))
           (read #'graph-db.rules::%map-producer-claims)
           (old (first (rc-premises g 1 "both")))
           (new (first (rc-premises g 1 "has"))))
      (with-transaction ((graph-db::transaction-manager g))
        (setf old (graph-db.spacetime:retract-claim old)))
      (unwind-protect
           (dolist (order (list (list old new) (list new old)))
             (setf (fdefinition 'graph-db.rules::%map-producer-claims)
                   (lambda (fn &rest args)
                     (declare (ignore args))
                     (dolist (c order) (funcall fn c "key"))))
             (is (eq new (gethash "key"
                                  (graph-db.rules::%subject-claims-by-key
                                   g compiled '(:host "h" "both"))))))
        (setf (fdefinition 'graph-db.rules::%map-producer-claims) read)))))
