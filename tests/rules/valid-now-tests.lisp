;;;; tests/rules/valid-now-tests.lisp -- claim-valid-now/1
;;;; (derived validity §8.4, #509).

(in-package #:graph-db/rules-test)

(in-suite rules-suite)

(defparameter *valid-now-watch-body*
  "(claim ?p rtt-claim \"app\" ?a \"deployed-on\" \"host\" ?h)
   (claim-current ?p)
   (claim-valid-now ?p)")

(defparameter *valid-now-off-premise-body*
  (concatenate 'string *union-body* " (claim-valid-now ?x)"))

(defparameter *valid-now-nested-body*
  (concatenate 'string *union-body*
               " (not (claim-valid-now ?p))"))

(test valid-now-is-true-inside-the-validity
  "Derived validity §8.4: the goal is the evaluation instant's own
validity test; a claim with no extent never answers."
  (with-rules-graph (g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (union-deploy g "api" "h2" (ts 2026 2 1) (ts 2026 3 31))
    (union-deploy g "db" "h3" (ts 2099 1 1))
    (with-transaction ((graph-db::transaction-manager g))
      (make-rt-claim-binary
       :graph g :subject-namespace :app :subject-key "old"
       :relation "deployed-on" :object-namespace :host
       :object-key "h4" :producer "deploy" :standing :observed))
    (let ((graph-db::*evaluation-instant* (ts 2026 3 1)))
      (is (equal '("api" "web")
                 (sort (select-flat (?a)
                         (claim ?c rtt-claim "app" ?a "deployed-on"
                                ?ons ?h)
                         (claim-valid-now ?c))
                       #'string<))))
    (let ((graph-db::*evaluation-instant* (ts 2026 6 1)))
      (is (equal '("web")
                 (select-flat (?a)
                   (claim ?c rtt-claim "app" ?a "deployed-on" ?ons ?h)
                   (claim-valid-now ?c)))))
    (let ((graph-db::*evaluation-instant* (ts 2026 3 1)))
      (is (null (select-flat (?a)
                  (claim ?c rt-claim "app" ?a "deployed-on" ?ons ?h)
                  (claim-valid-now ?c)))))))

(test valid-now-is-admitted-in-free-text
  "Derived validity §8.4 and §11: unlike now/1, a reader's free text may
say it; it exposes no instant as a fact."
  (with-rules-graph (g)
    (union-deploy g "web" "h1" (ts 2026 2 1))
    (let ((graph-db::*evaluation-instant* (ts 2026 3 1)))
      (multiple-value-bind (columns rows)
          (graph-db.query:run-guarded-prolog
           "(claim ?c rtt-claim \"app\" ?a \"deployed-on\" ?ons ?h)
            (claim-valid-now ?c)"
           g)
        (is (equal '("c" "a" "ons" "h") columns))
        (is (some (lambda (row) (string= "web" (second row))) rows))))))

(test valid-now-compiles-to-a-gain-and-a-loss
  "Derived validity §8.4: the compiler records a gain on the start and a
loss on the end, and binds each through a goal of its own."
  (with-rules-graph (g)
    (let* ((c (graph-db.rules:compile-rule
               g (graph-db.rules::%make-rule-spec
                  :source :def-rule :name "valid-now-watch"
                  :version "1" :family "rtt-claim"
                  :head *union-head*
                  :body (concatenate 'string *union-body*
                                     " (claim-valid-now ?p)"))))
           (thresholds (graph-db.rules:compiled-rule-thresholds c)))
      (is (= 2 (length thresholds)))
      (when (= 2 (length thresholds))
        (let ((from (sixth (first thresholds)))
              (to (sixth (second thresholds))))
          (is (equal '(:gain :loss) (mapcar #'second thresholds)))
          (is (equal '("CLAIM-VALID-FROM" "CLAIM-VALID-TO")
                     (mapcar #'fourth thresholds)))
          (is (every (lambda (th)
                       (eq (third th)
                           (third (first thresholds))))
                     thresholds))
          (is (member (third (first thresholds))
                      (graph-db.rules::compiled-rule-premise-vars c)))
          (is (not (member from
                           (graph-db.rules::compiled-rule-body-vars c))))
          (is (not (member to
                           (graph-db.rules::compiled-rule-body-vars c))))
          (is (member from (graph-db.rules::compiled-rule-vars c)))
          (is (member to (graph-db.rules::compiled-rule-vars c))))))))

(test valid-now-is-refused-off-a-premise
  "Derived validity §8.4: it reads a premise's claim and only a
top-level body goal, both refused at compile."
  (with-rules-graph (g)
    (flet ((valid-now-refusal (body)
             (handler-case
                 (progn
                   (graph-db.rules:compile-rule
                    g (graph-db.rules::%make-rule-spec
                       :source :def-rule :name "valid-now-refused"
                       :version "1" :family "rtt-claim"
                       :head *union-head* :body body))
                   nil)
               (graph-db.rules:rule-compile-error (c) c))))
      (dolist (body (list *valid-now-off-premise-body*
                          *valid-now-nested-body*))
        (let ((c (valid-now-refusal body)))
          (is-true c)
          (when c
            (is (search "claim-valid-now"
                        (graph-db.rules:rule-compile-error-reason c))
                "reason ~S"
                (graph-db.rules:rule-compile-error-reason c))))))))

(test valid-now-a-production-hears-lost-at-a-known-end
  "Derived validity §8.4, §15: a production over the claim hears :added
when its run starts and :lost when its known end passes, by a timer."
  (with-rules-graph (g)
    ;; The timer thread has no dynamic binding of the recorder, so it is
    ;; set rather than bound (as the gain-threshold test reads the store
    ;; instead of an action).
    (setf *fired* '())
    (with-production
        ("valid-now-watch" :version "1" :family rtt-claim
                           :body *valid-now-watch-body*
                           :action (note-firing "valid-now-watch"))
      (graph-db.rules:enable-forward-rules g)
      ;; Three seconds of validity, not one: on a loaded ECL image the
      ;; end passed before the first read below (#533, as #494).
      (let* ((from (local-time:timestamp- (local-time:now) 1 :sec))
             (to (local-time:timestamp+ (local-time:now) 3 :sec)))
        (union-deploy g "web" "h1" from to)
        (is (equal '(:added) (mapcar #'second (fired))))
        (is (eql 1 (getf (graph-db.rules:forward-rules-status g)
                         :timers)))
        (is-true (wait-until
                  (lambda ()
                    (member :lost (mapcar #'second (fired))))
                  6))
        (let ((premise
                (first (claims-touching g 'rtt-claim :app "web"
                                        :role :subject
                                        :relation "deployed-on"
                                        :current t))))
          (is-true (and premise (claim-current-p premise)))
          (when premise
            (is (local-time:timestamp=
                 to
                 (bound-latest
                  (extent-end (claim-extent premise)))))))
        (is-true (run-rules-is-quiet g))))))

(defun valid-now-timers-at (nsec)
  "The timers a first run leaves NSEC nanoseconds from the last
instant of a deployment that ends in an hour."
  (with-rules-graph (g)
    (setf *fired* '())
    (with-production
        ("valid-now-watch" :version "1" :family rtt-claim
                           :body *valid-now-watch-body*
                           :action (note-firing "valid-now-watch"))
      (let ((to (local-time:timestamp+ (local-time:now) 1 :hour)))
        (union-deploy g "web" "h1" (ts 2026 1 1) to)
        (let ((graph-db::*evaluation-instant*
                (local-time:timestamp+ to nsec :nsec)))
          (graph-db.rules:enable-forward-rules g))
        (getf (graph-db.rules:forward-rules-status g) :timers)))))

(test valid-now-a-run-at-the-last-instant-sets-the-timer-for-the-end
  "Derived validity §8.4: validity is closed, so at its last instant a
claim holds and its end is still ahead (GH #535)."
  (is (eql 1 (valid-now-timers-at -1)))
  (is (eql 1 (valid-now-timers-at 0)))
  (is (eql 0 (valid-now-timers-at 1))))

(test valid-now-a-timer-waits-past-its-instant
  "Derived validity §8.4, review focus 5: validity is closed, so a timer
is due only strictly after its instant."
  (let ((instant (ts 2026 1 1)))
    (is-false (graph-db.rules::%timer-due-p instant instant))
    (is-true (graph-db.rules::%timer-due-p
              instant (local-time:timestamp+ instant 1 :nsec)))))
