;;;; rules/thresholds.lisp -- flip instants and the timers that
;;;; re-evaluate a threshold rule when one passes (forward-rules design
;;;; §5.2, D3; #456).

(in-package #:graph-db.rules)

(defstruct (threshold-timer (:constructor %make-threshold-timer))
  "One scheduled re-evaluation: at INSTANT, the match's premise CLAIMS
re-enter the step as a delta -- +1 for a :GAIN, +1 and -1 for a :LOSS
so the targeted path retracts what no longer holds."
  instant claims direction)

(defun %claim-instant (claim source)
  "CLAIM's instant under SOURCE, a name in *INSTANT-SOURCE-FUNCTORS*,
as a timestamp or NIL -- what the functor of that name answers."
  (flet ((edge (extent which)
           (and extent
                (let ((ts (ecase which
                            (:start (temporal-extent:bound-earliest
                                     (temporal-extent:extent-start extent)))
                            (:end (temporal-extent:bound-latest
                                   (temporal-extent:extent-end extent))))))
                  (and (typep ts 'local-time:timestamp) ts)))))
    (let ((recorded (let ((at (graph-db.spacetime:claim-recorded-at claim)))
                      (and (typep at 'local-time:timestamp) at)))
          (retracted (edge (graph-db.spacetime:claim-transaction-extent
                            claim)
                           :end)))
      (cond ((string= source "CLAIM-RECORDED-AT") recorded)
            ((string= source "CLAIM-RETRACTED-AT") retracted)
            ((string= source "CLAIM-TOUCHED-AT") (or retracted recorded))
            ((string= source "CLAIM-VALID-FROM")
             (edge (graph-db.spacetime:claim-extent claim) :start))
            ((string= source "CLAIM-VALID-TO")
             (edge (graph-db.spacetime:claim-extent claim) :end))
            (t nil)))))

(defun flip-instant (threshold claim)
  "When THRESHOLD (a COMPILED-RULE-THRESHOLDS entry) flips for the
premise CLAIM its source reads: the claim's instant plus the offset,
or NIL when the claim has no such instant."
  (destructuring-bind (goal direction claim-var source offset var)
      threshold
    (declare (ignore goal direction claim-var var))
    (let ((at (%claim-instant claim source)))
      (and at
           (if offset
               (local-time:timestamp+ at
                                      (graph-db::%parse-iso-duration offset)
                                      :nsec)
               at)))))

(defun %goals-without-thresholds (compiled)
  "COMPILED's body minus NOW/1 and the threshold comparisons: what a
match looks like before and after its flip instants."
  (let ((threshold-goals (mapcar #'first
                                 (compiled-rule-thresholds compiled))))
    (remove-if (lambda (g)
                 (or (%engine-goal-p g "NOW" 1)
                     (member g threshold-goals :test #'eq)))
               (compiled-rule-goals compiled))))

(defun %flip-after-instant-p (threshold)
  "True when THRESHOLD flips strictly after its instant, so a run at
that instant still has the flip ahead: a strict gain (INSTANT>), or a
loss that holds through its instant (INSTANT<=, the end
CLAIM-VALID-NOW reads).  GH #535."
  (let ((strict (member (symbol-name (first (first threshold)))
                        '("INSTANT<" "INSTANT>") :test #'string=)))
    (if (eq (second threshold) :gain)
        (and strict t)
        (not strict))))

(defun %flip-ahead-p (threshold at now)
  "True when THRESHOLD's flip at AT is still to come at NOW."
  (or (local-time:timestamp> at now)
      (and (local-time:timestamp= at now)
           (%flip-after-instant-p threshold))))

(defun %schedule-rule (graph state compiled delta)
  "Schedule the timers COMPILED's matches ask for: the threshold-less
body's solutions -- those DELTA reaches when it is given, all of them
otherwise -- each with a flip instant still ahead.  For a sequenced
rule a :LOSS is never scheduled, its flip instant being the end the
run already stores, and without DELTA the body is read as of the
evaluation instant unless a :HISTORY pass runs (derived validity
§8.5).  Its blockers are left out: one may end before the flip, and a
timer that finds its tuple blocked changes nothing (§9).  The trap: a
premise whose validity starts later gets its timer from its own commit
or a history pass (docs/rules.md)."
  (let* ((sequenced (%sequenced-rule-p compiled))
         (now (or graph-db::*evaluation-instant*
                  (graph-db.spacetime::%st-now)))
         (plain (if sequenced
                    (%goals-without-blockers
                     compiled (%goals-without-thresholds compiled))
                    (%goals-without-thresholds compiled)))
         (goals (if (and sequenced (null delta) (not *history-pass*))
                    (%as-of-goals compiled now plain)
                    plain))
         (thresholds (if sequenced
                         (remove :loss
                                 (compiled-rule-thresholds compiled)
                                 :key #'second)
                         (compiled-rule-thresholds compiled)))
         (premise-vars (compiled-rule-premise-vars compiled))
         (vars (remove-duplicates
                (append premise-vars (mapcar #'sixth thresholds))))
         (report (%make-rule-report
                  :rule-name (rule-spec-name (compiled-rule-spec compiled))))
         (goal-lists (if delta
                         (%variants compiled :all-goals t :goals goals)
                         (list goals))))
    (dolist (gl (and thresholds goal-lists))
      (let ((rows (let ((graph-db::*claim-scope* (list graph))
                        (graph-db:*rule-delta* delta))
                    (%solutions compiled graph report gl vars))))
        (dolist (row rows)
          (let ((claims (remove-if-not
                         #'graph-db::node-p
                         (mapcar (lambda (v) (%term-value v row vars))
                                 premise-vars))))
            (dolist (th thresholds)
              (let ((at (graph-db::%instant-arg
                         (%term-value (sixth th) row vars))))
                (when (and at (%flip-ahead-p th at now))
                  (schedule-threshold state at claims
                                      (second th)))))))))))

(defun %schedule-thresholds (graph compiled-rules delta)
  "*THRESHOLD-SCHEDULER*: every threshold rule among COMPILED-RULES
scheduled on GRAPH's forward state, when it has one.  A failure is
recorded on the status, never signalled into the step."
  (let ((state (%forward-state graph)))
    (when state
      (dolist (c compiled-rules)
        (when (compiled-rule-thresholds c)
          (handler-case
              ;; A recursive stratum suspends sequencing, as it
              ;; suspends merging (derived validity §8.6).
              (let ((*merging-suspended*
                      (and (some (lambda (o)
                                   (and (equal (compiled-rule-stratum o)
                                               (compiled-rule-stratum c))
                                        (%compiled-recursive-p o)))
                                 compiled-rules)
                           t)))
                (%schedule-rule graph state c delta))
            (error (e)
              (%note-failure state
                             (rule-spec-name (compiled-rule-spec c))
                             (format nil "scheduling: ~A" e)
                             :tag :scheduling :condition e))))))))

(setf *threshold-scheduler* '%schedule-thresholds)

(defun %timer-key (instant claims direction)
  "The dedupe key of a timer: direction, instant, the premises'
identity keys sorted."
  (list direction (graph-db::%instant-string instant)
        (sort (mapcar #'graph-db.spacetime:claim-identity-key claims)
              #'string<)))

;; A binary min-heap by instant on the TIMER-HEAP's adjustable vector:
;; O(log n) per schedule and per fire, where a list was O(n) each and
;; ENABLE-FORWARD-RULES schedules every pending match at once (final
;; review, finding 4).
(defun %heap-earlier-p (a b)
  (local-time:timestamp< (threshold-timer-instant a)
                         (threshold-timer-instant b)))

(defun %heap-push (heap timer)
  (let ((v (timer-heap-items heap)))
    (vector-push-extend timer v)
    (loop with i = (1- (fill-pointer v))
          while (plusp i)
          do (let ((parent (floor (1- i) 2)))
               (if (%heap-earlier-p (aref v i) (aref v parent))
                   (progn (rotatef (aref v i) (aref v parent))
                          (setf i parent))
                   (return))))))

(defun %heap-peek (heap)
  (let ((v (timer-heap-items heap)))
    (and (plusp (fill-pointer v)) (aref v 0))))

(defun %heap-pop (heap)
  "The earliest timer, removed; NIL when empty."
  (let* ((v (timer-heap-items heap))
         (n (fill-pointer v)))
    (when (plusp n)
      (let ((top (aref v 0))
            (last (vector-pop v)))
        (when (> n 1)
          (setf (aref v 0) last)
          (loop with i = 0
                with count = (fill-pointer v)
                do (let* ((l (+ 1 (* 2 i))) (r (+ 2 (* 2 i))) (m i))
                     (when (and (< l count)
                                (%heap-earlier-p (aref v l) (aref v m)))
                       (setf m l))
                     (when (and (< r count)
                                (%heap-earlier-p (aref v r) (aref v m)))
                       (setf m r))
                     (if (= m i)
                         (return)
                         (progn (rotatef (aref v i) (aref v m))
                                (setf i m))))))
        (remhash (threshold-timer-key top) (timer-heap-keys heap))
        top))))

(defun threshold-timer-key (timer)
  (%timer-key (threshold-timer-instant timer)
              (threshold-timer-claims timer)
              (threshold-timer-direction timer)))

(defun schedule-threshold (state instant claims direction)
  "A timer on STATE at INSTANT for the match CLAIMS, unless one like it
is already pending; starts the state's timer thread if need be.
Returns nothing."
  (bordeaux-threads:with-lock-held ((forward-state-lock state))
    (let* ((heap (or (forward-state-timers state)
                     (setf (forward-state-timers state)
                           (%make-timer-heap))))
           (key (%timer-key instant claims direction)))
      (unless (gethash key (timer-heap-keys heap))
        (setf (gethash key (timer-heap-keys heap)) t)
        (%heap-push heap (%make-threshold-timer :instant instant
                                                :claims claims
                                                :direction direction))
        (%ensure-timer-thread state)
        (bordeaux-threads:condition-notify
         (forward-state-timer-cv state)))))
  (values))

(defun %fire-threshold (state timer)
  "TIMER's match re-enters the step as a delta (spec §5.2): queued,
ON-QUEUE told, and run here unless the caller drains (#467)."
  (let ((delta (make-hash-table :test 'equal))
        (graph (forward-state-graph state)))
    (dolist (c (threshold-timer-claims timer))
      (let ((rel (graph-db.spacetime:claim-relation c)))
        (push (cons c 1) (gethash rel delta))
        (when (eq (threshold-timer-direction timer) :loss)
          (push (cons c -1) (gethash rel delta)))))
    (%queue-delta state delta)
    (unless (%caller-drains-p state)
      (forward-step graph))))

(defun %timer-due-p (instant now)
  "True when NOW is strictly after INSTANT (derived validity §8.4): a
validity extent is closed, so at its last instant the claim still
holds, and a timer that fired then would change nothing and never fire
again."
  (local-time:timestamp> now instant))

(defun %timer-loop (state)
  "The timer thread: sleep until the earliest timer, fire it, repeat;
leaves when TIMER-STOP is set (DISABLE-FORWARD-RULES)."
  (let ((lock (forward-state-lock state))
        (cv (forward-state-timer-cv state)))
    (loop
      (let ((due nil))
        (bordeaux-threads:with-lock-held (lock)
          (loop
            (when (forward-state-timer-stop state)
              (return-from %timer-loop nil))
            (let* ((heap (forward-state-timers state))
                   (next (and heap (%heap-peek heap))))
              (cond ((null next)
                     (bordeaux-threads:condition-wait cv lock))
                    (t
                     (let* ((instant (threshold-timer-instant next))
                            (now (local-time:now))
                            (wait (local-time:timestamp-difference
                                   instant now)))
                       (if (%timer-due-p instant now)
                           (progn (setf due (%heap-pop heap))
                                  (return))
                           (bordeaux-threads:condition-wait
                            cv lock :timeout (max wait 0.001)))))))))
        (when due
          (handler-case (%fire-threshold state due)
            (error (e)
              (%note-failure state :timer (princ-to-string e)
                             :tag :timer :condition e))))))))

(defun %ensure-timer-thread (state)
  "Under STATE's lock: the timer thread, started if none runs."
  (let ((th (forward-state-timer-thread state)))
    (unless (and th (bordeaux-threads:thread-alive-p th))
      (setf (forward-state-timer-stop state) nil
            (forward-state-timer-thread state)
            (bordeaux-threads:make-thread
             (lambda () (%timer-loop state))
             :name "forward timer")))))

(defun %stop-timers (state)
  "Stop STATE's timer thread and drop its timers; waits for the thread
unless called from it.  Returns nothing."
  (let ((th (bordeaux-threads:with-lock-held ((forward-state-lock state))
              (setf (forward-state-timer-stop state) t
                    (forward-state-timers state) nil)
              (bordeaux-threads:condition-notify
               (forward-state-timer-cv state))
              (forward-state-timer-thread state))))
    (when (and th
               (bordeaux-threads:thread-alive-p th)
               (not (eq th (bordeaux-threads:current-thread))))
      (bordeaux-threads:join-thread th))
    (setf (forward-state-timer-thread state) nil))
  (values))
