;;;; A transaction's claims cost their number, not its square (GH #658):
;;;; linking an end, the two disjointness validators, and finding a claim
;;;; by its identity key.  Each cost is counted in claims and writes read,
;;;; a busy machine's clock being no judge; each faster answer is held to
;;;; the slow one it replaced.

(in-package #:graph-db/spacetime-test)

(in-suite spacetime-suite)

(defvar *cost-reads* 0
  "Claims whose fields a pass asked for, and writes it walked.")

(macrolet ((counted (reader &rest classes)
             `(progn
                ,@(loop for class in classes
                        collect `(defmethod ,reader :around ((c ,class))
                                   (incf *cost-reads*)
                                   (call-next-method))))))
  (counted claim-producer ct-claim tt-claim)
  (counted claim-subject-key ct-claim tt-claim)
  (counted claim-extent-sexp tt-claim))

(defmethod graph-db::writes :around ((tx graph-db::tx))
  (let ((writes (call-next-method)))
    (incf *cost-reads* (length writes))
    writes))

(defun cost-growth (fn)
  "What (FN 80) reads over what (FN 40) does: about 2 for a cost that
follows the claims written, 4 for one that follows its square."
  (flet ((cost (n)
           (let ((*cost-reads* 0))
             (funcall fn n)
             *cost-reads*)))
    (/ (cost 80) (cost 40) 1.0)))

(defun cost-claim (subject object &rest more)
  (apply #'make-ct-claim-binary
         :subject-namespace :region :subject-key subject
         :relation "touches" :object-namespace :place :object-key object
         (append more (list :producer "p" :standing :observed))))

(defun cost-day (i &optional (hour 0))
  (local-time:timestamp+ (ts 2020 1 1 hour) i :day))

;;; --- linking -------------------------------------------------------------

(test cost-of-linking-follows-the-claims
  "Each claim made walked every write of its transaction for a node its
end might name."
  (with-ee-graph (g)
    (is (> 2.5 (cost-growth
                (lambda (n)
                  (with-transaction ()
                    (dotimes (i n)
                      (let ((key (format nil "~D-~D" n i)))
                        (ee-thing key)
                        (make-ee-claim-unary
                         :subject-namespace :ee-things :subject-key key
                         :relation "seen" :producer "p"
                         :standing :observed))))))))))

(test cost-a-thing-deleted-in-the-transaction-is-not-linked
  "The walk took a create for live though the same transaction had
deleted it; the claim was linked to a node that is not there."
  (with-ee-graph (g)
    (let (claim)
      (with-transaction ()
        (let ((n (ee-thing "gone")))
          (graph-db:mark-deleted n))
        (is (null (source-node g :ee-things "gone")))
        (setf claim (make-ee-claim-unary
                     :subject-namespace :ee-things :subject-key "gone"
                     :relation "seen" :producer "p" :standing :observed)))
      (is (null (graph-db:outgoing-edges claim :edge-type 'subject-of
                                               :include-deleted-p t))))))

(test cost-an-unindexed-source-is-linked-in-its-transaction
  "A source class declared on another store has no identity index here.
A node of it the transaction makes is still found by the claim beside
it, and one it deletes is not."
  (with-ee-graph (g)
    (signals graph-db:query-precondition-error
      (graph-db:index-lookup g 'sn-other-thing '(thing-id) "x"))
    (with-transaction ()
      (let ((n (make-sn-other-thing :thing-id "x" :graph g)))
        (is-true (same-node-p n (source-node g :sn-other-ns "x")))
        (is (null (source-node g :sn-other-ns "y")))
        ;; A key that is no string is no thing's.
        (make-sn-other-thing :thing-id 7 :graph g)
        (is (null (source-node g :sn-other-ns "7")))
        (graph-db:mark-deleted n)
        (is (null (source-node g :sn-other-ns "x")))
        (is (null (graph-db:outgoing-edges
                   (make-ee-claim-unary
                    :subject-namespace :sn-other-ns :subject-key "x"
                    :relation "seen" :producer "p" :standing :observed)
                   :edge-type 'subject-of :include-deleted-p t)))))))

;;; --- the validators ------------------------------------------------------

(test cost-of-the-extent-check-follows-the-claims
  "Dated claims about one subject, each of another object: every one
read all of the subject's claims, and every write once more."
  (with-claim-graph (g)
    (is (> 2.6 (cost-growth
                (lambda (n)
                  (with-transaction ()
                    (dotimes (i n)
                      (%tt-run (format nil "s~D" n) (format nil "o~D" i)
                               (cost-day 0) (cost-day 9))))))))))

(test cost-of-a-long-series-follows-its-runs
  "One base tuple with N runs in one transaction: each run was compared
with every other."
  (with-claim-graph (g)
    (is (> 2.6 (cost-growth
                (lambda (n)
                  (with-transaction ()
                    (dotimes (i n)
                      (%tt-run (format nil "s~D" n) "up"
                               (cost-day i) (cost-day i 12))))))))))

(test cost-of-rewriting-a-series-follows-its-runs
  "Every run of a base tuple retracted and written again a day later in
one transaction.  The retracted ones overlap the new; they must neither
refuse them nor bring back a comparison of every pair."
  (with-claim-graph (g)
    (is (> 2.6 (cost-growth
                (lambda (n)
                  (let ((s (format nil "s~D" n)) (runs '()))
                    (with-transaction ()
                      (dotimes (i n)
                        (push (%tt-run s "up" (cost-day (* 4 i))
                                       (cost-day (+ 2 (* 4 i))))
                              runs)))
                    (with-transaction ()
                      (mapc #'retract-claim runs)
                      (dotimes (i n)
                        (%tt-run s "up" (cost-day (1+ (* 4 i)))
                                 (cost-day (+ 3 (* 4 i)))))))))))))

(test cost-of-the-membership-check-follows-the-claims
  "One membership each for N subjects: each subject walked every write."
  (%mb-with-decl
    (with-claim-graph (g)
      (is (> 2.6 (cost-growth
                  (lambda (n)
                    (with-transaction ()
                      (dotimes (i n)
                        (%mb-member (format nil "~D-~D" n i)
                                    "observation"))))))))))

(defun cost-random-extent (dice)
  "An extent over a few days: an instant or an interval, with exact,
vague or open ends, some of them meeting."
  (flet ((bound (day)
           (case (funcall dice 6)
             (0 (make-bound (cost-day day)
                            (cost-day (+ day (funcall dice 3)))))
             (t (exact-bound (cost-day day))))))
    (let* ((from (funcall dice 12))
           (start (if (zerop (funcall dice 12))
                      (unknown-bound)
                      (bound from)))
           (end (if (zerop (funcall dice 12))
                    (unknown-bound)
                    (bound (+ from 3 (funcall dice 3))))))
      (if (zerop (funcall dice 5))
          (make-instant start)
          (make-interval start end)))))

(defun cost-dice (seed)
  (let ((state seed))
    (lambda (n)
      (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
      (mod (ash state -8) n))))

(test cost-one-pass-agrees-with-every-pair
  "%EXTENTS-ALL-DISJOINT-P is one pass over the extents by start; it may
say yes only when no pair can share an instant, and should then."
  (let ((dice (cost-dice 7)) (yes 0) (wrong '()))
    (dotimes (i 3000)
      (let* ((extents (loop repeat (+ 2 (funcall dice 3))
                            collect (cost-random-extent dice)))
             (pairs (loop for (a . more) on extents
                          always (every (lambda (b) (extents-disjoint-p a b))
                                        more)))
             (pass (graph-db.spacetime::%extents-all-disjoint-p extents)))
        (when pairs (incf yes))
        (unless (eq (and pairs t) (and pass t))
          (push (list pairs pass extents) wrong))))
    (is (null wrong) "~D of 3000 differ; first ~S" (length wrong)
        (first wrong))
    (is (< 100 yes) "the dice give disjoint sets too: ~D" yes)
    ;; An extent that is missing makes no statement.
    (is-false (graph-db.spacetime::%extents-all-disjoint-p
               (list nil (cost-random-extent dice))))))

(test cost-the-extent-check-still-refuses-what-overlaps
  "Stored runs, new ones, one retracted and one deleted in the same
transaction: refused when a run it writes overlaps a live one of its
base tuple, with that one's id, and only then."
  (let ((dice (cost-dice 11)) (refused 0) (passed 0))
    (dotimes (round 25)
      (with-claim-graph (g)
        (let ((stored '()))
          (dotimes (i 3)
            (push (with-transaction ()
                    (%tt-run "s" (if (oddp i) "up" "down")
                             (cost-day (* 10 i)) (cost-day (+ 4 (* 10 i)))))
                  stored))
          (let* ((written '()) (gone nil)
                 (outcome
                   (handler-case
                       (with-transaction ()
                         (when (zerop (funcall dice 2))
                           (setf gone (elt stored (funcall dice 3)))
                           (if (zerop (funcall dice 2))
                               (graph-db:mark-deleted gone)
                               (retract-claim gone)))
                         ;; One over the gone run, if any: it may stand.
                         (when gone
                           (let ((from (bound-earliest
                                        (extent-start
                                         (claim-extent gone)))))
                             (push (%tt-run "s" (claim-object-key gone)
                                            (timestamp+ from 1 :hour)
                                            (timestamp+ from 5 :hour))
                                   written)))
                         (dotimes (i 2)
                           (let ((from (funcall dice 60)))
                             (push (%tt-run "s" (if (zerop (funcall dice 2))
                                                    "up" "down")
                                            (cost-day from)
                                            (cost-day (+ from 3)))
                                   written)))
                         :ok)
                     (extent-disjointness-violation (c) c)
                     (graph-db:unique-constraint-violation () :same-start)))
                 (live (append written (remove gone stored)))
                 (clash (loop for w in written
                              append
                              (loop for c in live
                                    unless (or (eq c w)
                                               (string/=
                                                (claim-object-key c)
                                                (claim-object-key w))
                                               (extents-disjoint-p
                                                (claim-extent c)
                                                (claim-extent w)))
                                      collect (list w c)))))
            (cond ((eq outcome :same-start))
                  ((eq outcome :ok)
                   (incf passed)
                   (is (null clash) "round ~D passed" round))
                  (t
                   (incf refused)
                   (let* ((ids (graph-db.spacetime::edv-conflicting-ids
                                outcome))
                          (want (loop for (w c) in clash
                                      when (equalp (graph-db:id w)
                                                   (first ids))
                                        collect (graph-db:id c))))
                     (is (and want
                              (null (set-exclusive-or
                                     want (rest ids) :test #'equalp)))
                         "round ~D names the runs it overlaps"
                         round))))))))
    (is (and (< 3 refused) (< 3 passed)) "both happen: ~D refused, ~D not"
        refused passed)))

;;; --- a claim by its identity key -----------------------------------------

(test cost-of-an-identity-key-follows-the-claims-it-names
  "One subject and relation with 60 claims, each found by its key: every
lookup read all 60 and rendered each one's key."
  (with-claim-graph (g)
    (let ((keys '()) (*cost-reads* 0))
      (with-transaction ()
        (dotimes (i 60)
          (push (claim-identity-key (cost-claim "s" (format nil "o~D" i)))
                keys)))
      (setf *cost-reads* 0)
      (is (every (lambda (key) (claim-by-identity-key g key)) keys))
      (is (> (* 4 60) *cost-reads*) "~D fields read" *cost-reads*))))

(defun cost-claims-by-scan (g key)
  "What CLAIMS-BY-IDENTITY-KEY answered before: every claim's key read."
  (let ((found '()))
    (dolist (family '(ct-claim tt-claim) found)
      (map-claims
       (lambda (c)
         (when (string= key (claim-identity-key c)) (push c found)))
       g (claim-family family)))))

(defun cost-same-claims-p (as bs)
  (flet ((ids (claims)
           (sort (mapcar (lambda (c) (graph-db:string-id (graph-db:id c)))
                         claims)
                 #'string<)))
    (equal (ids as) (ids bs))))

(test cost-an-identity-key-finds-what-a-scan-does
  "Unary and binary, dated and not, open at the start, retracted, with a
key that is a number or a symbol, a field that needs escaping, and the
transaction's own: made, retracted and deleted in it.  All the claims a
key names, and the one: a current one if any is."
  (with-claim-graph (g)
    (let ((claims '()))
      (flet ((unary (s &rest more)
               (apply #'make-ct-claim-unary
                      :subject-namespace :region :subject-key s
                      :relation "touches" :producer "p"
                      :standing :observed more))
             (check (when)
               (dolist (key (list* "p|:region|none|touches"
                                   "p|:region|none|:place|o|touches"
                                   "p|:region|a|touches|nonsense"
                                   "p|:region|a|touches|((1 2) 3)"
                                   "no key"
                                   (mapcar #'claim-identity-key claims)))
                 (let* ((all (cost-claims-by-scan g key))
                        (one (claim-by-identity-key g key))
                        (current (remove-if-not #'claim-current-p all)))
                   (is (cost-same-claims-p
                        all (claims-by-identity-key g key))
                       "all of ~A, ~A" key when)
                   (is (if all
                           (and one
                                (member (graph-db:id one) (or current all)
                                        :key #'graph-db:id
                                        :test #'equalp))
                           (null one))
                       "the one of ~A, ~A" key when)))))
        (with-transaction ()
          (setf claims
                (list (unary "a") (cost-claim "a" "o") (cost-claim "a" 42)
                      (cost-claim "a" "42") (cost-claim "a" :word)
                      (cost-claim "a|b" "o\\|p") (cost-claim "a" "gone")
                      (%tt-run "a" "up" (cost-day 0) (cost-day 1))
                      (%tt-run "a" "up" (cost-day 2) (cost-day 3))
                      (make-tt-claim-binary
                       :subject-namespace :region :subject-key "open"
                       :relation "in-state" :object-namespace :state
                       :object-key "up" :producer "p" :standing :observed
                       :extent (make-interval (unknown-bound)
                                              (exact-bound (cost-day 1))))
                      (make-tt-claim-unary
                       :subject-namespace :region :subject-key "a"
                       :relation "touches" :producer "p"
                       :standing :observed
                       :extent (exact-interval (cost-day 0)
                                               (cost-day 1))))))
        (check "committed")
        (with-transaction ()
          ;; "42" goes, and 42 of the same key stays the current one.
          (retract-claim (second claims))
          (retract-claim (fourth claims))
          (graph-db:mark-deleted (seventh claims))
          (setf claims (append claims
                               (list (unary "own") (cost-claim "own" "o")
                                     (cost-claim "own" 7)
                                     (%tt-run "own" "up" (cost-day 0)
                                              (cost-day 1)))))
          (check "in the transaction"))
        (check "after it")))))

;;; --- answers the shorter reads must keep --------------------------------

(defun %cost-move (claim &key relation subject)
  "CLAIM, saved under another RELATION or SUBJECT key."
  (let ((c (graph-db:copy claim)))
    (when relation (setf (claim-relation c) relation))
    (when subject (setf (claim-subject-key c) subject))
    (graph-db:save c)))

(test cost-a-run-moved-onto-another-is-refused
  "An update that changes a claim's relation or subject brings it to a
base tuple the store does not file it under yet; a stored run there, one
made beside it, and one moved with it are all its rivals."
  (flet ((put (relation subject from to)
           (%tt-run subject "x" (cost-day from) (cost-day to)
                    :relation relation)))
    (with-claim-graph (g)
      (let (other elsewhere third fourth)
        (with-transaction ()
          (put "in-state" "s" 0 9)
          (setf other (put "other" "s" 5 20)
                elsewhere (put "in-state" "t" 5 20)
                third (put "other" "u" 5 20)
                fourth (put "in-state" "v" 15 30)))
        (signals extent-disjointness-violation
          (with-transaction () (%cost-move other :relation "in-state")))
        (signals extent-disjointness-violation
          (with-transaction () (%cost-move elsewhere :subject "s")))
        (signals extent-disjointness-violation
          (with-transaction ()
            (%cost-move third :relation "in-state")
            (put "in-state" "u" 0 9)))
        (signals extent-disjointness-violation
          (with-transaction ()
            (%cost-move elsewhere :subject "w")
            (%cost-move fourth :subject "w")))
        (is (null (check-extent-disjointness g 'tt-claim)))
        ;; Moved away, a run is no rival where it stood.
        (finishes
          (with-transaction ()
            (%cost-move elsewhere :subject "w")
            (put "in-state" "t" 0 30)))
        (is (null (check-extent-disjointness g 'tt-claim)))))))

(test cost-a-membership-moved-into-a-set-is-counted
  "As above for a declared set: a claim whose relation or subject is
changed joins the set's members of the subject it is moved to."
  (%mb-with-decl
    (with-claim-graph (g)
      (flet ((member-of (subject relation class)
               (make-ct-claim-binary
                :subject-namespace :region :subject-key subject
                :relation relation :object-namespace :classes
                :object-key class :producer "p" :standing :observed)))
        (let (maybe other)
          (with-transaction ()
            (member-of "s" "instance-of" "observation")
            (setf maybe (member-of "s" "maybe" "fortification")
                  other (member-of "t" "instance-of" "fortification")))
          (signals membership-disjointness-violation
            (with-transaction ()
              (%cost-move maybe :relation "instance-of")))
          (signals membership-disjointness-violation
            (with-transaction () (%cost-move other :subject "s")))
          ;; Saved where it stands, a member is still one member.
          (finishes (with-transaction ()
                      (%cost-move other :subject "t")))
          (is (null (check-disjoint-memberships g))))))))

(test cost-an-identity-key-is-matched-as-written
  "A string that reads as a claim's key, but is not the key the claim
has, names nothing."
  (with-claim-graph (g)
    (let (dated plain)
      (with-transaction ()
        (setf dated (%tt-run "s" "x" (cost-day 0) (cost-day 9))
              plain (make-ct-claim-binary
                     :subject-namespace :region :subject-key "s"
                     :relation "has" :object-namespace :state
                     :object-key "a|b" :producer "p"
                     :standing :observed)))
      (dolist (c (list dated plain))
        (let ((key (claim-identity-key c)))
          (is-true (claim-by-identity-key g key))
          (dolist (bad (list (concatenate 'string key "|nil")
                             (concatenate 'string "\\" key)
                             (concatenate 'string key " junk")))
            (is (null (claim-by-identity-key g bad)) "~S" bad)))))))

(test cost-a-claim-is-linked-with-own-writes-off
  "*READ-OWN-WRITES* turns a caller's reads off, not the edge from a claim
to the thing its transaction makes."
  (with-ee-graph (g)
    (let ((claim (with-transaction ()
                   (let ((graph-db:*read-own-writes* nil))
                     (ee-thing "new")
                     (make-ee-claim-unary
                      :subject-namespace :ee-things :subject-key "new"
                      :relation "seen" :producer "p"
                      :standing :observed)))))
      (is (= 1 (length (graph-db:outgoing-edges
                        claim :graph g :edge-type 'subject-of)))))))
