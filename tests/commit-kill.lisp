;;;; tests/commit-kill.lisp -- the writer and the checker of
;;;; tests/commit-kill.sh (GH #10029): a process is killed before a
;;;; chosen step of a commit, and the next one opens the store.  Not a
;;;; FiveAM test: a kill needs a process of its own.
;;;;
;;;; Environment: CK_MODE, reference, write or check; CK_ROOT, the
;;;; round's directory; CK_STEP, the number of the step, from 1;
;;;; CK_REFERENCE, the file that says how a whole store reads; CK_LEVEL,
;;;; strict, flushed or relaxed, for the store's level (GH #10077);
;;;; CK_ROLE, plain, master, slave, hub or device (GH #10078), or memory,
;;;; memory-hub or memory-device (GH #10079).  A slave's commit is a
;;;; record from its master, which the writer plays.  With CK_CHECKPOINT
;;;; a memory role's rounds are the steps of a checkpoint that comes
;;;; after the commit.  With CK_RETIRE the store's segments are small and
;;;; it keeps none for a reader that is away, so that its log lets go of
;;;; the fill's record while the commit is under way (GH #10080).

(in-package :graph-db/test)

(log:config :error)

(defun ck-level ()
  (let ((level (uiop:getenv "CK_LEVEL")))
    (and level (plusp (length level))
         (intern (string-upcase level) :keyword))))

(defun ck-role ()
  "The role of the store, as %CS-MAKE takes it."
  (let ((role (uiop:getenv "CK_ROLE")))
    (cond ((or (null role) (zerop (length role)) (equal role "plain"))
           :commit)
          ((equal role "device") :peer)
          (t (intern (string-upcase role) :keyword)))))

(defun ck-checkpoint-p ()
  (plusp (length (uiop:getenv "CK_CHECKPOINT"))))

(defun ck-retire-p ()
  (plusp (length (uiop:getenv "CK_RETIRE"))))

(defun ck-peer-p ()
  (member (ck-role) '(:hub :peer :memory-hub :memory-device)))

(defun ck-apply-steps ()
  "*CS-STEPS* as the role's store has them: a memory graph has no heap,
and only a peer's has a hash table on disk, for the ops it has applied."
  (remove-if (lambda (step)
               (and (%cs-memory-p (ck-role))
                    (member (first step)
                            (list* 'graph-db::finalize-node
                                   'graph-db::archive-node-version
                                   'graph-db::lhash-update
                                   (and (eq :memory (ck-role))
                                        '(graph-db::lhash-insert))))))
             *cs-steps*))

(defparameter *ck-checkpoint-steps*
  (append '((graph-db::commit-log-flush 1)
            (graph-db::write-memory-image 1)
            (graph-db::%rename-file 1))
          (and (eq :memory-device (ck-role))
               '((graph-db::clear-peer-pull-pending 1)))
          '((graph-db::clear-memory-journal 1))
          ;; A log that feeds lets go of what its readers have had, when
          ;; it keeps no size (GH #10080).
          (and (or (eq :memory (ck-role)) (ck-retire-p))
               '((graph-db::commit-log-begin-segment 1)
                 (graph-db::commit-log-retire 1)
                 (graph-db::%delete-file 1))))
  "What a memory graph's checkpoint calls, in its order
(GRAPH-DB::%WRITE-MEMORY-CHECKPOINT).")

(defparameter *ck-steps-before*
  (if (eq :slave (ck-role))
      '((graph-db::commit-log-append 1))
      '((graph-db::plan-writes 1) (graph-db::commit-log-append 1)))
  "Those from which a kill leaves nothing of the commit: it takes effect
with the append of its record.  What a slave receives has no plan.")

(defparameter *ck-slave-steps*
  '((graph-db::prepare-count-pass 1)
    (graph-db::apply-tx-write 1)
    (graph-db::apply-tx-write 2)
    (graph-db::apply-tx-write 4)
    (graph-db::%set-view-entry 1)
    (graph-db::uix-put 1)
    (graph-db::finish-count-pass 1)
    (graph-db::persist-highest-transaction-id 1)
    (graph-db::reap-old-versions 1))
  "Steps of an apply that has no plan: a slave's.")

(defparameter *ck-steps*
  (if (ck-checkpoint-p)
      *ck-checkpoint-steps*
      (append *ck-steps-before*
              (and (eq :strict (ck-level))
                   '((graph-db::commit-log-flush 1)))
              ;; A peer records its op between its record and the apply.
              (and (ck-peer-p)
                   '((graph-db::record-committed-op 1)))
              (if (eq :slave (ck-role)) *ck-slave-steps* (ck-apply-steps))
              (and (not (eq :slave (ck-role)))
                   '((graph-db::await-durable 1)))))
  "Before the record is appended, before a strict commit's flush, each
step of the writing, and before the wait for the flush.  Or the steps of
a checkpoint.")

(defun ck-step ()
  (nth (1- (parse-integer (uiop:getenv "CK_STEP"))) *ck-steps*))

(defun ck-wanted ()
  "The state a kill before the step must leave: the commit takes effect with
the append of its record.  A checkpoint comes after its commit."
  (if (and (not (ck-checkpoint-p))
           (member (ck-step) *ck-steps-before* :test #'equal))
      "before"
      "after"))

(defun ck-store ()
  (concatenate 'string (uiop:getenv "CK_ROOT") "store/"))

(defun ck-ids ()
  "The ids of the fill and of the commit, in a store of the role: every
round's are the same."
  (with-temp-directory (dir)
    (let* ((*graph* (%cs-make (ck-role) (namestring dir)))
           (graph *graph*))
      (unwind-protect
           (let ((fill (graph-db::load-highest-transaction-id graph)))
             (if (eq :slave (ck-role))
                 (%cs-receive graph)
                 (%cs-commit))
             (list fill (graph-db::load-highest-transaction-id graph)))
        (close-graph graph :snapshot-p nil)))))

(defun ck-reference ()
  "Save how the store reads before %CS-COMMIT, and after it and an open,
and the ids of its two records."
  (multiple-value-bind (outcome now then before)
      (%cs-run (ck-role) :none nil)
    (declare (ignore now))
    (assert (eq :ok outcome))
    (assert (not (equal before then)))
    (let ((ids (ck-ids)))
      (assert (apply #'< ids))
      (with-open-file (out (uiop:getenv "CK_REFERENCE") :direction :output)
        (with-standard-io-syntax
          (print before out)
          (print then out)
          (print ids out)))))
  (format t "STEPS ~D~%" (length *ck-steps*)))

(defun ck-let-go (graph)
  "Have GRAPH, filled, keep nothing of its log for a reader that is
away: a master and a hub by their size, a device by an acknowledgement
of what it has."
  (cond ((member (ck-role) '(:master :hub :memory-hub))
         (setf (graph-db::graph-log-keep-size graph) 0))
        ((member (ck-role) '(:peer :memory-device))
         (graph-db::persist-peer-push-ack
          (graph-db::load-highest-transaction-id graph) graph))))

(defun ck-write ()
  "Commit, and stop before the step to be killed there.  With
CK_CHECKPOINT: an image, the commit, and a checkpoint that stops."
  ;; A record to a segment, for the log's thread too.
  (when (ck-retire-p)
    (setf graph-db::*log-segment-size* 100))
  (let* ((*graph* (%cs-make (ck-role) (ck-store)))
         (graph *graph*)
         (step (ck-step))
         (calls 0))
    (when (ck-retire-p)
      (ck-let-go graph))
    (when (ck-checkpoint-p)
      (graph-db::checkpoint-memory-graph graph)
      (%cs-commit)
      ;; A device's hub has the commit too: its segment may go.
      (when (ck-retire-p)
        (ck-let-go graph)))
    (%af-call-swapping
     (first step)
     (lambda (old)
       (lambda (&rest arguments)
         (when (= (incf calls) (second step))
           (format t "STOPPED~%")
           (finish-output)
           (loop (sleep 1000)))
         (apply old arguments)))
     (cond ((ck-checkpoint-p)
            (lambda () (graph-db::checkpoint-memory-graph graph)))
           ((eq :slave (ck-role))
            (lambda () (%cs-receive graph)))
           (t #'%cs-commit)))
    (format t "DONE~%")))

(defun ck-log-as-left ()
  "The ids in the killed store's log, and where it starts, read from a
copy: the store's open lets go of what it holds (GH #10080)."
  (let* ((copy (%lg-copy (concatenate 'string (ck-store) "tx/")))
         (log (graph-db::open-commit-log copy)))
    (unwind-protect
         (values (%lg-ids log) (graph-db::commit-log-starts-above log))
      (graph-db::close-commit-log log)
      (graph-db-test-scratch:delete-scratch-tree copy))))

(defun ck-check ()
  "Open the killed store and print one line."
  (destructuring-bind (before after (fill commit))
      (with-open-file (in (uiop:getenv "CK_REFERENCE"))
        (with-standard-io-syntax (list (read in) (read in) (read in))))
    (let* ((left (multiple-value-list (ck-log-as-left)))
           (g (%cs-open (ck-role) (ck-store)))
           (ids (%lg-ids (graph-db::commit-log g)))
           (mark (graph-db::load-highest-transaction-id g))
           ;; A peer knows each op of its log as applied.
           (ops-ok (or (not (graph-db::peer-graph-p g))
                       (every (lambda (op)
                                (graph-db::op-applied-p g (third op)))
                              (%pf-ops g))))
           (state (prog1 (%cs-state g) (close-graph g :snapshot-p nil))))
      (flet ((differs (from)
               (loop for (way read) on state by #'cddr
                     unless (equal read (getf from way)) collect way)))
        (let* ((name (cond ((null (differs before)) "before")
                           ((null (differs after)) "after")
                           (t "part")))
               ;; The log as the kill left it, against the store: the
               ;; fill's record, and the commit's when it took effect,
               ;; but those at or below its start; the last is the
               ;; mark.  After a checkpoint's kill a record may have
               ;; gone with its segment: none is above the mark.
               (due (if (equal "after" name)
                        (list fill commit)
                        (list fill)))
               (log-ok (and (if (ck-checkpoint-p)
                                (every (lambda (id) (<= id mark)) ids)
                                (and (equal (first left)
                                            (remove-if
                                             (lambda (id)
                                               (<= id (second left)))
                                             due))
                                     (= mark (first (last due)))))
                            ops-ok)))
          (format t "CHECK step=~(~A~):~D state=~A wanted=~A ~
differs=~:[none~;~:*~{~(~A~)~^,~}~] starts-above=~D ~
log=~:[~A-mark-~D~;ok~]~%"
                  (first (ck-step)) (second (ck-step)) name (ck-wanted)
                  (differs (if (equal "before" name) before after))
                  (second left) log-ok (first left) mark))))))

(let ((graph-db::*system-directory*
        (concatenate 'string (uiop:getenv "CK_ROOT") "system/"))
      (*cs-level* (ck-level))
      (mode (uiop:getenv "CK_MODE")))
  (ensure-directories-exist (ck-store))
  (ensure-directories-exist graph-db::*system-directory*)
  (cond ((equal mode "reference") (ck-reference))
        ((equal mode "write") (ck-write))
        (t (ck-check)))
  (finish-output))
(uiop:quit 0)
