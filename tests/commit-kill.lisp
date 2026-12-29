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
;;;; after the commit.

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
          ;; A log that feeds keeps its segments (GH #10080).
          (and (eq :memory (ck-role))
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

(defun ck-reference ()
  "Save how the store reads before %CS-COMMIT, and after it and an open."
  (multiple-value-bind (outcome now then before)
      (%cs-run (ck-role) :none nil)
    (declare (ignore now))
    (assert (eq :ok outcome))
    (assert (not (equal before then)))
    (with-open-file (out (uiop:getenv "CK_REFERENCE") :direction :output)
      (with-standard-io-syntax
        (print before out)
        (print then out))))
  (format t "STEPS ~D~%" (length *ck-steps*)))

(defun ck-write ()
  "Commit, and stop before the step to be killed there.  With
CK_CHECKPOINT: an image, the commit, and a checkpoint that stops."
  (let* ((*graph* (%cs-make (ck-role) (ck-store)))
         (graph *graph*)
         (step (ck-step))
         (calls 0))
    (when (ck-checkpoint-p)
      (graph-db::checkpoint-memory-graph graph)
      (%cs-commit))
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

(defun ck-check ()
  "Open the killed store and print one line."
  (destructuring-bind (before after)
      (with-open-file (in (uiop:getenv "CK_REFERENCE"))
        (with-standard-io-syntax (list (read in) (read in))))
    (let* ((g (%cs-open (ck-role) (ck-store)))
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
               ;; The log against the store: the fill's record, and the
               ;; commit's when it took effect; the last is the mark.
               ;; After a checkpoint's kill a record may have gone with
               ;; its segment: none is above the mark.
               (log-ok (and (if (ck-checkpoint-p)
                                (every (lambda (id) (<= id mark)) ids)
                                (and (= (length ids)
                                        (if (equal "after" name) 2 1))
                                     (= mark (first (last ids)))))
                            ops-ok)))
          (format t "CHECK step=~(~A~):~D state=~A wanted=~A ~
differs=~:[none~;~:*~{~(~A~)~^,~}~] log=~:[~A-mark-~D~;ok~]~%"
                  (first (ck-step)) (second (ck-step)) name (ck-wanted)
                  (differs (if (equal "before" name) before after))
                  log-ok ids mark))))))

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
