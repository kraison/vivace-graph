;;;; tests/commit-kill.lisp -- the writer and the checker of
;;;; tests/commit-kill.sh (GH #10029): a process is killed before a
;;;; chosen step of a commit, and the next one opens the store.  Not a
;;;; FiveAM test: a kill needs a process of its own.
;;;;
;;;; Environment: CK_MODE, reference, write or check; CK_ROOT, the
;;;; round's directory; CK_STEP, the number of the step, from 1;
;;;; CK_REFERENCE, the file that says how a whole store reads; CK_LEVEL,
;;;; strict, flushed or relaxed, for the store's level (GH #10077);
;;;; CK_ROLE, plain, master, slave, hub or device (GH #10078).  A slave's
;;;; commit is a record from its master, which the writer plays.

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
  (append *ck-steps-before*
          (and (eq :strict (ck-level)) '((graph-db::commit-log-flush 1)))
          ;; A peer records its op between its record and the apply.
          (and (member (ck-role) '(:hub :peer))
               '((graph-db::record-committed-op 1)))
          (if (eq :slave (ck-role)) *ck-slave-steps* *cs-steps*)
          (and (not (eq :slave (ck-role)))
               '((graph-db::await-durable 1))))
  "Before the record is appended, before a strict commit's flush, each
step of the writing, and before the wait for the flush.")

(defun ck-step ()
  (nth (1- (parse-integer (uiop:getenv "CK_STEP"))) *ck-steps*))

(defun ck-wanted ()
  "The state a kill before the step must leave: the commit takes effect with
the name of its log file."
  (if (member (ck-step) *ck-steps-before* :test #'equal) "before" "after"))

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
  "Commit, and stop before the step to be killed there."
  (let* ((*graph* (%cs-make (ck-role) (ck-store)))
         (graph *graph*)
         (step (ck-step))
         (calls 0))
    (%af-call-swapping
     (first step)
     (lambda (old)
       (lambda (&rest arguments)
         (when (= (incf calls) (second step))
           (format t "STOPPED~%")
           (finish-output)
           (loop (sleep 1000)))
         (apply old arguments)))
     (if (eq :slave (ck-role))
         (lambda () (%cs-receive graph))
         #'%cs-commit))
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
               (log-ok (and (= (length ids) (if (equal "after" name) 2 1))
                            (= mark (first (last ids)))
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
