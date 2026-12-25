;;;; tests/commit-kill.lisp -- the writer and the checker of
;;;; tests/commit-kill.sh (GH #10029): a process is killed before a
;;;; chosen step of a commit, and the next one opens the store.  Not a
;;;; FiveAM test: a kill needs a process of its own.
;;;;
;;;; Environment: CK_MODE, reference, write or check; CK_ROOT, the
;;;; round's directory; CK_STEP, the number of the step, from 1;
;;;; CK_REFERENCE, the file that says how a whole store reads; CK_LEVEL,
;;;; strict, flushed or relaxed, for the store's level (GH #10077).

(in-package :graph-db/test)

(log:config :error)

(defun ck-level ()
  (let ((level (uiop:getenv "CK_LEVEL")))
    (and level (plusp (length level))
         (intern (string-upcase level) :keyword))))

(defparameter *ck-steps-before*
  '((graph-db::plan-writes 1) (graph-db::commit-log-append 1))
  "Those from which a kill leaves nothing of the commit: it takes effect
with the append of its record.")

(defparameter *ck-steps*
  (append *ck-steps-before*
          (and (eq :strict (ck-level)) '((graph-db::commit-log-flush 1)))
          *cs-steps*
          '((graph-db::await-durable 1)))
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
  (multiple-value-bind (outcome now then before) (%cs-run :commit :none nil)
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
  (let ((*graph* (%cs-make :commit (ck-store)))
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
     #'%cs-commit)
    (format t "DONE~%")))

(defun ck-check ()
  "Open the killed store and print one line."
  (destructuring-bind (before after)
      (with-open-file (in (uiop:getenv "CK_REFERENCE"))
        (with-standard-io-syntax (list (read in) (read in))))
    (let* ((g (%cs-open :commit (ck-store)))
           (ids (%lg-ids (graph-db::commit-log g)))
           (mark (graph-db::load-highest-transaction-id g))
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
                            (= mark (first (last ids))))))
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
