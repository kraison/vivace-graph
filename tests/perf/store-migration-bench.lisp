;;;; The store's migration, timed (GH #636; spec
;;;; docs/superpowers/specs/2026-12-17-store-migration-design.md, 11).
;;;; A synthetic store of claims between things written in the old form,
;;;; vertex claims of a link relation, then moved by the claim move:
;;;; with one version each, and with three.  The old form is written with
;;;; the representation rule off, as the tests do.  Own graph name.

(in-package #:graph-db/perf-test)

(defparameter *sm-graph-name* :graph-db-perf-store-migration)

(eval-when (:load-toplevel :execute)
  (setf (gethash *sm-graph-name* *schema-node-metadata*) nil))

(graph-db.spacetime:def-source sm-thing :graph-db-perf-store-migration
    ((thing-id :initarg :thing-id :accessor sm-thing-id))
  :identity     (:namespace :sm-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "perf fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(graph-db.spacetime:def-claim-classes sm-fact :graph-db-perf-store-migration
  :links t)
(graph-db.spacetime:def-claim-link sm-fact sm-knows
  :graph-db-perf-store-migration)

(defun sm-key (i) (format nil "t-~D" i))

(defun sm-setup (g things claims versions &key (batch 500))
  "THINGS things and CLAIMS old-form claims between them in G, each with
VERSIONS versions, one commit per version depth and batch."
  (let ((i 0))
    (loop while (< i things) do
      (graph-db:with-transaction ()
        (dotimes (k (min batch (- things i)))
          (make-sm-thing :graph g :thing-id (sm-key i))
          (incf i)))))
  (let ((ids (make-array claims))
        (graph-db.spacetime::*representation-checks-off* t))
    (loop for start from 0 below claims by batch do
      (graph-db:with-transaction ()
        (loop for j from start below (min claims (+ start batch)) do
          (setf (aref ids j)
                (graph-db:id
                 (make-sm-fact-binary
                  :graph g :subject-namespace :sm-things
                  :subject-key (sm-key (mod j things))
                  :relation "sm-knows" :object-namespace :sm-things
                  :object-key (sm-key (mod (+ 1 j (floor j things))
                                           things))
                  :producer "sm-bench" :standing :observed))))))
    (loop for v from 1 below versions do
      (loop for start from 0 below claims by batch do
        (graph-db:with-transaction ()
          (loop for j from start below (min claims (+ start batch)) do
            (let ((c (graph-db:copy (graph-db:lookup-vertex (aref ids j)))))
              (setf (graph-db.spacetime:claim-confidence c) (* 0.1d0 v))
              (graph-db:save c))))))))

(defun sm-move (g)
  "The claim move to the end, in its default batches.  => seconds."
  (let ((start (get-internal-real-time)))
    (loop until (graph-db.spacetime:move-link-claims g))
    (/ (- (get-internal-real-time) start)
       internal-time-units-per-second)))

(defun bench-store-migration (&key (things 2000) (claims 20000)
                                   (rounds 3))
  "Claims moved a second, with one version each and with three, ROUNDS
times each, by turns, each on a fresh store.  => a list of
(versions claims seconds rate)."
  (let ((rows '()))
    (dotimes (r rounds)
      (dolist (versions (if (evenp r) '(1 3) '(3 1)))
        (with-temp-directory (dir)
          (let ((g (make-graph *sm-graph-name* (namestring dir)
                               :buffer-pool-size 4000)))
            (unwind-protect
                 (let ((*graph* g))
                   (sm-setup g things claims versions)
                   (let* ((secs (sm-move g))
                          (rate (round claims secs)))
                     (push (list versions claims (float secs) rate) rows)
                     (format t "~&round ~D, ~D version(s): ~D claims in ~
                                ~,1F s, ~D a second~%"
                             (1+ r) versions claims secs rate)))
              (ignore-errors (close-graph g :snapshot-p nil))
              (collect-garbage))))))
    (nreverse rows)))
