;;;; write-plan.lisp -- what a commit stores, worked out before it takes
;;;; effect, so that an error in the application's code refuses it whole
;;;; (GH #10043).
;;;; docs/superpowers/specs/2026-12-24-atomic-commit-design.md, sec. 4.

(in-package :graph-db)

(defstruct (write-plan (:constructor %make-write-plan (writes)))
  "WRITES are those that take effect; HEADS what the plan changed on their
nodes, for WITHDRAW-PLAN; the rest the steps of each pass of the apply."
  writes
  (heads '())
  (views '())
  (spatial '())
  (unique '())
  (secondary '())
  ;; What %COUNT-PLAN gives.
  (counts '()))

(defun %plan-head (plan write graph)
  "Give the node of WRITE the head it is to have: application code may
read it.  The apply sets the same again."
  (let ((node (node write)))
    (push (list node (revision node) (commit-epoch node) (node-graph node))
          (write-plan-heads plan))
    (setf (revision node)
          (if (typep write 'tx-update)
              (ldb (byte 32 0) (1+ (revision (old-node write))))
              0)
          (commit-epoch node) *commit-epoch*
          (node-graph node) graph)
    (when (typep write 'tx-update)
      (setf (node-graph (old-node write)) graph))
    ;; What cannot be stored signals here; a log file has shown it before.
    (maybe-initialize-bytes node)))

(defun plan-writes (tx graph epoch)
  "Make TX's plan, for GRAPH, and put it on TX.  Every function of the
application that the commit calls is called here, and may signal.  EPOCH is
the next id: with a shared clock, another store may draw it before TX does.
Trap: until the plan is withdrawn or stored, the nodes have their new heads."
  (let* ((*graph* graph)
         (*commit-epoch* epoch)
         (*read-own-writes* t)
         (writes (if (slave-graph-p graph)
                     ;; By the nodes that are stored, not by TX's own.
                     (let ((*read-own-writes* nil))
                       (reconcile-slave-writes
                        (writes tx) (replication-filter graph) graph))
                     (writes tx)))
         (plan (%make-write-plan writes)))
    (setf (write-plan tx) plan)
    (dolist (write writes)
      (%plan-head plan write graph))
    (setf (write-plan-views plan)
          (plan-view-writes writes graph :check-p t)
          (write-plan-spatial plan)
          (planned-steps (apply-tx-writes-to-spatial-index writes graph))
          (write-plan-unique plan)
          (planned-steps (apply-tx-writes-to-unique-indexes writes graph))
          (write-plan-secondary plan)
          (planned-steps (apply-tx-writes-to-secondary-indexes writes graph))
          (write-plan-counts plan)
          (plan-count-writes writes graph))
    plan))

(defun withdraw-plan (plan)
  "Undo what PLAN did to the nodes: its commit does not take effect."
  (loop for (node revision epoch graph) in (write-plan-heads plan)
        do (setf (revision node) revision
                 (commit-epoch node) epoch
                 (node-graph node) graph)))
