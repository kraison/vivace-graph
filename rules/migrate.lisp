;;;; rules/migrate.lisp -- moving a store's stored derivation records to
;;;; the form the rules layer writes now (GH #636; design
;;;; docs/superpowers/specs/2026-12-17-store-migration-design.md, 6.4).

(in-package #:graph-db.rules)

(defun %old-derivation-records (graph)
  "GRAPH's live DERIVED-FROM records in the old form: binary vertex
claims of the derivation family whose object is in :CLAIM."
  (when (graph-db.spacetime::claim-family-in-store-p 'derivation graph)
    (remove-if-not
     (lambda (r)
       (and (typep r 'graph-db:vertex)
            (not (graph-db:deleted-p r))
            (eq :claim (graph-db.spacetime:claim-object-namespace r))))
     (graph-db.spacetime:claims-by-relation graph 'derivation
                                            "derived-from"))))

(defun %derivation-ends (graph record)
  "The derived claim and the premise RECORD names in GRAPH, current over
retracted, or NIL for one that resolves to nothing."
  (values (graph-db.spacetime:claim-by-identity-key
           graph (graph-db.spacetime:claim-subject-key record))
          (graph-db.spacetime:claim-by-identity-key
           graph (graph-db.spacetime:claim-object-key record))))

(defun %derivation-record-work-p (graph record)
  "True when RECORD has work: a premise elsewhere to re-namespace, or two
ends that resolve.  One whose key resolves to nothing stays (answer 6)."
  (or (graph-db.spacetime:claim-method record)
      (multiple-value-bind (derived premise) (%derivation-ends graph record)
        (and derived premise))))

(defun %derivation-family ()
  (graph-db.spacetime::claim-family 'derivation))

(defun %derivations-pending-p (graph)
  "True when GRAPH holds a derivation record still to move, or a move
left part-way."
  (or (and (graph-db.spacetime::claim-family-in-store-p 'derivation graph)
           (graph-db.spacetime::%unfinished-link-moves
            graph (list (%derivation-family))))
      (some (lambda (r) (%derivation-record-work-p graph r))
            (%old-derivation-records graph))))

(defun move-derivation-records (graph &key (limit 500))
  "The RUN of \"graph-db.rules/derivations\": up to LIMIT old-form
records moved -- a same-store premise's to the DERIVED-FROM edge,
through the claim layer's mover; a premise elsewhere's re-namespaced
to :CLAIM-ELSEWHERE by one new version on the same node.  =>
(values done-p counts)."
  (let ((versions 0) (moved 0) (renamed 0) (stayed 0) (moves '()))
    (when (graph-db.spacetime::claim-family-in-store-p 'derivation graph)
      (let ((unfinished (graph-db.spacetime::%unfinished-link-moves
                         graph (list (%derivation-family)))))
        (when unfinished
          (incf versions (graph-db.spacetime::%write-remaining-versions
                          graph unfinished)))))
    (let ((taken 0) (elsewhere '()))
      (dolist (r (%old-derivation-records graph))
        (when (>= taken limit) (return))
        (cond ((graph-db.spacetime:claim-method r)
               (push r elsewhere) (incf taken))
              (t
               (multiple-value-bind (derived premise)
                   (%derivation-ends graph r)
                 (if (and derived premise)
                     (progn (push (list r derived premise) moves)
                            (incf taken))
                     (incf stayed))))))
      (when elsewhere
        (graph-db:with-transaction (:graph graph)
          (dolist (r elsewhere)
            (let ((copy (graph-db:copy r)))
              (setf (graph-db.spacetime:claim-object-namespace copy)
                    :claim-elsewhere)
              (graph-db:save copy)
              (incf renamed)))))
      (when moves
        (multiple-value-bind (n rehomed v)
            (graph-db.spacetime::%move-vertex-claims graph (nreverse moves))
          (declare (ignore rehomed))
          (incf moved n)
          (incf versions v))))
    ;; As the claim move: the last call, which sees every record that
    ;; stays, reports them.
    (let ((done (not (%derivations-pending-p graph))))
      (values done (list :moved moved :renamed renamed :versions versions
                         :stayed (if done stayed 0))))))

(graph-db:def-store-migration "graph-db.rules/derivations"
  :phase :before-serving
  :after '("graph-db.spacetime/link-claims")
  :pending-p #'%derivations-pending-p
  :run #'move-derivation-records)
