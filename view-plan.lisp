;;;; view-plan.lisp -- what a commit changes in the views, worked out
;;;; before anything is stored and with no lock of theirs held while the
;;;; application's functions run (GH #10043).
;;;; docs/superpowers/specs/2026-12-24-atomic-commit-design.md, sec. 4.

(in-package :graph-db)

(defstruct (view-plan (:constructor %make-view-plan (view index steps)))
  "VIEW, the INDEX it was planned for, and the STEPS there, for
STORE-PLANNED-STEPS."
  view
  index
  steps)

(defstruct (view-row (:constructor %make-view-row (key id)))
  "A row that is put in, or is GONE-P.  OUT-P: one was taken out under this
key and id, if only for another VALUE."
  key
  id
  value
  gone-p
  out-p)

(defstruct (view-total (:constructor %make-view-total (key)))
  "The total of KEY, some ROWS of which are changed: these, newest first.
ANEW-P: it is worked out from every row, not from the stored total.
STORED: a list of the total that is there, or NIL."
  key
  (rows '())
  (stored '())
  value
  gone-p
  anew-p)

(defstruct (view-change (:constructor %make-view-change (view check-p)))
  "The changed rows of VIEW, while its plan is made.  CHECK-P: refuse an
entry that VIEW cannot hold; only for a commit, which has changed nothing."
  view
  check-p
  (index (view-skip-list view))
  ;; (NUMBER . KEY-HASH-FORM) -> VIEW-ROW; a node's number stands for its id.
  (rows (make-hash-table :test 'equal))
  ;; KEY-HASH-FORM -> VIEW-TOTAL; and these, newest first.
  (by-key (make-hash-table :test 'equal))
  (totals '()))

;;; --- The rows -------------------------------------------------------------

(defun %view-place (view)
  (list :view (view-class-name view) (view-name view)))

(defun %change-row (change number id key value gone-p)
  "Node ID, whose number is NUMBER, now has the row KEY with VALUE, or no
longer has it."
  (when (view-change-check-p change)
    (check-entry-order key (%view-place (view-change-view change))))
  (let* ((form (key-hash-form key))
         (place (cons number form))
         (row (gethash place (view-change-rows change)))
         (total (gethash form (view-change-by-key change))))
    (unless total
      (setf total (%make-view-total key)
            (gethash form (view-change-by-key change)) total)
      (push total (view-change-totals change)))
    (unless row
      (setf row (%make-view-row key id)
            (gethash place (view-change-rows change)) row)
      (push row (view-total-rows total)))
    (setf (view-row-key row) key
          (view-row-value row) value
          (view-row-gone-p row) gone-p)
    (if gone-p
        (setf (view-row-out-p row) t)
        ;; 1 and 1.0 are one key: the total has the last one, as its row.
        (setf (view-total-key total) key))))

(defun %change-node (change number node gone-p)
  "The rows that NODE has in CHANGE's view are put in, or are gone.  The
last value that it yields under a key is the row's."
  (let ((*view-rv* '()))
    (funcall (view-map-fn (view-change-view change)) node)
    (loop for (key value) in (reverse *view-rv*)
          do (%change-row change number (id node) key value gone-p))))

;;; --- What is stored -------------------------------------------------------

(defun %view-as-planned-p (view index graph)
  "False once VIEW is dropped.  The caller holds a lock of its group."
  (let ((group (lookup-view-group (view-class-name view) graph)))
    (and group
         (eq view (gethash (view-name view) (view-group-table group)))
         (eq index (view-skip-list view)))))

(defun %stored-value (index key)
  "A list of the value under KEY, or NIL."
  (let ((node (find-in-skip-list index key)))
    (when node (list (%sn-value node)))))

(defun %stored-rows (view index key)
  "The rows under KEY, each (KEY ID VALUE)."
  ;; The ids of a key run the other way in a :GREATERP view (issue #18).
  (let* ((greaterp-p (eql :greaterp (view-sort-order view)))
         (cursor (make-range-cursor
                  index
                  (list key (if greaterp-p +max-key+ +null-key+))
                  (list key (if greaterp-p +null-key+ +max-key+)))))
    (loop for node = (cursor-next cursor :eoc)
          until (eq node :eoc)
          unless (equalp +null-key+ (second (%sn-key node)))
            collect (list (first (%sn-key node)) (second (%sn-key node))
                          (%sn-value node)))))

(defun %stored-totals (index)
  "The total of each key, each (KEY . TOTAL)."
  (loop with cursor = (make-cursor index)
        for node = (cursor-next cursor :eoc)
        until (eq node :eoc)
        when (equalp +null-key+ (second (%sn-key node)))
          collect (cons (first (%sn-key node)) (%sn-value node))))

;;; --- The totals -----------------------------------------------------------

(defun %total-with (reduce-fn key stored rows)
  "The total at the entry KEY with ROWS added.  STORED is a list of the
total that is there, or NIL."
  (let ((total stored))
    (dolist (row rows (first total))
      (setf total
            (list (if total
                      (funcall reduce-fn
                               (list key (view-row-key row))
                               (list (first total) (view-row-value row)))
                      (view-row-value row)))))))

(defun %work-out-total (total change numbers reading)
  "Set TOTAL's value.  A row that is stored already may have been counted, by
a commit that was killed before it had stored its totals or after (GH
#10039).  READING calls a function on the index, under the view's lock."
  (let* ((view (view-change-view change))
         (key (view-total-key total))
         (form (key-hash-form key))
         (entry (list key +null-key+))
         (rows (reverse (view-total-rows total)))
         (new (remove-if #'view-row-gone-p rows))
         (others '()))
    (funcall
     reading
     (lambda (index)
       (flet ((counted-p (row)
                (or (view-row-out-p row)
                    (find-in-skip-list index (list (view-row-key row)
                                                   (view-row-id row)))))
              (changed-p (row)
                (let ((number (gethash (second row) numbers)))
                  (and number (gethash (cons number form)
                                       (view-change-rows change))))))
         (setf (view-total-stored total) (%stored-value index entry))
         (when (some #'counted-p rows)
           (setf (view-total-anew-p total) t
                 others (delete-if #'changed-p
                                   (%stored-rows view index key)))))))
    (cond ((not (view-total-anew-p total))
           (setf (view-total-value total)
                 (%total-with (view-reduce-fn view) entry
                              (view-total-stored total) new)))
          ((or new others)
           (setf (view-total-value total)
                 (funcall (view-reduce-fn view)
                          (nconc (mapcar #'view-row-key new)
                                 (mapcar #'first others))
                          (nconc (mapcar #'view-row-value new)
                                 (mapcar #'third others)))))
          (t (setf (view-total-gone-p total) t)))))

(defun %work-out-total-of-all (totals change reading)
  "=> the total over all keys, a VIEW-TOTAL, once each of TOTALS is worked
out.  It is gone when no key has rows (GH #10040)."
  (let* ((reduce-fn (view-reduce-fn (view-change-view change)))
         (entry (list +reduce-master-key+ +max-key+))
         (total (%make-view-total +reduce-master-key+))
         (anew-p (some #'view-total-anew-p totals))
         (others '()))
    (funcall reading
             (lambda (index)
               (setf (view-total-stored total) (%stored-value index entry))
               (when anew-p (setf others (%stored-totals index)))))
    (if anew-p
        (let ((all (nconc
                    (loop for total in totals
                          unless (view-total-gone-p total)
                            collect (cons (view-total-key total)
                                          (view-total-value total)))
                    (delete-if (lambda (stored)
                                 (gethash (key-hash-form (car stored))
                                          (view-change-by-key change)))
                               others))))
          (if all
              (setf (view-total-value total)
                    (funcall reduce-fn (mapcar #'car all) (mapcar #'cdr all)))
              (setf (view-total-gone-p total) t)))
        (setf (view-total-value total)
              (%total-with reduce-fn entry (view-total-stored total)
                           (loop for total in totals
                                 append (reverse (view-total-rows total))))))
    total))

;;; --- The plan of a view ---------------------------------------------------

(defun %set-view-entry (index key value &optional stored)
  "STORED, a list of the value that is there, spares searches."
  (when stored (remove-from-skip-list index key (first stored)))
  (or (add-to-skip-list index key value)
      (update-in-skip-list index key value)))

(defun %plan-view (change numbers graph)
  "=> the VIEW-PLAN of CHANGE, or NIL when its view was dropped meanwhile.
Rows come before totals: no total counts a row that is not stored."
  (let* ((view (view-change-view change))
         (index (view-change-index change))
         (totals (reverse (view-change-totals change)))
         (steps '()))
    (labels ((reading (function)
               (with-read-locked-view-group ((view-class-name view) graph)
                 (unless (%view-as-planned-p view index graph)
                   (return-from %plan-view nil))
                 (funcall function index)))
             (put (key value stored)
               (when (view-change-check-p change)
                 (check-index-entry index key value (%view-place view)))
               (push (list '%set-view-entry index key value stored) steps))
             (take-out (key)
               (push (list 'remove-from-skip-list index key) steps))
             (put-total (entry total)
               (if (view-total-gone-p total)
                   (take-out entry)
                   (put entry (view-total-value total)
                        (view-total-stored total)))))
      (dolist (total totals)
        (dolist (row (view-total-rows total))
          (when (view-row-out-p row)
            (take-out (list (view-row-key row) (view-row-id row))))))
      (dolist (total totals)
        (dolist (row (view-total-rows total))
          (unless (view-row-gone-p row)
            (put (list (view-row-key row) (view-row-id row))
                 (view-row-value row) nil))))
      (when (view-reduce-fn view)
        (dolist (total totals)
          (%work-out-total total change numbers #'reading)
          (put-total (list (view-total-key total) +null-key+) total))
        (put-total (list +reduce-master-key+ +max-key+)
                   (%work-out-total-of-all totals change #'reading))))
    (%make-view-plan view index (nreverse steps))))

(defun %plan-view-nodes (pairs graph check-p)
  "The VIEW-PLANs for PAIRS of nodes, (OLD . NEW): the rows of OLD go out and
those of NEW come in.  Either may be NIL.  CHECK-P: as in VIEW-CHANGE."
  (let ((changes '())
        (by-class (make-hash-table :test 'eq))
        (numbers (make-id-table)))
    (labels ((change-of (view)
               (or (find view changes :key #'view-change-view)
                   (progn (compile-view-code view)
                          (first (push (%make-view-change view check-p)
                                       changes)))))
             (changes-of (class)
               (multiple-value-bind (known known-p) (gethash class by-class)
                 (if known-p
                     known
                     (setf (gethash class by-class)
                           (loop for view in (lookup-views graph class)
                                 ;; None until it is rebuilt, in an open.
                                 when (view-skip-list view)
                                   collect (change-of view))))))
             (note-node (node gone-p)
               (let ((number (or (gethash (id node) numbers)
                                 (setf (gethash (id node) numbers)
                                       (hash-table-count numbers)))))
                 (dolist (change (changes-of (class-name (class-of node))))
                   (%change-node change number node gone-p)))))
      (loop for (old . new) in pairs
            do (when old (note-node old t))
               (when new (note-node new nil))))
    (loop for change in (nreverse changes)
          for plan = (and (view-change-totals change)
                          (%plan-view change numbers graph))
          when plan collect plan)))

(defun plan-view-writes (writes graph &key check-p)
  "What WRITES change in GRAPH's views, for STORE-VIEW-PLANS.  Calls the map
and the reduce functions, which may signal.  CHECK-P: as in VIEW-CHANGE."
  (%plan-view-nodes
   (loop for write in writes
         collect (typecase write
                   ;; Not its new node: that can be changed too (GH #10054).
                   (tx-delete (cons (old-node write) nil))
                   (tx-update (cons (old-node write) (node write)))
                   (t (cons nil (node write)))))
   graph check-p))

(defun store-view-plans (plans graph)
  "Store PLANS, each view group's under its write lock.  A view that was
dropped since it was planned is passed by."
  (loop
    (when (null plans) (return))
    (let ((class (view-class-name (view-plan-view (first plans)))))
      (flet ((of-class-p (plan)
               (eq class (view-class-name (view-plan-view plan)))))
        (with-write-locked-view-group (class graph)
          (dolist (plan plans)
            (when (and (of-class-p plan)
                       (%view-as-planned-p (view-plan-view plan)
                                           (view-plan-index plan) graph))
              (store-planned-steps (view-plan-steps plan)))))
        (setf plans (remove-if #'of-class-p plans))))))

(defmethod remove-from-views ((graph graph) (node node))
  "Take NODE's rows out of the views of its class."
  (store-view-plans (%plan-view-nodes (list (cons node nil)) graph nil)
                    graph))
