;;;; Store migration step list, record, and migrate-store (#636).

(in-package #:graph-db)

(defstruct store-migration
  "A declared store migration step (#636, spec 4.1)."
  (name "" :type string)
  (phase :before-serving :type keyword)
  (after nil :type list)
  (before nil :type list)
  (fingerprint nil)
  (pending-p nil)
  (run nil))

(defun %declare-store-migration (name &key (phase :before-serving)
                                        after before fingerprint
                                        pending-p run)
  "Register or replace a store migration step in *STORE-MIGRATIONS*."
  (check-type name string)
  (unless (member phase '(:before-serving :after-serving))
    (error "Invalid store migration phase ~S for ~A" phase name))
  (let ((step (make-store-migration :name name
                                    :phase phase
                                    :after (copy-list after)
                                    :before (copy-list before)
                                    :fingerprint fingerprint
                                    :pending-p pending-p
                                    :run run)))
    (setf (gethash name *store-migrations*) step)
    step))

(defmacro def-store-migration (name &key (phase :before-serving)
                                      after before fingerprint
                                      pending-p run)
  "Declare a store migration step named NAME (spec 4.1)."
  `(%declare-store-migration ,name
                             :phase ,phase
                             :after ,after
                             :before ,before
                             :fingerprint ,fingerprint
                             :pending-p ,pending-p
                             :run ,run))

(defun %sm-phase-rank (step)
  (if (eq (store-migration-phase step) :before-serving) 0 1))

(defun %sm-step< (a b)
  (let ((ra (%sm-phase-rank a))
        (rb (%sm-phase-rank b)))
    (if (= ra rb)
        (string< (store-migration-name a) (store-migration-name b))
        (< ra rb))))

(defun store-migration-order ()
  "Return declared steps in topological order, :BEFORE-SERVING first,
ties broken by name. Signals STORE-MIGRATION-ORDER-ERROR on missing
steps, phase inversions, or cycles (spec 4.1)."
  (let ((steps nil)
        (adj (make-hash-table :test 'equal))
        (indeg (make-hash-table :test 'equal)))
    (maphash (lambda (k v)
               (declare (ignore k))
               (push v steps)
               (setf (gethash (store-migration-name v) indeg) 0))
             *store-migrations*)
    (dolist (s steps)
      (let ((sname (store-migration-name s)))
        (dolist (dep (store-migration-after s))
          (let ((d (gethash dep *store-migrations*)))
            (unless d
              (error 'store-migration-order-error
                     :reason :missing-step :step sname :other dep))
            (when (and (eq (store-migration-phase s) :before-serving)
                       (eq (store-migration-phase d) :after-serving))
              (error 'store-migration-order-error
                     :reason :phase :step sname :other dep))
            (unless (member sname (gethash dep adj) :test #'equal)
              (push sname (gethash dep adj))
              (incf (gethash sname indeg)))))
        (dolist (succ (store-migration-before s))
          (let ((v (gethash succ *store-migrations*)))
            (unless v
              (error 'store-migration-order-error
                     :reason :missing-step :step sname :other succ))
            (when (and (eq (store-migration-phase v) :before-serving)
                       (eq (store-migration-phase s) :after-serving))
              (error 'store-migration-order-error
                     :reason :phase :step succ :other sname))
            (unless (member succ (gethash sname adj) :test #'equal)
              (push succ (gethash sname adj))
              (incf (gethash succ indeg)))))))
    (let ((ready (sort (remove-if-not
                        (lambda (s)
                          (zerop (gethash (store-migration-name s) indeg)))
                        steps)
                       #'%sm-step<))
          (result nil))
      (loop while ready do
        (let ((cur (pop ready)))
          (push cur result)
          (dolist (nxt-name (gethash (store-migration-name cur) adj))
            (let ((d (decf (gethash nxt-name indeg))))
              (when (zerop d)
                (push (gethash nxt-name *store-migrations*) ready)
                (setf ready (sort ready #'%sm-step<)))))))
      (when (< (length result) (length steps))
        (error 'store-migration-order-error :reason :cycle))
      (nreverse result))))

(defun %migrations-record-path (location)
  (merge-pathnames "migrations.sexp"
                   (%directory-pathname location)))

(defun read-store-migration-record (location)
  "Read migrations.sexp at LOCATION, or return an empty record (spec 4.2)."
  (let ((path (%migrations-record-path location)))
    (if (probe-file path)
        (with-open-file (in path :direction :input)
          (with-sidecar-input ()
            (read in)))
        (list :done nil :in-progress nil))))

(defun write-store-migration-record (location record &optional graph)
  "Write RECORD to migrations.sexp at LOCATION via temp+rename (spec
4.2), flushed: no checkpoint holds it, and no restore puts it back.
With GRAPH, the open store there, its commit log is flushed first: the
record never says more than the log holds (GH #10120, decision 4)."
  (let* ((path (%migrations-record-path location))
         (tmp (make-pathname :name "migrations.sexp.tmp" :type nil
                             :defaults path))
         (log (and graph (commit-log graph))))
    (when *tripwire-roots* (%tripwire-check path))
    (when log (commit-log-flush log))
    (with-open-file (out tmp :direction :output
                             :if-exists :supersede
                             :if-does-not-exist :create)
      (with-sidecar-output (:readably nil)
        (prin1 record out)
        (terpri out)
        (finish-output out)))
    (%flush-written (%native-path (merge-pathnames tmp)))
    (%rename-file (merge-pathnames tmp) (merge-pathnames path))
    (%posix-fsync-directory
     (%native-path (uiop:pathname-directory-pathname
                    (merge-pathnames path))))
    record))

(defun %step-fingerprint (step)
  (let ((fn (store-migration-fingerprint step)))
    (when fn (funcall fn))))

(defun store-migration-candidates (location)
  "Return ordered steps not in LOCATION's :DONE at their current fingerprint."
  (let* ((rec (read-store-migration-record location))
         (done (getf rec :done)))
    (remove-if-not
     (lambda (step)
       (let ((entry (assoc (store-migration-name step) done :test #'equal)))
         (or (null entry)
             (not (equal (getf (cdr entry) :fingerprint)
                         (%step-fingerprint step))))))
     (store-migration-order))))

(defun pending-store-migrations (graph &key phase)
  "Return ordered candidates for GRAPH whose PENDING-P is true."
  (remove-if-not
   (lambda (step)
     (and (or (null phase) (eq (store-migration-phase step) phase))
          (funcall (store-migration-pending-p step) graph)))
   (store-migration-candidates (location graph))))

(defun %store-migration-epoch (graph)
  (or (ignore-errors (load-highest-transaction-id graph)) 0))

(defun %record-step-done (location record step counts epoch
                          &optional graph)
  "With GRAPH, the open store at LOCATION, the record is written past
its gate (store-gate.lisp, GH #10119)."
  (let* ((name (store-migration-name step))
         (entry (list name
                      :fingerprint (%step-fingerprint step)
                      :finished (get-universal-time)
                      :epoch epoch
                      :counts counts))
         (done (remove name (getf record :done) :key #'car :test #'equal))
         (new-rec (list :done (append done (list entry))
                        :in-progress (getf record :in-progress))))
    (with-store-gate (graph)
      (write-store-migration-record location new-rec graph))
    new-rec))

(defun %sum-counts (total more)
  "TOTAL plus MORE, two count plists: a RUN called several times reports
each call's counts; the record keeps their sum (spec 4.2)."
  (let ((sum (copy-list total)))
    (loop for (k v) on more by #'cddr
          do (setf (getf sum k)
                   (if (and (numberp v) (numberp (getf sum k)))
                       (+ (getf sum k) v)
                       v)))
    sum))

(defun migrate-store (graph &key phase limit)
  "Run pending store migrations on GRAPH in order (spec 4.4)."
  (when (typep graph 'memory-graph)
    (return-from migrate-store (list :done nil :in-progress nil)))
  (when (and (boundp '*transaction*) *transaction*)
    (error "MIGRATE-STORE cannot run inside an open transaction"))
  (dolist (check *store-migration-preflight-checks*)
    (funcall check graph))
  (let* ((loc (location graph))
         (record (read-store-migration-record loc)))
    (dolist (step (store-migration-candidates loc))
      (when (or (null phase) (eq (store-migration-phase step) phase))
        (handler-case
            (if (not (funcall (store-migration-pending-p step) graph))
                (setf record (%record-step-done
                              loc record step nil
                              (%store-migration-epoch graph) graph))
                (let ((counts nil))
                  (loop
                    (multiple-value-bind (done-p step-counts)
                        ;; No :LIMIT unless given: a RUN keeps its default.
                        (apply (store-migration-run step) graph
                               (when limit (list :limit limit)))
                      (setf counts (%sum-counts counts step-counts))
                      (when done-p (return))))
                  (setf record (%record-step-done
                                loc record step counts
                                (%store-migration-epoch graph) graph))))
          (error (e)
            (error 'store-migration-failed
                   :step (store-migration-name step)
                   :cause e)))))
    ;; Every before-serving step done: a run under way is over, however
    ;; it was started (an :OPEN open, then this).
    (when (and (getf record :in-progress)
               (notany (lambda (step)
                         (eq (store-migration-phase step) :before-serving))
                       (store-migration-candidates loc)))
      (setf record (list :done (getf record :done) :in-progress nil))
      (with-store-gate (graph)
        (write-store-migration-record loc record graph)))
    record))

(defun stamp-store-migration-record (graph)
  "Write migrations.sexp with every declared step done (spec 4.5, #636)."
  (unless (typep graph 'memory-graph)
    (let* ((loc (location graph))
           (epoch (%store-migration-epoch graph))
           (now (get-universal-time))
           (done (mapcar (lambda (step)
                           (list (store-migration-name step)
                                 :fingerprint (%step-fingerprint step)
                                 :finished now
                                 :epoch epoch
                                 :counts nil))
                         (store-migration-order))))
      (with-store-gate (graph)
        (write-store-migration-record
         loc (list :done done :in-progress nil) graph)))))

(defun %set-store-migration-in-progress (location step-name backup-dir)
  "Record :IN-PROGRESS in LOCATION's migrations.sexp (#636)."
  (let ((rec (read-store-migration-record location)))
    (write-store-migration-record
     location
     (list :done (getf rec :done)
           :in-progress (list :step step-name :backup backup-dir)))))

(defun %clear-store-migration-in-progress (location)
  "Clear :IN-PROGRESS in LOCATION's migrations.sexp (#636)."
  (let ((rec (read-store-migration-record location)))
    (write-store-migration-record
     location
     (list :done (getf rec :done) :in-progress nil))))

(defun %directory-empty-p (dir)
  "True when DIR has no files or subdirectories."
  (let ((d (%directory-pathname dir)))
    (and (null (uiop:directory-files d))
         (null (uiop:subdirectories d)))))

(defgeneric resolve-moved-node (graph id)
  (:documentation
   "Return the node that ID was moved to in GRAPH, or NIL (#636, spec 9).")
  (:method (graph id)
    (declare (ignore graph id))
    nil))
