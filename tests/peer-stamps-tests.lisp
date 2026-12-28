;;;; tests/peer-stamps-tests.lisp -- a peer's field stamps and node origins
;;;; after a kill (GH #10041).
;;;;
;;;; They were written at a clean close alone.  A kill is made here as in
;;;; peer-recovery-tests, whose %PK- helpers these are: the peer's files are
;;;; put back, once it is closed, as the kill would have left them.

(in-package #:graph-db/test)

(def-suite peer-stamps-suite
  :description "The field stamps and node origins of a killed peer."
  :in graph-db-suite)

(in-suite peer-stamps-suite)

(defun %ps-table (table)
  "TABLE's entries by id, each alist of stamps in the order of its slots."
  (sort (loop for id being the hash-keys of table using (hash-value value)
              collect (cons (graph-db::peer-id->hex id)
                            (if (consp value)
                                (sort (copy-list value) #'string< :key #'car)
                                value)))
        #'string< :key #'car))

(defun %ps-state (g)
  (list (%ps-table (graph-db::field-stamps g))
        (%ps-table (graph-db::node-origins g))))

(defun %ps-logs (g)
  "Those of G's two logs that are there."
  (remove-if-not #'probe-file (list (graph-db::field-stamps-log g)
                                    (graph-db::node-origins-log g))))

(defun %ps-check-kill (role memory-p fun &optional (check #'identity))
  "Call FUN on a peer, kill that, and find what FUN left at the next open,
where CHECK is called too."
  (%rl-with-store (path)
    (let ((state nil) (put-back nil))
      (%rl-with-graph (g (%pk-make path role memory-p))
        (funcall fun g)
        (setf state (%ps-state g)
              put-back (%pk-left g)))
      (funcall put-back)
      (unless memory-p (%oh-leave-marker path))
      (%rl-with-graph (g (%pk-open path role memory-p))
        (is (equalp state (%ps-state g)) "~(~A~), memory ~A" role memory-p)
        (funcall check g))
      state)))

(defun %ps-edit (id note)
  (with-transaction ()
    (let ((user (copy (lookup-vertex id))))
      (setf (pu-note user) note)
      (save user))))

(test a-killed-peer-keeps-the-stamps-of-its-own-edits
  (dolist (role '(:hub :device))
    (dolist (memory-p '(nil t))
      (destructuring-bind (stamps origins)
          (%ps-check-kill role memory-p
                          (lambda (g)
                            (declare (ignore g))
                            (let ((user (%pk-commit "one")))
                              (%ps-edit (id user) "a")
                              (%ps-edit (id user) "b"))))
        (is (= 1 (length stamps)))
        (is (= 3 (cadr (assoc :note (rest (first stamps)))))
            "that of the last edit")
        (is (equalp (list *pu-dev-origin*) (mapcar #'cdr origins)))))))

(test a-killed-hub-keeps-a-later-edit-from-an-older-one
  "The defect as it was found: the older edit took its place."
  (%rl-with-store (path)
    (let ((id nil) (put-back nil))
      (%rl-with-graph (g (%pk-policy-hub path))
        (setf id (id (with-transaction () (make-g-person :name "P" :age 1))))
        (loop for age from 2 to 5
              do (with-transaction ()
                   (let ((person (copy (lookup-vertex id))))
                     (setf (slot-value person 'age) age)
                     (save person))))
        (setf put-back (%pk-left g)))
      (funcall put-back)
      (%oh-leave-marker path)
      (%rl-with-graph (g (%pk-policy-hub path :if-not-closed :recover))
        (graph-db::rehome-authored-op
         g (make-authored-op (lookup-vertex id)
                             '((:name . "P") (:age . 1))
                             '((:name . "P") (:age . 50))
                             2 *pk-author*))
        (is (= 5 (slot-value (lookup-vertex id) 'age)))))))

(defun %ps-merge (g)
  "Re-home an op on the hub G whose NAME wins and whose AGE loses.  => the
person's id"
  (let* ((person (with-transaction () (make-g-person :name "SAFE" :age 5)))
         (id (id person)))
    (graph-db::set-node-field-stamp g id :age 20 *pu-dev-origin*)
    (lambda ()
      (graph-db::rehome-authored-op
       g (make-authored-op (lookup-vertex id)
                           '((:name . "SAFE") (:age . 5))
                           '((:name . "DANGER") (:age . 9))
                           10 *pk-author*))
      id)))

(defun %ps-check-killed-merge (name)
  "Kill a hub in NAME while it re-homes %PS-MERGE's op, and check the
stamps its next open has."
  (%rl-with-store (path)
    (let ((put-back nil) (state nil))
      (%rl-with-graph (g (%pk-policy-hub path))
        (setf put-back (%pk-kill-in g name (constantly t) (%ps-merge g))))
      (is-true put-back "~(~A~) is called" name)
      (when put-back
        (funcall put-back)
        (%oh-leave-marker path)
        (%rl-with-graph (g (%pk-policy-hub path :if-not-closed :recover))
          (setf state (first (%ps-state g)))
          (is (= 1 (length state)))
          (is (equalp `((:age 20 . ,*pu-dev-origin*)
                        (:name 10 . ,*pk-author*))
                      (rest (first state)))
              "killed in ~(~A~)" name))))))

(test a-hub-killed-in-a-merge-has-its-stamps
  "Killed with the op's record in the log and nothing else of it; before
its stamps are made; before they are logged; and before it is known as
applied.  They are the merge's: the field that lost keeps its own."
  (dolist (name '(graph-db::record-committed-op
                  graph-db::apply-stamp-changes
                  graph-db::append-to-peer-log graph-db::record-applied-op))
    (%ps-check-killed-merge name)))

(test a-hub-of-the-files-engine-killed-in-a-merge-has-its-stamps
  "As above, with the op committed and not in that engine's feed first."
  (let ((*pk-files-p* t))
    (dolist (name '(graph-db::log-transaction graph-db::apply-stamp-changes
                    graph-db::append-to-peer-log
                    graph-db::record-applied-op))
      (%ps-check-killed-merge name))))

(test a-killed-device-keeps-the-stamps-of-what-it-pulled
  "No .txn file has them.  Then the hub ships the node as it is, and the
stamps that go stay gone."
  (dolist (memory-p '(nil t))
    (flet ((pull (g)
             (graph-db::apply-peer-authored-op g (%pk-rehomed g "pulled"))))
      (destructuring-bind (stamps origins)
          (%ps-check-kill :device memory-p #'pull)
        (is (equalp `((:code 40 . ,*pk-author*)) (rest (first stamps))))
        (is (equalp (list *pk-author*) (mapcar #'cdr origins))))
      (destructuring-bind (stamps origins)
          (%ps-check-kill
           :device memory-p
           (lambda (g)
             (pull g)
             (let ((node (first (map-vertices #'identity g :collect-p t
                                                           :vertex-type
                                                           'pu-user))))
               (graph-db::apply-peer-create-writes
                g 9001
                (list (make-instance 'graph-db::tx-create
                                     :node (copy node)))
                *pk-author*))))
        (is (null stamps))
        (is (= 1 (length origins)))))))

(test a-killed-device-has-nothing-of-a-node-it-purged
  (is (equal '(() ())
             (%ps-check-kill
              :device nil
              (lambda (g)
                (graph-db::apply-peer-authored-op g (%pk-rehomed g "pulled"))
                (is (= 2 (length (%ps-logs g))))
                (graph-db::apply-peer-purge
                 g (map-vertices #'id g :collect-p t
                                        :vertex-type 'pu-user)))))))

(test a-pull-cut-before-the-indexes-is-keyed-by-its-author
  "The repair keyed the node as this device's own, and the device could not
use the code itself."
  (%rl-with-store (path)
    (let ((put-back nil))
      (%rl-with-graph (g (%pk-make path :device nil))
        (let ((op (%pk-rehomed g "taken")))
          (setf put-back
                (%pk-kill-in g 'graph-db::apply-pulled-writes-to-indexes
                             (constantly t)
                             (lambda ()
                               (graph-db::apply-peer-authored-op g op))))))
      (is-true put-back)
      (funcall put-back)
      (%oh-leave-marker path)
      (%rl-with-graph (g (%pk-open path :device nil))
        (is (equal '("taken") (%pk-codes g)))
        (finishes (%pk-commit "taken"))))))

(test a-plain-graph-knows-a-killed-peers-store-by-its-log
  "The kill came before a first close wrote node-origins.dat.  A plain
graph keys CODE by an author of its own, so it leaves no unique sidecar:
the next open as a peer builds that index again."
  (%rl-with-store (path)
    (let ((put-back nil))
      (%rl-with-graph (g (%pk-make path :device nil))
        (graph-db::apply-peer-authored-op g (%pk-rehomed g "taken"))
        (setf put-back (%pk-left g)))
      (funcall put-back)
      (%oh-leave-marker path)
      (is-false (probe-file (merge-pathnames "node-origins.dat" path)))
      (%rl-with-graph (g (open-graph *pu-graph-name* path
                                     :buffer-pool-size 1000
                                     :if-not-closed :recover)))
      (is-false (probe-file (graph-db::unique-index-root-file path))))))

;;; --- The logs --------------------------------------------------------------

(test a-clean-close-folds-the-logs
  (%rl-with-store (path)
    (let ((state nil))
      (%rl-with-graph (g (%pk-make path :hub nil))
        (is (null (%ps-logs g)))
        (%pk-commit "one")
        (is (= 2 (length (%ps-logs g))))
        (setf state (%ps-state g)))
      (%rl-with-graph (g (%pk-open path :hub nil))
        (is (null (%ps-logs g)))
        (is (equalp state (%ps-state g)))))))

(test a-stamps-log-cut-anywhere-is-read-to-the-cut
  "Every octet of three changes.  What is logged after the open is read by
the next one."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :hub nil))
      (let ((log (graph-db::field-stamps-log g))
            (ends (list 0))
            (wrong '()))
        (loop for n from 1 to 3
              do (graph-db::set-node-field-stamp g (id16 n) :code n (id16 9))
                 (push (length (%rl-octets log)) ends))
        (let ((all (%rl-octets log)))
          (loop for cut from 0 to (length all)
                for whole = (count-if (lambda (end) (<= 1 end cut)) ends)
                do (%sv-write-file log (subseq all 0 cut))
                   (graph-db::load-field-stamps g)
                   (let ((first-count
                           (hash-table-count (graph-db::field-stamps g))))
                     (graph-db::set-node-field-stamp g (id16 7) :code 7 nil)
                     (graph-db::load-field-stamps g)
                     (unless (and (= whole first-count)
                                  (equal '(7 nil)
                                         (multiple-value-list
                                          (graph-db::node-field-stamp
                                           g (id16 7) :code)))
                                  (= (1+ whole)
                                     (hash-table-count
                                      (graph-db::field-stamps g))))
                       (push cut wrong)))))
        (is (null wrong) "cut at ~A" wrong)))))

(defun %ps-with-full-disk (fun)
  "Call FUN while a log takes only 10 octets of a record."
  (let ((write (fdefinition 'graph-db::%posix-write-octets)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%posix-write-octets)
                 (lambda (fd octets)
                   (funcall write fd (subseq octets 0 10))
                   (error '%rl-disk-full)))
           (funcall fun))
      (setf (fdefinition 'graph-db::%posix-write-octets) write))))

(test a-change-that-cannot-be-logged-is-written-with-the-next
  "Nothing is signalled, as its op is committed; and no part of its record
stays in the log."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :hub nil))
      (flet ((both (n)
               (graph-db::set-node-field-stamp g (id16 n) :code n (id16 n))
               (graph-db::set-node-origin g (id16 n) (id16 n)))
             (sizes ()
               (mapcar (lambda (log) (length (%rl-octets log)))
                       (%ps-logs g)))
             (reload ()
               (graph-db::load-field-stamps g)
               (graph-db::load-node-origins g)))
        (both 1)
        (let ((before (sizes)))
          (finishes (%ps-with-full-disk (lambda () (both 2))))
          (is (equal before (sizes))))
        (is-true (graph-db::peer-log-unlogged-p
                  (graph-db::field-stamps-journal g)))
        (is-true (graph-db::peer-log-unlogged-p
                  (graph-db::node-origins-journal g)))
        (both 3)
        (is (null (%ps-logs g)) "the tables were written whole")
        (both 4)
        (is (= 2 (length (%ps-logs g))) "and are logged again")
        (let ((state (%ps-state g)))
          (is (= 4 (length (first state)) (length (second state))))
          (reload)
          (is (equalp state (%ps-state g))))))))

(test a-peers-logs-are-closed-with-it
  "After a clean close, and after a close that could not write the
tables whole."
  (dolist (fail-p '(nil t))
    (%rl-with-store (path)
      (let ((g (%pk-make path :hub nil)) (logs nil))
        (let ((*graph* g))
          (%pk-commit "one")
          (setf logs (list (graph-db::field-stamps-journal g)
                           (graph-db::node-origins-journal g)))
          (is (every #'graph-db::peer-log-fd logs))
          (flet ((shut () (close-graph g :snapshot-p nil)))
            (if fail-p
                (%pk-fail-rename
                 "field-stamps"
                 (lambda ()
                   (%pk-fail-rename
                    "node-origins"
                    ;; Which such a close says since GH #10021.
                    (lambda () (signals close-lost-writes-error (shut))))))
                (shut))))
        (is (notany #'graph-db::peer-log-fd logs) "failing ~A" fail-p)
        (is (eq fail-p (and (%ps-logs g) t)))))))

(test a-long-log-is-folded
  "Once it is past the limit and larger than the table's own file."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :hub nil))
      (flet ((stamp (n)
               (graph-db::set-node-field-stamp g (id16 n) :code n (id16 n)))
             (log-p () (and (%ps-logs g) t)))
        (let ((graph-db::*peer-log-limit* 0))
          (stamp 1)
          (is-false (log-p) "larger than no file")
          (stamp 2)
          (is-true (log-p) "smaller than the file")
          (loop for n from 3 to 20 while (log-p) do (stamp n))
          (is-false (log-p)))
        (stamp 21)
        (is-true (log-p) "short of the limit"))
      (let ((state (%ps-state g)))
        (graph-db::load-field-stamps g)
        (is (equalp state (%ps-state g)))))))

(test a-hub-with-no-origin-id-keeps-its-origins
  "Its own nodes' is :GRAPH, which its close could not write, nor any
other origin with it."
  (%rl-with-store (path)
    (flet ((hub (make &rest args)
             (apply make *pu-graph-name* path :buffer-pool-size 1000
                    :peer-role :hub :replication-key "k"
                    :replication-port 0 args)))
      (let ((origins nil) (put-back nil))
        (%rl-with-graph (g (hub #'make-graph))
          (%pk-commit "one")
          (graph-db::rehome-authored-op g (%pk-rehomed g "two"))
          (setf origins (second (%ps-state g))))
        (is (= 2 (length origins)))
        (is (member :graph origins :key #'cdr))
        (%rl-with-graph (g (hub #'open-graph))
          (is (equalp origins (second (%ps-state g))) "after a close")
          (is (null (%ps-logs g)) "which wrote them whole")
          (%pk-commit "three")
          (setf origins (second (%ps-state g))
                put-back (%pk-left g)))
        (funcall put-back)
        (%oh-leave-marker path)
        (%rl-with-graph (g (hub #'open-graph :if-not-closed :recover))
          (is (equalp origins (second (%ps-state g))) "after a kill"))))))

(test a-killed-peers-logs-go-with-its-sidecars
  "MIGRATE-GRAPH's copy of them."
  (%rl-with-store (path)
    (%rl-with-store (new)
      (%rl-with-graph (g (%pk-make path :hub nil))
        (%pk-commit "one")
        (let ((carried (graph-db::%carry-peer-sidecars path new)))
          (dolist (name '("field-stamps.log" "node-origins.log"))
            (is (member name carried :test #'equal))
            (is (equalp (%rl-octets (merge-pathnames name path))
                        (%rl-octets (merge-pathnames name new))))))))))
