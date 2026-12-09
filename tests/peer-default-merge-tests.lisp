;;;; Peers opened without a :MERGE-POLICY merge field by field (GH #566).
;;;;
;;;; An incoming edit used to overwrite the whole node, so a hub and a device
;;;; that edited different fields each lost their own edit.  Each test here
;;;; runs on the hub, which re-homes a device's op, and on a device, which
;;;; applies the hub's.

(in-package #:graph-db/test)

(def-suite peer-default-merge-suite
  :description "The merge of peers that set no policy."
  :in graph-db-suite)

(in-suite peer-default-merge-suite)

(defparameter *pdm-graph-name* :graph-db-peer-default-merge-test)
(defparameter *pdm-mine* (id16 5) "The origin of the peer under test.")
(defparameter *pdm-theirs* (id16 6) "The origin of the ops it gets.")

(eval-when (:load-toplevel :execute)
  (setf (gethash *pdm-graph-name* graph-db::*schema-node-metadata*) nil))

(def-vertex pdm-item ()
  ((note) (alert) (extra))
  :graph-db-peer-default-merge-test)

(def-edge pdm-link ()
  ((note) (alert))
  :graph-db-peer-default-merge-test)

(defun pdm-call (role policy fn)
  (with-temp-directory (dir)
    (let ((g (apply #'make-graph *pdm-graph-name* (namestring dir)
                    :peer-role role :origin-id *pdm-mine*
                    :replication-port 0 :replication-key "k"
                    :merge-policy policy :buffer-pool-size 1000
                    (when (eq role :device) '(:peer-host "localhost")))))
      (unwind-protect (let ((*graph* g)) (funcall fn g))
        (close-graph g :snapshot-p nil)))))

(defmacro with-each-pdm-peer ((g role &optional policy) &body body)
  "BODY for a hub and for a device, with ROLE naming which."
  `(dolist (,role '(:hub :device))
     (pdm-call ,role ,policy (lambda (,g) (declare (ignorable ,g)) ,@body))))

(defun pdm-edit (id &rest slots-and-values)
  "Commit an edit of node ID here.  A value of :UNBOUND clears the slot."
  (with-transaction ()
    (let ((n (copy (or (lookup-vertex id) (lookup-edge id)))))
      (loop for (slot value) on slots-and-values by #'cddr
            do (if (eq value :unbound)
                   (slot-makunbound n slot)
                   (setf (slot-value n slot) value)))
      (save n))))

(defun pdm-receive (graph role id old new &key (lamport 100))
  "Have GRAPH apply an edit of node ID made by the other peer, who saw OLD and
wrote NEW."
  (let ((op (make-authored-op (or (lookup-vertex id) (lookup-edge id))
                              old new lamport *pdm-theirs*)))
    (ecase role
      (:hub (graph-db::rehome-authored-op graph op))
      (:device (graph-db::apply-peer-authored-op graph op)))))

(defun pdm-values (id &rest slots)
  (let ((n (or (lookup-vertex id) (lookup-edge id))))
    (loop for slot in slots
          collect (if (slot-boundp n slot) (slot-value n slot) :unbound))))

(defun pdm-item (&rest args)
  (id (with-transaction () (apply #'make-pdm-item args))))

(defun pdm-link (&rest args)
  "The id of a new edge between two new vertices."
  (let ((a (pdm-item)) (b (pdm-item)))
    (id (with-transaction ()
          (apply #'make-pdm-link :from (lookup-vertex a)
                                 :to (lookup-vertex b) args)))))

(test edits-of-different-fields-both-stay
  (with-each-pdm-peer (g role)
    (let ((id (pdm-item :note "n0" :alert "a0")))
      (pdm-edit id 'alert "mine")
      (is-true (pdm-receive g role id '((:note . "n0") (:alert . "a0"))
                            '((:note . "theirs") (:alert . "a0"))))
      (is (equal '("theirs" "mine") (pdm-values id 'note 'alert)) "~A" role)
      (is (null (graph-db::get-peer-conflicts g))))))

(test the-later-edit-of-one-field-stays
  "Whichever peer it came from, and whenever it arrives."
  (with-each-pdm-peer (g role)
    (let ((id (pdm-item :note "n0")))
      (pdm-edit id 'note "mine")
      (pdm-receive g role id '((:note . "n0")) '((:note . "later"))
                   :lamport 100)
      (is (equal '("later") (pdm-values id 'note)) "~A" role)
      (pdm-receive g role id '((:note . "n0")) '((:note . "earlier"))
                   :lamport 50)
      (is (equal '("later") (pdm-values id 'note)) "~A" role)
      (pdm-edit id 'note "mine again")
      (pdm-receive g role id '((:note . "n0")) '((:note . "earlier"))
                   :lamport 90)
      (is (equal '("mine again") (pdm-values id 'note)) "~A" role))))

(test a-cleared-field-is-an-edit
  "SLOT-MAKUNBOUND takes the field out of the node's data, and the merge
looked only at the fields that were there."
  (with-each-pdm-peer (g role)
    (let ((id (pdm-item :note "n0" :alert "a0")))
      (pdm-edit id 'alert "mine")
      (pdm-receive g role id '((:note . "n0") (:alert . "a0"))
                   '((:alert . "a0")))
      (is (equal '(:unbound "mine") (pdm-values id 'note 'alert)) "~A" role)
      ;; An edit that is older than the clearing does not bring it back.
      (pdm-receive g role id '((:note . "n0")) '((:note . "old"))
                   :lamport 50)
      (is (equal '(:unbound) (pdm-values id 'note)) "~A" role)
      ;; Nor when it was cleared here.
      (pdm-edit id 'alert :unbound)
      (pdm-receive g role id '((:alert . "a0")) '((:alert . "old"))
                   :lamport 50)
      (is (equal '(:unbound) (pdm-values id 'alert)) "~A" role)
      ;; And an older clearing does not take a later edit away.
      (pdm-edit id 'note "new")
      (pdm-receive g role id '((:note . "n0")) '() :lamport 60)
      (is (equal '("new") (pdm-values id 'note)) "~A" role))))

(test a-field-the-author-does-not-have-is-no-edit
  "A peer whose schema is older sends no such field, and one whose schema is
newer may send it as NIL without having touched it."
  (with-each-pdm-peer (g role)
    (let ((id (pdm-item :note "n0" :extra "x")))
      (pdm-receive g role id '((:note . "n0")) '((:note . "theirs")))
      (is (equal '("theirs" "x") (pdm-values id 'note 'extra)) "~A" role)
      (pdm-receive g role id '((:note . "theirs"))
                   '((:note . "theirs 2") (:extra . nil)) :lamport 101)
      (is (equal '("theirs 2" "x") (pdm-values id 'note 'extra))
          "~A" role))))

(test edits-of-different-fields-of-an-edge-both-stay
  "An edge has fields too.  It kept none of the peer's own, also with a
policy."
  (dolist (policy (list nil *apply-policy*))
    (with-each-pdm-peer (g role policy)
      (let* ((id (pdm-link :note "n0" :alert "a0"))
             (from (from (lookup-edge id)))
             (to (to (lookup-edge id))))
        (pdm-edit id 'alert "mine")
        (pdm-receive g role id '((:note . "n0") (:alert . "a0"))
                     '((:note . "theirs") (:alert . "a0")))
        (is (equal '("theirs" "mine") (pdm-values id 'note 'alert))
            "~A" role)
        (is (equalp (list from to)
                    (list (from (lookup-edge id)) (to (lookup-edge id)))))
        (is (= 1 (length (outgoing-edges (lookup-vertex from)))))))))

(defun pdm-receive-weight (graph role id old new lamport)
  "Have GRAPH apply the other peer's change of edge ID's weight."
  (let* ((data (graph-db::data (lookup-edge id)))
         (op (make-authored-op (lookup-edge id) data data
                               lamport *pdm-theirs*))
         (write (first (graph-db::peer-op-writes op))))
    (setf (weight (graph-db::old-node write)) old
          (weight (graph-db::node write)) new)
    (ecase role
      (:hub (graph-db::rehome-authored-op graph op))
      (:device (graph-db::apply-peer-authored-op graph op)))))

(test the-weight-of-an-edge-is-a-field
  "It is no slot of the type's, and a hub did not take a device's change."
  (with-each-pdm-peer (g role)
    (let ((id (pdm-link :note "n0" :weight 1.0)))
      (flet ((weight-now () (weight (lookup-edge id))))
        (pdm-receive-weight g role id 1.0 2.5 100)
        (is (= 2.5 (weight-now)) "~A: ~A" role (weight-now))
        (pdm-receive-weight g role id 1.0 1.5 50)
        (is (= 2.5 (weight-now)) "~A: ~A" role (weight-now))
        ;; An edit of another field does not bring its author's weight.
        (pdm-edit id 'weight 4.0)
        (pdm-receive-weight g role id 1.0 1.0 200)
        (is (= 4.0 (weight-now)) "~A: ~A" role (weight-now))))))

(test a-hub-takes-the-weight-of-a-device-s-new-edge
  (pdm-call
   :hub nil
   (lambda (g)
     (let* ((model (lookup-edge (pdm-link :note "n0" :weight 3.5)))
            (new (let ((e (copy model)))
                   (setf (slot-value e 'graph-db::id) (gen-id))
                   e)))
       (graph-db::rehome-authored-op
        g (graph-db::make-peer-op
           :kind :authored :op-id (graph-db::gen-op-id)
           :origin *pdm-theirs* :lamport 7 :tx-id 8
           :writes (list (make-instance 'graph-db::tx-create :node new))))
       (is (= 3.5 (weight (lookup-edge (id new)))))))))

(test a-policy-s-buckets-are-for-vertices
  "The application's FIELD-BUCKET is asked about vertices alone: one that goes
by the slot's name would take an edge's field for a vertex's."
  (with-each-pdm-peer (g role (graph-db::make-merge-policy
                               :field-bucket (constantly :geometry)))
    (let ((id (pdm-link :note "n0")))
      (pdm-receive g role id '((:note . "n0")) '((:note . "theirs")))
      (is (equal '("theirs") (pdm-values id 'note)) "~A" role)
      (is (null (graph-db::get-peer-conflicts g)) "~A" role))))

(test a-device-applies-an-edit-without-a-warning
  "The merge copied the node outside a transaction, which warns.  Now that a
device always merges, it would do so for every edit it pulls."
  (pdm-call
   :device nil
   (lambda (g)
     (let* ((id (pdm-item :note "n0"))
            (warnings 0)
            (op (make-authored-op (lookup-vertex id) '((:note . "n0"))
                                  '((:note . "theirs")) 100 *pdm-theirs*)))
       (handler-bind ((warning (lambda (w) (incf warnings)
                                 (muffle-warning w))))
         (graph-db::apply-peer-authored-op g op))
       (is (equal '("theirs") (pdm-values id 'note)))
       (is (zerop warnings))))))

(test a-merged-node-leaves-no-old-entry
  "The views let go of what this peer had, not of what the author saw."
  (with-each-pdm-peer (g role)
    (def-view pdm-by-note :lessp (pdm-item :graph-db-peer-default-merge-test)
      (:map (lambda (n) (yield (slot-value n 'note) nil))))
    (let ((id (pdm-item :note "n0")))
      (pdm-edit id 'note "mine")
      (pdm-receive g role id '((:note . "n0")) '((:note . "theirs")))
      (is (equal '("theirs")
                 (map-view (lambda (key id value)
                             (declare (ignore id value))
                             key)
                           'pdm-item 'pdm-by-note :collect-p t))
          "~A" role))))

(test a-change-of-case-is-an-edit
  "EQUALP takes \"bob\" for \"Bob\", so the merge saw no change."
  (with-each-pdm-peer (g role)
    (let ((id (pdm-item :note "bob" :alert '("a" #\b))))
      (pdm-receive g role id '((:note . "bob") (:alert . ("a" #\b)))
                   '((:note . "Bob") (:alert . ("A" #\B))))
      (is (equal '("Bob" ("A" #\B)) (pdm-values id 'note 'alert))
          "~A" role))))

(defun pdm-decoded (value)
  "VALUE as it comes off the wire: no object of it is one that was here."
  (graph-db::deserialize (graph-db::serialize value)))

(test a-timestamp-that-was-not-touched-is-no-edit
  "Two of one time are not EQUALP, so each edit of a node counted as one of
all its timestamps."
  (with-each-pdm-peer (g role)
    (let* ((then (local-time:encode-timestamp 0 0 0 12 1 2 2026))
           (later (local-time:encode-timestamp 0 0 0 12 3 4 2026))
           (id (pdm-item :note "n0" :alert then)))
      (pdm-edit id 'alert later)
      (pdm-receive g role id
                   `((:note . "n0") (:alert . ,(pdm-decoded then)))
                   `((:note . "theirs") (:alert . ,(pdm-decoded then))))
      (destructuring-bind (note alert) (pdm-values id 'note 'alert)
        (is (equal "theirs" note) "~A" role)
        (is (local-time:timestamp= later alert) "~A: ~A" role alert)))))

(test a-field-cleared-after-it-was-set-to-nil-is-unbound
  "The two are one value to the merge, and the later edit still shows."
  (with-each-pdm-peer (g role)
    (let ((id (pdm-item :note "n0")))
      (pdm-edit id 'note nil)
      (pdm-receive g role id '((:note . "n0")) '())
      (is (equal '(:unbound) (pdm-values id 'note)) "~A" role)
      (pdm-receive g role id '((:note . "n0")) '((:note . nil))
                   :lamport 101)
      (is (equal '(nil) (pdm-values id 'note)) "~A" role))))
