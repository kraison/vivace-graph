;;;; The Lamport clock and what a peer is shipped (GH #565).
;;;;
;;;; Last-writer-wins compares stamps, so a peer's next stamp has to be past
;;;; that of every value it has.  An authored op carries its stamp; these are
;;;; the other ways a value, or a stamp, reaches a peer.  The toy hub is in
;;;; peer-unpushed-tests.lisp, the real pair in tests/peer-replication-push/.

(in-package #:graph-db/test)

(def-suite peer-clock-suite
  :description "A peer's clock is past the stamps of what it was sent."
  :in graph-db-suite)

(in-suite peer-clock-suite)

(defun clock-ship (g id name stamp)
  "Have the writer of the device G apply a person that a hub ships."
  (let ((n (graph-db::%make-vertex
            :class 'g-person :id id :revision 0
            :type-id (graph-db::node-type-id
                      (graph-db::lookup-node-type-by-name
                       'g-person :vertex :graph g)))))
    (setf (graph-db::data n) (list (cons :name name) (cons :age 1)))
    (graph-db::send-message
     (graph-db::peer-writer-mailbox g)
     (graph-db::make-peer-op
      :kind :state-create :lamport stamp :tx-id 1000
      :writes (list (make-instance 'graph-db::tx-create :node n))))
    (graph-db::peer-enqueue-write g (constantly t))))

(test an-edit-of-a-shipped-value-is-stamped-past-it
  (with-merge-device (g)
    (let ((p (gen-id)))
      (clock-ship g p "by the hub" 21)
      (toy-set p 'name "by the device")
      (is (< 21 (graph-db::node-field-stamp g p :name))
          "the edit is stamped ~D" (graph-db::node-field-stamp g p :name))
      (is (< 21 (graph-db::load-lamport-counter g)) "also after a restart"))))

(test a-hub-ships-its-clock-with-a-node
  "Not the node's epoch, which has nothing to do with the stamps.  Those of
the node would do, but a killed hub loses the ones it made since it opened."
  (with-rehome-hub (g)
    (let ((p (toy-person "p")))
      (graph-db::peer-observe-lamport g 700)
      (graph-db::remove-node-field-stamps g p)
      (%sv-with-socket-pair (near far)
        (graph-db::write-node-as-create near g (lookup-vertex p))
        (multiple-value-bind (origin op-id lamport op-class)
            (graph-db::deserialize-peer-meta (graph-db::read-packet far))
          (declare (ignore origin))
          (is (equalp p op-id))
          (is (= 700 lamport))
          (is (= graph-db::+peer-op-state-create+ op-class)))))))

(test a-shipped-node-takes-the-stamps-of-the-copy-with-it
  "They are of values that are gone.  Left there, one could be past the hub's
next edit of the field, which the device would refuse."
  (with-merge-device (g)
    (let ((p (toy-person "p")))
      (graph-db::set-node-field-stamp g p :age 900 *merge-dev-origin*)
      (graph-db::persist-peer-push-ack 100 g)
      (clock-ship g p "by the hub" 21)
      (is (null (graph-db::node-field-stamps g p)))
      (graph-db::send-message
       (graph-db::peer-writer-mailbox g)
       (make-authored-op (lookup-vertex p)
                         '((:name . "by the hub") (:age . 1))
                         '((:name . "by the hub") (:age . 2))
                         22 *merge-hub-origin*))
      (graph-db::peer-enqueue-write g (constantly t))
      (is (equal '("by the hub" 2) (toy-shows p)) "got ~S" (toy-shows p)))))

;; ECL calls a function of the same file directly, past the counter.
#-ecl
(test a-pull-of-rising-stamps-reads-the-feed-once
  "Each moves the clock, and only an edit made here adds to the feed."
  (with-merge-device (g)
    (let ((real #'graph-db::unpushed-node-ids)
          (reads 0))
      (toy-person "mine")
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::unpushed-node-ids)
                   (lambda (graph)
                     (incf reads)
                     (funcall real graph)))
             (loop for stamp from 10 to 20
                   do (clock-ship g (gen-id) "by the hub" stamp))
             (is (= 1 reads) "read ~D times" reads)
             (toy-person "mine too")
             (clock-ship g (gen-id) "by the hub" 21)
             (is (= 2 reads) "read ~D times" reads))
        (setf (fdefinition 'graph-db::unpushed-node-ids) real)))))

(test a-hub-is-past-the-stamp-of-an-op-it-rejects
  "The device keeps the value that was refused, with its stamp, and so refused
the hub's next edit of the field."
  (with-pu-hub (g)
    (with-transaction () (make-pu-user :code "a" :email "taken@x.com"))
    (multiple-value-bind (applied rejection)
        (graph-db::%rehome-or-reject
         g (pu-authored-create g 'pu-user
                               '((:code . "b") (:email . "taken@x.com"))
                               (id16 2) :lamport 50)
         1)
      (is (null applied))
      (is (not (null rejection))))
    (is (<= 50 (graph-db::lamport-counter g)) "the clock is at ~D"
        (graph-db::lamport-counter g))))
