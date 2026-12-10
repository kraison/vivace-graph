;;;; What a hub has sent to a device, and has to take back (GH #569).
;;;;
;;;; The hub's side of a pull, against a device that is a script: it can lose
;;;; an ack, which a real one cannot be made to.  The real pair is in
;;;; tests/peer-replication-push/.

(in-package #:graph-db/test)

(def-suite peer-disclosure-suite
  :description "A node that leaves a device's scope is purged from it."
  :in graph-db-suite)

(in-suite peer-disclosure-suite)

(defparameter *ds-origin* (id16 2))

(defun ds-disclosable-p (vertex graph scope)
  "A person is for a device whose SCOPE is not above their age."
  (declare (ignore graph))
  (<= scope (slot-value vertex 'age)))

(defun ds-open (opener dir)
  (funcall opener *integration-graph-name* (namestring dir)
           :peer-role :hub :origin-id (id16 9)
           :replication-port 0 :replication-key "k"
           :export-predicate #'ds-disclosable-p
           :reference-classes '(g-person)
           :buffer-pool-size 1000))

(defun ds-register (hub &key (scope 1) manifest)
  (graph-db::register-peer-device hub :origin-id *ds-origin* :scope scope
                                      :manifest manifest))

(defmacro with-ds-hub ((hub restart) &body body)
  "BODY with a HUB, also *GRAPH*, that has registered the device, and RESTART,
a function that closes it, opens it and registers the device again."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,hub (ds-open #'make-graph ,dir))
              (*graph* ,hub))
         (unwind-protect
              (flet ((,restart ()
                       (close-graph ,hub :snapshot-p nil)
                       (setf ,hub (ds-open #'open-graph ,dir)
                             *graph* ,hub)
                       (ds-register ,hub)))
                (declare (ignorable #',restart))
                (ds-register ,hub)
                ,@body)
           (close-graph ,hub :snapshot-p nil)
           (collect-garbage))))))

(defun ds-read-pull (socket)
  "Read a pull.  => the ids of the nodes shipped and of those purged."
  (let ((shipped '())
        (purged '()))
    (loop
      (let* ((packet (graph-db::read-packet socket))
             (type (aref packet 9)))
        (cond ((= type graph-db::+plist-packet-type-code+)
               (return (values (nreverse shipped) purged)))
              ((= type graph-db::+peer-purge-type-code+)
               (setf purged (append (graph-db::deserialize-purge-packet packet)
                                    purged)))
              (t
               (multiple-value-bind (origin op-id lamport op-class)
                   (graph-db::deserialize-peer-meta packet)
                 (declare (ignore origin lamport))
                 (when (= op-class graph-db::+peer-op-state-create+)
                   (push op-id shipped))
                 (loop repeat (graph-db::write-count
                               (graph-db::deserialize-tx-header-vector
                                (graph-db::read-packet socket)))
                       do (graph-db::read-packet socket)))))))))

(defun ds-serve (hub socket full-p)
  "Serve the device a pull on a thread, which ends with the connection, as a
session does.  => the thread, whose value is the error it ended with, or NIL."
  (let ((device (graph-db::find-peer-device hub *ds-origin*)))
    (bordeaux-threads:make-thread
     (lambda ()
       (let ((*graph* hub))
         (unwind-protect
              (handler-case
                  (progn
                    (graph-db::peer-pull-phase hub socket device
                                               :full-resync-p full-p)
                    nil)
                (error (c) c))
           (ignore-errors (usocket:socket-close socket)))))
     :name "pull phase")))

(defun ds-pull (hub &key full (ack t) purged-before meanwhile)
  "Serve the device a pull.  => the ids shipped and those purged.  Without ACK
the connection ends before it.  MEANWHILE is called before the ack, which also
has the ids PURGED-BEFORE."
  (%sv-with-socket-pair (near far)
    (let ((session (ds-serve hub far full)))
      (multiple-value-bind (shipped purged)
          (handler-case (ds-read-pull near)
            (error (c)
              (error "~A; the hub: ~A" c
                     (bordeaux-threads:join-thread session))))
        (when meanwhile (funcall meanwhile))
        (if ack
            (graph-db::peer-write-plist
             (list :created (graph-db::peer-ids->string shipped)
                   :purged (graph-db::peer-ids->string
                            (append purged-before purged))
                   :pull-cursor 0)
             near)
            (usocket:socket-close near))
        (bordeaux-threads:join-thread session)
        (values shipped purged)))))

(defun ds-purged (hub &rest options)
  (nth-value 1 (apply #'ds-pull hub options)))

(test a-node-that-leaves-the-scope-is-purged-once
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (toy-person "q")
      (is (= 2 (length (ds-pull hub))))
      (toy-set p 'age 0)
      (is (equalp (list p) (ds-purged hub)))
      (is (null (ds-purged hub))))))

(test a-node-that-leaves-the-scope-is-purged-after-a-restart
  "The hub then knows of nothing the device has acknowledged."
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (toy-person "q")
      (ds-pull hub)
      (toy-set p 'age 0)
      (restart)
      (is (equalp (list p) (ds-purged hub)))
      (restart)
      (is (null (ds-purged hub)) "and the purge is remembered too"))))

(test a-narrower-scope-purges-what-it-leaves-out
  "Registering the device again is how its scope is changed."
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (toy-set (toy-person "q") 'age 5)
      (ds-pull hub)
      (ds-register hub :scope 3)
      (is (equalp (list p) (ds-purged hub))))))

(test a-node-whose-ack-was-lost-is-purged
  "The device may have applied it before the connection ended."
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (is (equalp (list p) (ds-pull hub :ack nil)))
      (toy-set p 'age 0)
      (is (equalp (list p) (ds-purged hub))))))

(test a-purge-whose-ack-was-lost-is-sent-again
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (ds-pull hub)
      (toy-set p 'age 0)
      (is (equalp (list p) (ds-purged hub :ack nil)))
      (restart)
      (is (equalp (list p) (ds-purged hub)))
      (is (null (ds-purged hub))))))

(test a-full-resync-purges-too
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (ds-pull hub)
      (toy-set p 'age 0)
      (is (equalp (list p) (ds-purged hub :full t))))))

(test a-device-is-told-nothing-of-what-it-was-never-sent
  "Not even an id: there is one in a purge."
  (with-ds-hub (hub restart)
    (let ((secret (toy-person "secret")))
      (toy-set secret 'age 0)
      (toy-person "p")
      (is (not (id-in secret (ds-pull hub))))
      (is (null (ds-purged hub)))
      (restart)
      (is (null (ds-purged hub :full t))))))

(test a-node-can-leave-the-scope-twice
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (dotimes (i 2)
        (toy-set p 'age 1)
        (is (equalp (list p) (ds-pull hub)))
        (toy-set p 'age 0)
        (restart)
        (is (equalp (list p) (ds-purged hub)))))))

(test a-late-ack-does-not-lose-a-node-shipped-since
  "A connection that hangs can outlive the next one, which shipped the node
again."
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (ds-pull hub)
      (toy-set p 'age 0)
      (ds-pull hub :meanwhile (lambda ()
                                (toy-set p 'age 1)
                                (ds-register hub)
                                (is (equalp (list p) (ds-pull hub)))))
      (toy-set p 'age 0)
      (is (equalp (list p) (ds-purged hub))))))

(test a-late-word-of-a-purge-does-not-lose-the-node
  "A device reports a purge until a pull is acknowledged.  The node can be back
by then, shipped by that very pull."
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (ds-pull hub)
      (toy-set p 'age 0)
      (is (equalp (list p) (ds-purged hub :ack nil)))
      (toy-set p 'age 1)
      (is (equalp (list p) (ds-pull hub :full t :purged-before (list p))))
      (toy-set p 'age 0)
      (is (equalp (list p) (ds-purged hub))))))

(test a-late-ack-does-not-withhold-a-node
  "The newer of two pulls purged it, and then the older was acknowledged.  Back
in the scope, the node has to be shipped."
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (is (equalp (list p)
                  (ds-pull hub :meanwhile
                           (lambda ()
                             (toy-set p 'age 0)
                             (is (equalp (list p) (ds-purged hub)))))))
      (toy-set p 'age 1)
      (is (equalp (list p) (ds-pull hub)))
      (is (null (ds-pull hub)) "and once is enough"))))

(test a-manifest-the-application-kept-is-taken-back-too
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (toy-set p 'age 0)
      (ds-register hub :manifest (list p))
      (is (equalp (list p) (ds-purged hub)))
      (is (null (ds-purged hub))))))

(test an-unwritable-list-stops-the-pull
  "A node is sent only once it is on the list."
  (with-ds-hub (hub restart)
    (let ((real #'graph-db::write-disclosure)
          (p (toy-person "p")))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::write-disclosure)
                   (lambda (&rest args)
                     (declare (ignore args))
                     (error "disk full")))
             (%sv-with-socket-pair (near far)
               (let ((session (ds-serve hub far nil)))
                 (is (null (read-byte (usocket:socket-stream near) nil))
                     "nothing was sent")
                 (usocket:socket-close near)
                 (is (typep (bordeaux-threads:join-thread session) 'error)))))
        (setf (fdefinition 'graph-db::write-disclosure) real))
      (is (equalp (list p) (ds-pull hub)) "and the next pull sends it")
      (restart)
      (toy-set p 'age 0)
      (is (equalp (list p) (ds-purged hub)) "from the list on disk"))))

(test a-purge-does-not-overtake-an-older-pull
  "Two syncs of one device at once, by a timer and by hand.  The purge of the
newer is acknowledged while the older still has the node to deliver."
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (dolist (ack '(t nil))
        (toy-set p 'age 1)
        (ds-pull hub :full t
                     :ack ack
                     :meanwhile (lambda ()
                                  (toy-set p 'age 0)
                                  (is (equalp (list p) (ds-purged hub)))))
        (is (equalp (list p) (ds-purged hub)))
        (is (null (ds-purged hub)))))))

(test the-lists-of-two-devices-are-apart
  (with-ds-hub (hub restart)
    (let ((p (toy-person "p")))
      (ds-pull hub)
      (toy-set p 'age 0)
      (let ((*ds-origin* (id16 3)))
        (ds-register hub)
        (is (null (ds-purged hub))))
      (is (equalp (list p) (ds-purged hub))))))

;;; The device's side.

(defun ds-stray (g name)
  "A person the device G was shipped, by a hub that has forgotten it."
  (let ((id (gen-id)))
    (clock-ship g id name 1)
    id))

(test a-device-can-purge-what-its-hub-does-not-ship
  "For what it kept before its hub had a list.  An edit that is still to be
pushed keeps its node, which may only be on its way into the scope."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (out (toy-person "out of scope"))
          (stray (ds-stray g "stray")))
      (graph-db::peer-sync g)
      (setf (toy-hub-hidden hub) (list out))
      (let ((new (toy-person "new"))
            (result (graph-db::peer-sync g :purge-unshipped t)))
        (is (getf (first (toy-hub-sessions hub)) :full))
        (is (equal '("p" 1) (toy-shows p)))
        (is (equal '("new" 1) (toy-shows new)))
        (is (null (lookup-vertex out)))
        (is (null (lookup-vertex stray)))
        (is (= 2 (length (getf result :purged))))
        (is (id-in stray (getf result :purged)))))))

(test only-the-option-purges-what-was-not-shipped
  (with-toy-hub (g hub)
    (let ((stray (ds-stray g "stray")))
      (graph-db::peer-sync g)
      (graph-db::peer-sync g :full-resync t)
      (is (equal '("stray" 1) (toy-shows stray))))))

(test a-purge-of-the-rest-waits-for-the-last-pull
  "The first leaves a node that has an edit to push, and is not the last."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (stray (ds-stray g "stray"))
          (seen '()))
      (graph-db::peer-sync g)
      (toy-set p 'age 2)
      (setf (toy-hub-before-pull hub)
            (lambda (session)
              (declare (ignore session))
              (let ((*graph* g)) (push (toy-shows stray) seen))))
      (graph-db::peer-sync g :purge-unshipped t)
      (is (equal '(("stray" 1) ("stray" 1)) seen))
      (is (null (lookup-vertex stray)))
      (is (equal '("p" 2) (toy-shows p))))))

(test edges-and-deleted-nodes-are-purged-with-the-rest
  (with-toy-hub (g hub)
    (let* ((a (toy-person "a"))
           (b (toy-person "b"))
           (e (id (with-transaction ()
                    (make-g-knows :from (lookup-vertex a)
                                  :to (lookup-vertex b) :since 1)))))
      (graph-db::peer-sync g)
      (graph-db::peer-sync g)
      (with-transaction () (mark-deleted (lookup-vertex b)))
      ;; A hub that has forgotten what it sent, so that only the option purges.
      (setf (toy-hub-sent hub) '())
      (graph-db::peer-sync g)
      (clrhash (toy-hub-nodes hub))
      (is (deleted-p (lookup-vertex b)))
      (graph-db::peer-sync g :purge-unshipped t)
      (is (null (lookup-vertex a)))
      (is (null (lookup-vertex b)))
      (is (null (lookup-edge e))))))

(test a-purge-takes-the-stamps-and-the-conflicts-of-a-node
  "They have its id, and a conflict has values of its fields."
  (with-merge-device (g)
    (let ((p (toy-person "SAFE"))
          (q (toy-person "SAFE")))
      (dolist (id (list p q))
        (graph-db::record-peer-conflict
         g (graph-db::make-peer-conflict :node-id id :slot :name
                                         :kept-value "a" :loser-value "b"
                                         :op-id (graph-db::gen-op-id))))
      (graph-db::apply-peer-purge g (list p))
      (is (null (graph-db::node-field-stamps g p)))
      (is (not (null (graph-db::node-field-stamps g q))))
      (flet ((of () (mapcar #'graph-db::peer-conflict-node-id
                            (graph-db::get-peer-conflicts g))))
        (is (equalp (list q) (of)))
        (graph-db::load-peer-conflicts g)
        (is (equalp (list q) (of)) "on disk as well")))))

;;; A device whose edit lost (GH #566).

(defun ds-push (hub id old new lamport)
  "Have the device push its edit of person ID, from the data OLD to NEW."
  (let* ((op (make-authored-op (lookup-vertex id) old new lamport *ds-origin*))
         (write (first (graph-db::peer-op-writes op))))
    (dolist (node (list (graph-db::node write) (graph-db::old-node write)))
      (setf (graph-db::bytes node)
            (graph-db::serialize (graph-db::data node))))
    (%sv-with-socket-pair (near far)
      (let ((session (bordeaux-threads:make-thread
                      (lambda ()
                        (let ((*graph* hub))
                          (graph-db::peer-receive-push
                           hub far
                           (graph-db::find-peer-device hub *ds-origin*))))
                      :name "push phase")))
        (graph-db::write-packet
         (graph-db::serialize-peer-meta *ds-origin*
                                        (graph-db::peer-op-op-id op)
                                        lamport graph-db::+peer-op-authored+)
         near)
        (graph-db::write-packet
         (graph-db::tx-header-vector
          (make-instance 'graph-db::tx-header
                         :transaction-id 1 :writes (list write) :graph hub))
         near)
        (graph-db::write-packet (graph-db::tx-write-vector write) near)
        (graph-db::peer-write-plist (list :peer-control :push-end) near)
        (graph-db::read-plist-packet near)
        (bordeaux-threads:join-thread session)))))

(test a-device-is-shipped-the-node-its-edit-lost-on
  "Two others set one value, and the device another, with a stamp between
theirs.  The later of the two changed nothing at the hub, so it is no edit in
the feed, and the device would keep its own value for good."
  (with-ds-hub (hub restart)
    (let* ((p (toy-person "p"))
           (age (slot-value (lookup-vertex p) 'age))
           (was `((:name . "p") (:age . ,age))))
      (flet ((other (origin name lamport)
               (graph-db::rehome-authored-op
                hub (make-authored-op (lookup-vertex p) was
                                      `((:name . ,name) (:age . ,age))
                                      lamport (id16 origin)))))
        (ds-pull hub)
        (other 4 "x" 100)
        (ds-pull hub)
        (other 5 "x" 300)
        (is (null (ds-pull hub)) "nothing is shipped again yet")
        (ds-push hub p was `((:name . "y") (:age . ,age)) 200)
        (is (equal "x" (slot-value (lookup-vertex p) 'name)))
        (is (equalp (list p) (ds-pull hub)))
        (is (null (ds-pull hub)) "and once")
        ;; One that wins is in the hub's feed, and is the device's own.
        (ds-push hub p `((:name . "x") (:age . ,age))
                 `((:name . "z") (:age . ,age)) 400)
        (is (equal "z" (slot-value (lookup-vertex p) 'name)))
        (is (null (ds-pull hub)))))))

(test an-ack-does-not-undo-that-a-node-is-shipped-again
  "The device has another pull under way when its edit loses.  That one shipped
the node as it was before, and its ack comes after."
  (with-ds-hub (hub restart)
    (let* ((p (toy-person "p"))
           (age (slot-value (lookup-vertex p) 'age)))
      (ds-pull hub)
      (toy-set p 'name "x")
      (is (equalp (list p)
                  (ds-pull hub :full t
                               :meanwhile
                               (lambda ()
                                 (ds-push hub p `((:name . "p") (:age . ,age))
                                          `((:name . "y") (:age . ,age)) 1)))))
      (is (equal "x" (slot-value (lookup-vertex p) 'name)))
      (is (equalp (list p) (ds-pull hub)))
      (is (null (ds-pull hub))))))
