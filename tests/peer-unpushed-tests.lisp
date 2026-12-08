;;;; A device's unpushed edits and the nodes a hub ships it (GH #564).
;;;;
;;;; A sync pulls before it pushes, and a node that enters the device's scope
;;;; comes whole.  These drive the real PEER-SYNC over a socket against a toy
;;;; hub, since an image cannot hold a hub and a device of one name.  The real
;;;; hub is in tests/peer-replication-push/.

(in-package #:graph-db/test)

(def-suite peer-unpushed-suite
  :description "Unpushed edits survive a pull that ships their node."
  :in graph-db-suite)

(in-suite peer-unpushed-suite)

;;; The toy hub: what it has came from the device's pushes, and a test edits
;;; that in place.

(defstruct toy-hub
  graph                                 ; the device's, for its schema
  listener port thread stop-p failure
  (nodes (make-hash-table :test 'equalp)) ; id -> node
  (manifest '())                        ; ids the device has acknowledged
  (epoch 1000)
  (refused '())                         ; slots it keeps its own value of
  (hidden '())                          ; ids out of the device's scope
  (sent '())                            ; ids the device may hold
  (before-pull nil)                     ; called with the session's number
  (sessions '()))                       ; plists, newest first

(defun toy-node (node epoch)
  "A node like NODE that shares nothing with it."
  (let ((new (let ((graph-db::*initializing-node* t))
               (make-instance (type-of node)
                              :id (id node)
                              :type-id (graph-db::type-id node)
                              :revision 0)))
        (data (copy-tree (graph-db::data node))))
    (setf (graph-db::data new) data
          (graph-db::bytes new) (graph-db::serialize data)
          (graph-db::commit-epoch new) epoch)
    (when (typep node 'graph-db::edge)
      (setf (from new) (from node)
            (to new) (to node)))
    new))

(defun toy-take-write (hub write)
  "Merge WRITE, which the device pushed, into what HUB has."
  (let* ((node (graph-db::node write))
         (nodes (toy-hub-nodes hub))
         (mine (gethash (id node) nodes)))
    (cond ((typep write 'graph-db::tx-delete)
           (remhash (id node) nodes))
          ((null mine)
           (setf (gethash (id node) nodes) (toy-node node 0)))
          ((typep write 'graph-db::tx-update)
           (loop for (slot . value) in (graph-db::data node)
                 for old = (cdr (assoc slot (graph-db::data
                                             (graph-db::old-node write))))
                 unless (or (equalp value old)
                            (member slot (toy-hub-refused hub)))
                   do (toy-edit hub (id node) slot value))))))

(defun toy-edit (hub id slot value)
  (let ((data (graph-db::data (gethash id (toy-hub-nodes hub)))))
    (setf (cdr (assoc slot data)) value)))

(defun toy-receive-push (hub socket)
  "Take what the device pushes.  => the ids written, and the last seq."
  (let ((ids '())
        (high 0))
    (loop
      (let ((packet (graph-db::read-packet socket)))
        (when (= (aref packet 9) graph-db::+plist-packet-type-code+)
          (return (values (nreverse ids) high)))
        (let ((header (graph-db::deserialize-tx-header-vector
                       (graph-db::read-packet socket))))
          (setf high (graph-db::transaction-id header))
          (loop repeat (graph-db::write-count header)
                do (let ((write (graph-db::deserialize-tx-write-vector
                                 (graph-db::read-packet socket))))
                     (push (id (graph-db::node write)) ids)
                     (toy-take-write hub write))))))))

(defun toy-ship (hub socket full-p)
  "Ship the nodes not on the manifest, vertices first.  => their ids."
  (let ((nodes (loop for id being the hash-keys of (toy-hub-nodes hub)
                       using (hash-value node)
                     when (and (or full-p
                                   (not (id-in id (toy-hub-manifest hub))))
                               (not (id-in id (toy-hub-hidden hub))))
                       collect node)))
    (setf (toy-hub-sent hub) (union (mapcar #'id nodes) (toy-hub-sent hub)
                                    :test #'equalp))
    (dolist (node (stable-sort nodes (lambda (a b)
                                       (and (typep a 'graph-db::vertex)
                                            (typep b 'graph-db::edge))))
                  (mapcar #'id nodes))
      (graph-db::write-node-as-create
       socket (toy-hub-graph hub)
       (toy-node node (incf (toy-hub-epoch hub)))))))

(defun toy-purge (hub socket)
  "Purge what the device was sent and is not in its scope."
  (let ((ids (remove-if (lambda (id)
                          (and (gethash id (toy-hub-nodes hub))
                               (not (id-in id (toy-hub-hidden hub)))))
                        (toy-hub-sent hub))))
    (when ids
      (graph-db::write-purge-op socket (toy-hub-graph hub) ids))))

(defun toy-session (hub socket)
  (let* ((graph (toy-hub-graph hub))
         (*graph* graph))
    (graph-db::peer-write-plist (graph-db::peer-hub-handshake-plist graph)
                                socket)
    (let* ((auth (graph-db::read-plist-packet socket))
           (full-p (getf auth :full-resync)))
      (graph-db::peer-write-plist (list :peer-control :auth-ok) socket)
      (when (toy-hub-before-pull hub)
        (funcall (toy-hub-before-pull hub)
                 (1+ (length (toy-hub-sessions hub)))))
      (let ((shipped (toy-ship hub socket full-p)))
        (toy-purge hub socket)
        (graph-db::peer-write-plist
         (list :peer-control :pull-end :cursor (toy-hub-epoch hub)) socket)
        (let* ((ack (graph-db::read-plist-packet socket))
               (created (graph-db::peer-string->ids (getf ack :created)))
               (purged (graph-db::peer-string->ids (getf ack :purged))))
          (setf (toy-hub-manifest hub)
                (set-difference
                 (union created (toy-hub-manifest hub) :test #'equalp)
                 purged :test #'equalp)
                (toy-hub-sent hub)
                (set-difference (toy-hub-sent hub) purged :test #'equalp))
          (multiple-value-bind (pushed high) (toy-receive-push hub socket)
            (push (list :full (and full-p t)
                        :asked-from (getf auth :pull-cursor)
                        :shipped shipped :created created :pushed pushed)
                  (toy-hub-sessions hub))
            (graph-db::peer-write-plist
             (list :peer-control :push-ack :push-ack high) socket)))))))

(defun toy-hub-loop (hub)
  (loop
    (let ((socket (usocket:socket-accept (toy-hub-listener hub)
                                         :element-type '(unsigned-byte 8))))
      (unwind-protect
           (if (toy-hub-stop-p hub)
               (return)
               (handler-case (toy-session hub socket)
                 (error (c) (setf (toy-hub-failure hub) c))))
        (ignore-errors (usocket:socket-close socket))))))

(defun start-toy-hub (graph)
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                          :element-type '(unsigned-byte 8)))
         (hub (make-toy-hub :graph graph :listener listener
                            :port (usocket:get-local-port listener))))
    (setf (graph-db::replication-port graph) (toy-hub-port hub)
          (toy-hub-thread hub)
          (bordeaux-threads:make-thread (lambda () (toy-hub-loop hub))
                                        :name "toy hub"))
    hub))

(defun stop-toy-hub (hub)
  ;; A connection, for an accept that is waiting does not see a close.
  (setf (toy-hub-stop-p hub) t)
  (ignore-errors
   (usocket:socket-close (usocket:socket-connect "127.0.0.1"
                                                 (toy-hub-port hub))))
  (bordeaux-threads:join-thread (toy-hub-thread hub))
  (usocket:socket-close (toy-hub-listener hub)))

(defun open-toy-device (opener dir)
  (funcall opener *integration-graph-name* (namestring dir)
           :peer-role :device :origin-id (id16 2)
           :peer-host "127.0.0.1" :replication-port 0
           :buffer-pool-size 1000))

(defmacro with-toy-hub ((g hub) &body body)
  "BODY with a device G, also *GRAPH*, and the toy HUB it syncs with."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,g (open-toy-device #'make-graph ,dir))
              (,hub (start-toy-hub ,g)))
         (unwind-protect
              (let ((*graph* ,g))
                ,@body
                (is (null (toy-hub-failure ,hub))
                    "the hub failed: ~A" (toy-hub-failure ,hub)))
           (stop-toy-hub ,hub)
           (close-graph ,g :snapshot-p nil)
           (collect-garbage))))))

(defun toy-person (name)
  "Make a person on the device.  => its id."
  (id (with-transaction () (make-g-person :name name :age 1))))

(defun toy-set (id slot value)
  "Edit a person on the device."
  (with-transaction ()
    (let ((v (copy (lookup-vertex id))))
      (setf (slot-value v slot) value)
      (save v))))

(defun toy-shows (id)
  "What the device has of a person: its name and age."
  (let ((v (lookup-vertex id)))
    (and v (not (deleted-p v))
         (list (slot-value v 'name) (slot-value v 'age)))))

(defun toy-session-count (hub) (length (toy-hub-sessions hub)))

;;; The tests.

(test a-shipped-node-does-not-hide-an-unpushed-edit
  "Make a node here, sync, edit it, sync: the hub ships it in the second,
as it was before the edit."
  (with-toy-hub (g hub)
    (let ((p (toy-person "made here")))
      (graph-db::peer-sync g)
      (is (= 1 (toy-session-count hub)))
      (toy-set p 'age 2)
      (toy-edit hub p :name "named by the hub")
      (graph-db::peer-sync g)
      (is (equal '("named by the hub" 2) (toy-shows p))
          "the edit, and the hub's of another field: ~S" (toy-shows p))
      (destructuring-bind (settling first made) (toy-hub-sessions hub)
        (declare (ignore made))
        (is (id-in p (getf first :shipped)))
        (is (not (id-in p (getf first :created)))
            "what was not taken is not acknowledged")
        (is (id-in p (getf first :pushed)))
        (is (id-in p (getf settling :created)))))))

(test an-edit-the-hub-refuses-gives-way-to-its-value
  (with-toy-hub (g hub)
    (let ((p (toy-person "p")))
      (graph-db::peer-sync g)
      (toy-set p 'age 2)
      (toy-edit hub p :age 50)
      (setf (toy-hub-refused hub) '(:age))
      (graph-db::peer-sync g)
      (is (equal '("p" 50) (toy-shows p)) "got ~S" (toy-shows p)))))

(test a-full-resync-does-not-hide-an-unpushed-edit
  "The node is on the manifest, so no ordinary pull ships it again.  A full
pull that left it out leaves the cursor and the manifest alone: past them,
the hub's edits of it would never come."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (q (toy-person "q")))
      (graph-db::peer-sync g)
      (graph-db::peer-sync g)
      (is (= 2 (length (toy-hub-manifest hub))))
      (let ((cursor (graph-db::load-peer-pull-cursor g)))
        (toy-set p 'age 2)
        (toy-edit hub p :name "p of the hub")
        (toy-edit hub q :name "q of the hub")
        (graph-db::peer-sync g :full-resync t)
        (is (equal '("p of the hub" 2) (toy-shows p)) "got ~S" (toy-shows p))
        (is (equal '("q of the hub" 1) (toy-shows q)) "got ~S" (toy-shows q))
        (destructuring-bind (settling first &rest before)
            (toy-hub-sessions hub)
          (declare (ignore before))
          (is (getf first :full))
          (is (null (getf first :created)))
          (is (getf settling :full))
          (is (= cursor (getf settling :asked-from)))
          (is (= 2 (length (getf settling :created)))))
        (is (= (toy-hub-epoch hub) (graph-db::load-peer-pull-cursor g)))))))

(test an-edit-made-during-the-pull-is-not-hidden
  "There is nothing unpushed when the sync starts."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p")))
      (graph-db::peer-sync g)
      (setf (toy-hub-before-pull hub)
            (lambda (session)
              (when (= session 2)
                (let ((*graph* g)) (toy-set p 'age 2)))))
      (graph-db::peer-sync g)
      (is (equal '("p" 2) (toy-shows p)) "got ~S" (toy-shows p)))))

(test an-edit-funneled-in-during-the-pull-is-not-hidden
  "As above, when another node has been shipped already: the writer has
looked for unpushed edits by then and must look again."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (reply (graph-db::make-mailbox))
          (mailbox (graph-db::peer-writer-mailbox g)))
      (graph-db::peer-sync g)
      (toy-person "q")
      (toy-set p 'age 2)
      (graph-db::peer-sync g)
      (flet ((ship (id)
               (graph-db::send-message
                mailbox
                (graph-db::make-peer-op
                 :kind :state-create :tx-id 5000
                 :writes (list (make-instance
                                'graph-db::tx-create
                                :node (toy-node (gethash id (toy-hub-nodes hub))
                                                5000)))))))
        (ship p)
        (graph-db::peer-enqueue-write
         g (lambda () (let ((*graph* g)) (toy-set p 'age 3))))
        (ship p)
        (graph-db::send-message
         mailbox (graph-db::make-peer-op :kind :barrier :tx-id 5000
                                         :reply reply))
        (let ((result (graph-db::receive-message reply :timeout 30)))
          (is (equal '("p" 3) (toy-shows p)) "got ~S" (toy-shows p))
          (is (id-in p (getf result :deferred)))
          (is (not (id-in p (getf result :created)))))))))

(test a-node-that-was-left-and-then-purged-is-not-waited-for
  "A pull that was cut left it, and the next one purges it."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (reply (graph-db::make-mailbox))
          (mailbox (graph-db::peer-writer-mailbox g)))
      (dolist (op (list (graph-db::make-peer-op
                         :kind :state-create :tx-id 5000
                         :writes (list (make-instance
                                        'graph-db::tx-create
                                        :node (toy-node (lookup-vertex p)
                                                        5000))))
                        (graph-db::make-peer-op :kind :purge :ids (list p))
                        (graph-db::make-peer-op :kind :barrier :tx-id 5000
                                                :reply reply)))
        (graph-db::send-message mailbox op))
      (let ((result (graph-db::receive-message reply :timeout 30)))
        (is (equalp (list p) (getf result :purged)))
        (is (null (getf result :deferred)))))))

(defun call-with-racing-edit (edit fn
                              &optional (step 'graph-db::apply-tx-writes))
  "Call FN, with EDIT on a thread of its own as soon as the writer comes to
STEP, which unless given is its first write, when it has decided what to
write.  EDIT has half a second to finish first.  => the error it ended with,
or NIL."
  (let ((real (fdefinition step))
        (armed-p t)
        (thread nil)
        (failure nil))
    (unwind-protect
         (progn
           (setf (fdefinition step)
                 (lambda (writes graph)
                   (when armed-p
                     (setf armed-p nil
                           thread (bordeaux-threads:make-thread
                                   (lambda ()
                                     (handler-case (funcall edit)
                                       (error (c) (setf failure c))))))
                     (loop repeat 50
                           while (bordeaux-threads:thread-alive-p thread)
                           do (sleep 0.01)))
                   (funcall real writes graph)))
           (funcall fn))
      (setf (fdefinition step) real)
      (when thread (bordeaux-threads:join-thread thread)))
    failure))

(test an-edit-on-another-thread-is-not-hidden-by-a-shipped-node
  (with-toy-hub (g hub)
    (let ((p (toy-person "p")))
      (graph-db::peer-sync g)
      (toy-edit hub p :name "named by the hub")
      (is (null (call-with-racing-edit
                 (lambda () (let ((*graph* g)) (toy-set p 'age 2)))
                 (lambda () (graph-db::peer-sync g)))))
      (is (equal '("named by the hub" 2) (toy-shows p)) "got ~S"
          (toy-shows p)))))

(test an-edit-on-another-thread-is-not-hidden-by-a-pulled-one
  (with-merge-device (g)
    (let* ((p (id (with-transaction () (make-g-person :name "SAFE" :age 1))))
           (op (make-authored-op (lookup-vertex p)
                                 '((:name . "SAFE") (:age . 1))
                                 '((:name . "by the hub") (:age . 1))
                                 10 *merge-hub-origin*)))
      (is (null (call-with-racing-edit
                 (lambda () (let ((*graph* g)) (toy-set p 'age 2)))
                 (lambda ()
                   (graph-db::send-message (graph-db::peer-writer-mailbox g)
                                           op)
                   (graph-db::peer-enqueue-write g (constantly t))))))
      (is (equal '("by the hub" 2) (toy-shows p)) "got ~S" (toy-shows p)))))

;; ECL calls a function of the same file directly, past the recorder.
#-ecl
(test a-commit-after-a-shipped-node-frees-nothing-twice
  "The commit frees the versions before it.  The writer, when it did that
after the commit, freed them again."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (real #'graph-db::%free-version-chain)
          (freed '()))
      (graph-db::peer-sync g)
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::%free-version-chain)
                   (lambda (address graph)
                     (push address freed)
                     (funcall real address graph)))
             (is (null (call-with-racing-edit
                        (lambda () (let ((*graph* g)) (toy-set p 'age 2)))
                        (lambda () (graph-db::peer-sync g))
                        'graph-db::apply-tx-writes-to-views))))
        (setf (fdefinition 'graph-db::%free-version-chain) real))
      (is (not (null freed)))
      (is (equal freed (remove-duplicates freed)) "freed ~S" freed)
      (is (equal '("p" 2) (toy-shows p)) "got ~S" (toy-shows p)))))

(test a-version-being-read-outlives-a-shipped-one
  "The shipped one has the hub's epoch, which can be below that of the copy
it replaces, and so says nothing of who still reads that."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p")))
      (toy-set p 'age 2)
      (toy-set p 'age 3)
      (flet ((ship-then-older-p ()
               ;; On a thread without the snapshot, as the writer is.
               (bordeaux-threads:join-thread
                (bordeaux-threads:make-thread
                 (lambda ()
                   (let* ((*graph* g)
                          (node (toy-node (lookup-vertex p) 1)))
                     (graph-db::apply-peer-create-writes
                      g 1 (list (make-instance 'graph-db::tx-create
                                               :node node)))
                     (plusp (graph-db::prev-pointer (lookup-vertex p)))))))))
        (graph-db::with-read-snapshot (g)
          (is (ship-then-older-p)))
        (is (not (ship-then-older-p)) "with no reader they are all freed")))))

(test a-node-whose-edit-takes-it-out-of-scope-is-purged
  "The device did not acknowledge it, but the hub knows that it was sent."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (q (toy-person "q")))
      (graph-db::peer-sync g)
      (toy-set p 'age 2)
      (setf (toy-hub-before-pull hub)
            (lambda (session)
              (when (= session 3)
                (setf (toy-hub-hidden hub) (list p)))))
      (let ((result (graph-db::peer-sync g)))
        (is (null (lookup-vertex p)))
        (is (equalp (list p) (getf result :purged)))
        (is (null (getf result :deferred))))
      (is (equal '("q" 1) (toy-shows q)))
      (is (equalp (list q) (toy-hub-manifest hub)))
      (is (equal '(:created nil :purged nil :deferred nil)
                 (graph-db::peer-sync g))
          "and that is the end of it"))))

(test a-held-node-is-not-purged-after-a-full-resync-that-failed
  "The full pull left it, and the plain one that follows does not ship it,
because the hub counts it as held."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p")))
      (graph-db::peer-sync g)
      (graph-db::peer-sync g)
      (is (id-in p (toy-hub-manifest hub)))
      (toy-set p 'age 2)
      (setf (toy-hub-before-pull hub)
            (lambda (session) (when (= session 4) (error "cut"))))
      (signals error (graph-db::peer-sync g :full-resync t))
      (setf (toy-hub-before-pull hub) nil
            (toy-hub-failure hub) nil)
      (is (null (getf (graph-db::peer-sync g) :purged)))
      (is (equal '("p" 2) (toy-shows p)) "got ~S" (toy-shows p)))))

(test an-unpushed-delete-is-not-undone
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (seen '()))
      (graph-db::peer-sync g)
      (with-transaction () (mark-deleted (lookup-vertex p)))
      (setf (toy-hub-before-pull hub)
            (lambda (session)
              (declare (ignore session))
              (let ((*graph* g)) (push (toy-shows p) seen))))
      (graph-db::peer-sync g)
      (is (null (toy-shows p)))
      (is (equal '(nil nil) seen) "nor between the two pulls: ~S" seen)
      (is (zerop (hash-table-count (toy-hub-nodes hub)))))))

(test an-edges-unpushed-edit-is-not-hidden
  (with-toy-hub (g hub)
    (let ((e (id (with-transaction ()
                   (make-g-knows :from (make-g-person :name "a" :age 1)
                                 :to (make-g-person :name "b" :age 1)
                                 :since 1)))))
      (graph-db::peer-sync g)
      (with-transaction ()
        (let ((new (copy (lookup-edge e))))
          (setf (slot-value new 'since) 2)
          (save new)))
      (graph-db::peer-sync g)
      (is (= 2 (slot-value (lookup-edge e) 'since)))
      (is (= 3 (length (toy-hub-manifest hub)))))))

(test a-shipped-node-that-is-not-here-is-taken-at-once
  "A purge can take a node whose edit is still to be pushed.  If it comes
back first, there is nothing to hide, and an edge may need it."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (seen '()))
      (graph-db::peer-sync g)
      (toy-set p 'age 2)
      (graph-db::apply-peer-purge g (list p))
      (is (null (lookup-vertex p)))
      (setf (toy-hub-before-pull hub)
            (lambda (session)
              (declare (ignore session))
              (let ((*graph* g)) (push (toy-shows p) seen))))
      (graph-db::peer-sync g)
      (is (equal '(("p" 1) nil) seen) "before each pull: ~S" seen)
      (is (equal '("p" 2) (toy-shows p)) "got ~S" (toy-shows p)))))

(test edits-made-before-a-restart-are-not-hidden
  (with-temp-directory (dir)
    (let* ((g (open-toy-device #'make-graph dir))
           (hub (start-toy-hub g)))
      (unwind-protect
           (let* ((*graph* g)
                  (p (toy-person "p")))
             (graph-db::peer-sync g)
             (toy-set p 'age 2)
             (close-graph g :snapshot-p nil)
             (setf g (open-toy-device #'open-graph dir)
                   *graph* g
                   (toy-hub-graph hub) g
                   (graph-db::replication-port g) (toy-hub-port hub))
             (graph-db::peer-sync g)
             (is (equal '("p" 2) (toy-shows p)) "got ~S" (toy-shows p))
             (is (null (toy-hub-failure hub))))
        (stop-toy-hub hub)
        (close-graph g :snapshot-p nil)
        (collect-garbage)))))

(test nodes-of-a-pull-that-was-cut-can-be-edited-after-a-restart
  "They are here at the hub's epoch, and the cursor, which says how high that
goes, has not moved."
  (with-temp-directory (dir)
    (let* ((g (open-toy-device #'make-graph dir))
           (*graph* g))
      (unwind-protect
           (let* ((p (toy-person "p"))
                  (node (toy-node (lookup-vertex p) 5000)))
             (graph-db::apply-peer-purge g (list p))
             ;; Pushed, or the pull would leave the node for the next one.
             (graph-db::persist-peer-push-ack 100 g)
             (graph-db::send-message
              (graph-db::peer-writer-mailbox g)
              (graph-db::make-peer-op
               :kind :state-create :tx-id 5000
               :writes (list (make-instance 'graph-db::tx-create
                                            :node node))))
             (graph-db::peer-enqueue-write g (constantly t))
             (is (equal '("p" 1) (toy-shows p)))
             (is (zerop (graph-db::load-peer-pull-cursor g)))
             (close-graph g :snapshot-p nil)
             (setf g (open-toy-device #'open-graph dir)
                   *graph* g)
             (let ((seen (with-transaction () (lookup-vertex p))))
               (is (not (null seen)) "a transaction sees the node"))
             (toy-set p 'age 2)
             (is (equal '("p" 2) (toy-shows p)) "got ~S" (toy-shows p)))
        (close-graph g :snapshot-p nil)
        (collect-garbage)))))

(test a-sync-with-nothing-to-settle-is-one-session
  "Nor does an edit of a node that is not shipped make it two."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p")))
      (graph-db::peer-sync g)
      (graph-db::peer-sync g)
      (is (= 2 (toy-session-count hub)))
      (toy-set p 'age 2)
      (let ((result (graph-db::peer-sync g)))
        (is (= 3 (toy-session-count hub)))
        (is (null (getf result :deferred)))))))

(test a-sync-reports-what-all-its-sessions-did
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (q (toy-person "q")))
      (graph-db::peer-sync g)
      (toy-set p 'age 2)
      (let ((result (graph-db::peer-sync g)))
        (is (= 3 (toy-session-count hub)))
        (is (= 2 (length (getf result :created))))
        (is (id-in p (getf result :created)))
        (is (id-in q (getf result :created)))
        (is (null (getf result :deferred))))
      (is (equalp (list p) (getf (first (toy-hub-sessions hub)) :shipped))
          "the second ships what the first left, and no more"))))

(test a-node-edited-in-every-session-does-not-hold-the-sync
  "It ends, says which node it left, and the next one takes that."
  (with-toy-hub (g hub)
    (let ((p (toy-person "p"))
          (age 1))
      (graph-db::peer-sync g)
      (setf (toy-hub-before-pull hub)
            (lambda (session)
              (declare (ignore session))
              (let ((*graph* g)) (toy-set p 'age (incf age)))))
      (let ((result (graph-db::peer-sync g)))
        (is (equalp (list p) (getf result :deferred)))
        (is (equal (list "p" age) (toy-shows p)) "got ~S" (toy-shows p)))
      (setf (toy-hub-before-pull hub) nil)
      (is (null (getf (graph-db::peer-sync g) :deferred)))
      (is (id-in p (toy-hub-manifest hub)))
      (is (equal (list "p" age) (toy-shows p)) "got ~S" (toy-shows p)))))
