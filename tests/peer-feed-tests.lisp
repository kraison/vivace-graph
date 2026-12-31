;;;; tests/peer-feed-tests.lisp -- a peer on the commit log: its op is one
;;;; record, its feed is read from the log, and a hub and a device send
;;;; nothing that is not flushed (GH #10078).  docs/superpowers/specs/
;;;; 2026-12-24-durable-commit-log-design.md, sections 4 and 7.  The
;;;; schema is peer-unique-tests', the roles peer-recovery-tests'; a
;;;; master and a slave are tests/commit-feed-tests.lisp's.

(in-package #:graph-db/test)

(def-suite peer-feed-suite
  :description "A hub and a device on the commit log."
  :in graph-db-suite)

(in-suite peer-feed-suite)

(defun %pf-make (path role &rest keys)
  (apply #'make-graph *pu-graph-name* path :buffer-pool-size 1000
         (append keys (%pk-role role))))

(defun %pf-open (path role &rest keys)
  (apply #'open-graph *pu-graph-name* path :buffer-pool-size 1000
         :if-not-closed :recover (append keys (%pk-role role))))

(defun %pf-ops (g)
  "Each record of the open store G's log, as (ID KIND OP-ID ORIGIN LAMPORT
STAMPS); the last four are NIL for a record that is no peer's op."
  (loop for (id kind body) in (%lg-kinds (graph-db::commit-log g))
        collect (if (= kind graph-db::+log-peer-op+)
                    (multiple-value-bind (op stamps)
                        (graph-db::load-peer-tail body)
                      (append (list id kind) op (list stamps)))
                    (list id kind nil nil nil nil))))

(defun %pf-user (code)
  (find code (map-vertices #'identity *graph* :collect-p t
                                              :vertex-type 'pu-user)
        :key #'pu-code :test #'string=))

(defun %pf-note (code note)
  "Set the note of the user CODE, in a commit of its own."
  (with-transaction ()
    (let ((user (copy (%pf-user code))))
      (setf (pu-note user) note)
      (save user))))

(defun %pf-call-failing-once (name function)
  "Call FUNCTION while the first call of the engine's NAME signals."
  (let ((failed nil))
    (%af-call-swapping
     name
     (lambda (old)
       (lambda (&rest arguments)
         (unless failed
           (setf failed t)
           (error "~A failed, for a test" name))
         (apply old arguments)))
     function)))

;;; --- A peer's commit is one record ----------------------------------------

(test a-peer-on-disk-has-one-log
  (dolist (role '(:hub :device))
    (%rl-with-store (path)
      (%rl-with-graph (g (%pf-make path role))
        (%pk-commit "one")
        (%pk-commit "two")
        (let ((names (%fd-tx-names g)) (ops (%pf-ops g)))
          ;; Its segments, and the note that the log is a feed.
          (is (member graph-db::*log-feed-name* names :test #'string=)
              "~A" role)
          (is (every (lambda (name)
                       (or (string= name graph-db::*log-feed-name*)
                           (cl-ppcre:scan "^log-[0-9A-F]{16}\\.vgl$"
                                          name)))
                     names)
              "~A: ~S" role names)
          (is (= 2 (length ops)) "~A" role)
          (is (every (lambda (op)
                       (and (= graph-db::+log-peer-op+ (second op))
                            (equalp *pu-dev-origin* (fourth op))
                            (graph-db::op-applied-p g (third op))))
                     ops)
              "~A" role)
          (is (apply #'< (mapcar #'fifth ops)) "~A: its clock rises" role)))
      (is (= graph-db::+log-storage-version+ (%du-version path))))))

(test a-memory-peer-s-journal-is-the-log
  "Since GH #10079, as a peer's on disk.  One that an engine before it
made keeps its .txn files, and its feed is a replication log."
  (%rl-with-store (path)
    (%rl-with-graph (g (apply #'graph-db::make-memory-graph
                              *pu-graph-name* path (%pk-role :device)))
      (%pk-commit "one")
      (%pk-commit "two")
      (is-true (graph-db::commit-log g))
      (is (null (%rl-files g "txn")))
      (is (null (%rl-log-files path)))
      (is (equal '(1 2) (mapcar #'first (%pk-feed g))))))
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :device t))
      (%pk-commit "one")
      (%pk-commit "two")
      (is (null (graph-db::commit-log g)))
      (is (= 2 (length (%rl-files g "txn"))))
      (is (equal '(1 2) (mapcar #'first (%pk-feed g)))))))

(test a-peer-that-cannot-record-its-op-stops
  "GH #10045, its third comment.  The op's record is in the log, and the
store has neither its stamps nor the transaction: the caller gets the
error, no later commit goes ahead, and the next open finishes it from
the record, with its stamps, and as an op the store has applied."
  (%rl-with-store (path)
    (let ((id nil) (op nil))
      (%rl-with-graph (g (%pf-make path :device))
        (%pk-commit "one")
        (%pk-commit "two")
        (setf id (id (%pf-user "two")))
        (%pf-call-failing-once
         'graph-db::record-committed-op
         (lambda ()
           (signals error (%pf-note "two" "changed"))))
        (is (not (null (graph-db::store-stopped g))))
        (signals graph-db:store-not-accepting-error (%pk-commit "three"))
        (is (null (pu-note (%pf-user "two"))))
        (is (null (assoc :note (graph-db::node-field-stamps g id))))
        (let ((ops (%pf-ops g)))
          (is (= 3 (length ops)) "its record is in the log, once")
          (setf op (third ops))
          (is (not (graph-db::op-applied-p g (third op))))))
      (%rl-with-graph (g (%pf-open path :device))
        (is (null (graph-db::store-stopped g)))
        (is (equal "changed" (pu-note (%pf-user "two"))))
        (is (equalp (cons (fifth op) *pu-dev-origin*)
                    (cdr (assoc :note (graph-db::node-field-stamps g id)))))
        (is (graph-db::op-applied-p g (third op)))
        (is (equalp op (third (%pf-ops g))) "the op keeps its identity")
        (is (= 3 (length (%pf-ops g))))
        ;; And a later commit to the same node stands.
        (%pf-note "two" "later")
        (is (= 4 (length (%pf-ops g)))))
      (%rl-with-graph (g (%pf-open path :device))
        (is (equal "later" (pu-note (%pf-user "two"))))
        (is (equal '("one" "two") (%pk-codes g)))))))

(test a-re-homed-op-keeps-its-author-at-a-replay
  "A hub stopped as above while it re-homed an op: its open applies the
op as its author's, and knows it when the device pushes it again."
  (%rl-with-store (path)
    (let ((op nil))
      (%rl-with-graph (g (%pf-make path :hub))
        (%pk-commit "one")
        (setf op (%pk-rehomed g "two"))
        (%pf-call-failing-once
         'graph-db::record-committed-op
         (lambda ()
           (signals error (graph-db::rehome-authored-op g op))))
        (is (not (null (graph-db::store-stopped g))))
        (is (equal '("one") (%pk-codes g))))
      (%rl-with-graph (g (%pf-open path :hub))
        (is (equal '("one" "two") (%pk-codes g)))
        (let ((record (second (%pf-ops g))))
          (is (equalp (list (graph-db::peer-op-op-id op) *pk-author* 40)
                      (subseq record 2 5))))
        (is (equalp *pk-author*
                    (graph-db::get-node-origin g (id (%pf-user "two")))))
        (is (null (graph-db::rehome-authored-op g op))
            "the second push is known")
        (is (= 2 (length (%pf-ops g))))
        (%pk-commit "three")
        (is (< 40 (fifth (third (%pf-ops g))))
            "the hub's clock is past the op it took in")))))

(test a-peer-s-last-op-is-applied-again-at-an-open
  "Killed after its apply and before its mark, as far as a test can
leave it: the open applies the record over what is there."
  (%rl-with-store (path)
    (let ((ops nil) (stamps nil) (id nil))
      (let ((g (%pf-make path :device)))
        (let ((*graph* g))
          (%pk-commit "one")
          (%pf-note "one" "noted")
          (setf ops (%pf-ops g)
                id (id (%pf-user "one"))
                stamps (graph-db::node-field-stamps g id))
          (close-graph g :snapshot-p nil))
        (leave-last-commit-to-replay g))
      (%rl-with-graph (g (%pf-open path :device))
        (is (equal "noted" (pu-note (%pf-user "one"))))
        (is (equalp ops (%pf-ops g)))
        (is (equalp stamps (graph-db::node-field-stamps g id)))
        (is (= (first (second ops))
               (graph-db::load-highest-transaction-id g)))))))

(test a-refused-peer-commit-leaves-no-record
  (%rl-with-store (path)
    (%rl-with-graph (g (%pf-make path :device))
      (%pk-commit "one")
      (let ((ops (%pf-ops g)))
        (%du-call-with-failing-log-writes
         g (lambda ()
             (signals graph-db:log-append-error (%pk-commit "two"))))
        (is (equalp ops (%pf-ops g)))
        (is (equal '("one") (%pk-codes g)))
        (is (null (graph-db::store-stopped g)))
        ;; And on.
        (%pk-commit "two")
        (is (= 2 (length (%pf-ops g))))
        (is (< (fifth (first ops)) (fifth (second (%pf-ops g)))))))))

(test an-older-peer-s-leftover-file-is-applied-whole
  "A device of the files' engine, killed in its second commit: this
engine's open applies the file with its op, stamps the store, and goes
on in a commit log, with the older feed before it."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :device nil))
      (%pk-commit "one")
      (%rl-kill-at g 0 (lambda () (%pk-commit "two"))))
    (%oh-leave-marker path)
    (is (= 3 (%du-version path)))
    (%rl-with-graph (g (%pf-open path :device))
      (is (equal '("one" "two") (%pk-codes g)))
      (let ((older (%pk-feed g)))
        (is (equal '(1 2) (mapcar #'first older)))
        (is (every (lambda (op) (graph-db::op-applied-p g (second op)))
                   older))
        (is (null (%rl-files g "txn")))
        (let ((logs (mapcar #'%rl-octets (%rl-files g "log"))))
          (%pk-commit "three")
          (is (equalp logs (mapcar #'%rl-octets (%rl-files g "log")))
              "nothing more is written to a replication log"))
        (let ((ops (%pf-ops g)))
          (is (= 1 (length ops)))
          (is (= graph-db::+log-peer-op+ (second (first ops))))
          (is (< (fourth (second older)) (fifth (first ops)))))
        ;; The whole feed, the older engine's first.
        (let ((ids '()))
          (graph-db::map-peer-ops
           (lambda (meta header writes)
             (declare (ignore meta writes))
             (push (graph-db::transaction-id (%sv-header header)) ids))
           g :upto :appended)
          (is (equal '(1 2 3) (reverse ids))))
        ;; And up to an id inside the older engine's part.
        (let ((ids '()))
          (graph-db::map-peer-ops
           (lambda (meta header writes)
             (declare (ignore meta writes))
             (push (graph-db::transaction-id (%sv-header header)) ids))
           g :upto 1)
          (is (equal '(1) ids)))))
    (is (= graph-db::+log-storage-version+ (%du-version path)))))

;;; --- The feed is read from the log ----------------------------------------

(test a-peer-s-feed-is-the-ops-of-its-log
  (%rl-with-store (path)
    (%rl-with-graph (g (%pf-make path :device :durability :relaxed))
      (dolist (code '("one" "two" "three"))
        (%pk-commit code))
      (flet ((feed (&rest keys)
               (let ((ops '()))
                 (apply #'graph-db::map-peer-ops
                        (lambda (meta header writes)
                          (push (list (graph-db::transaction-id
                                       (%sv-header header))
                                      (nth-value
                                       1 (graph-db::deserialize-peer-meta
                                          meta))
                                      (length writes))
                                ops))
                        g keys)
                 (reverse ops))))
        (let ((ops (%pf-ops g)))
          (is (equalp (mapcar (lambda (op) (list (first op) (third op) 1))
                              ops)
                      (feed :upto :appended))
              "the ids are in the headers, the identities the records'")
          (is (equal (list (first (third ops)))
                     (mapcar #'first (feed :above (first (second ops))
                                           :upto :appended))))
          (is (equal (list (first (first ops)))
                     (mapcar #'first (feed :upto (first (first ops))))))
          ;; By itself: what is flushed.
          (graph-db::commit-log-flush (graph-db::commit-log g))
          (%fd-call-with-held-flushes
           g (lambda (let-through)
               (declare (ignore let-through))
               (%pk-commit "four")
               (is (= 3 (length (feed))))
               (is (= 4 (length (feed :upto :appended)))))))))))

;;; --- A hub answers after a flush ------------------------------------------
;;; The hub is peer-disclosure-tests', the device a script on a socket.

(defun %pf-read-pull (socket)
  "Read a pull from SOCKET.  => the ids of the nodes shipped, the ids of
the authored ops streamed, as their headers have them, and the cursor."
  (let ((shipped '()) (authored '()))
    (loop
      (let* ((packet (graph-db::read-packet socket))
             (type (aref packet 9)))
        (cond ((= type graph-db::+plist-packet-type-code+)
               (return (values (nreverse shipped) (nreverse authored)
                               (getf (graph-db::deserialize-plist-packet
                                      packet)
                                     :cursor))))
              ((= type graph-db::+peer-purge-type-code+))
              (t
               (multiple-value-bind (origin op-id lamport op-class)
                   (graph-db::deserialize-peer-meta packet)
                 (declare (ignore origin lamport))
                 (let ((header (graph-db::deserialize-tx-header-vector
                                (graph-db::read-packet socket))))
                   (if (= op-class graph-db::+peer-op-state-create+)
                       (push op-id shipped)
                       (push (graph-db::transaction-id header) authored))
                   (loop repeat (graph-db::write-count header)
                         do (graph-db::read-packet socket))))))))))

(defun %pf-serve (hub socket &optional (cursor 0))
  "Serve the device a pull from CURSOR on a thread.  => the thread, whose
value is the error it ended with, or NIL."
  (let ((device (graph-db::find-peer-device hub *ds-origin*)))
    (bt:make-thread
     (lambda ()
       (let ((*graph* hub))
         (unwind-protect
              (handler-case
                  (progn (graph-db::peer-pull-phase hub socket device
                                                    :min-cursor cursor)
                         nil)
                (error (c) c))
           (ignore-errors (usocket:socket-close socket)))))
     :name "feed test pull")))

(defun %pf-pull (hub &optional (cursor 0) before-answer)
  "Pull from the hub as the device, and acknowledge.  => what
%PF-READ-PULL gives.  BEFORE-ANSWER is called, with the socket, once the
pull is under way."
  (%sv-with-socket-pair (near far)
    (let ((session (%pf-serve hub far cursor)))
      (when before-answer (funcall before-answer near))
      (multiple-value-bind (shipped authored frontier)
          (handler-case (%pf-read-pull near)
            (error (c)
              (error "~A; the hub: ~A" c (bt:join-thread session))))
        (graph-db::peer-write-plist
         (list :created (graph-db::peer-ids->string shipped)
               :purged "" :pull-cursor frontier)
         near)
        (bt:join-thread session)
        (values shipped authored frontier)))))

(test a-pull-waits-for-the-log-s-flush
  "A pull ships the store's state: on a relaxed hub whose flush is held,
no packet leaves, and the frontier the device is given is flushed."
  (with-ds-hub (hub restart)
    (setf (graph-db::graph-durability hub) :relaxed)
    (let ((log (graph-db::commit-log hub)))
      (%fd-call-with-held-flushes
       hub
       (lambda (let-through)
         (toy-person "p")
         (multiple-value-bind (shipped authored frontier)
             (%pf-pull hub 0
                       (lambda (near)
                         (is (null (graph-db::wait-for-socket near 1)))
                         (is (= 0 (graph-db::commit-log-flushed-id log)))
                         (funcall let-through)))
           (declare (ignore authored))
           (is (= 1 (length shipped)))
           (is (plusp frontier))
           ;; Every commit here wrote, so the frontier is a record's
           ;; id; one that only read would draw an id with no record.
           (is (<= frontier (graph-db::commit-log-flushed-id log)))))))))

(defun %pf-push (hub ops seq before-ack)
  "Push OPS, an update or a list of them, to the hub as the device's ops
SEQ and after.  BEFORE-ACK is called with the socket once they are
sent.  => the push-ack, or the error that ended the hub's session."
  (let ((ops (if (listp ops) ops (list ops))))
    (dolist (op ops)
      (let ((write (first (graph-db::peer-op-writes op))))
        (dolist (node (list (graph-db::node write)
                            (graph-db::old-node write)))
          (setf (graph-db::bytes node)
                (graph-db::serialize (graph-db::data node))))))
    (%sv-with-socket-pair (near far)
      (let ((session
              (bt:make-thread
               (lambda ()
                 (let ((*graph* hub))
                   (unwind-protect
                        (handler-case
                            (progn
                              (graph-db::peer-receive-push
                               hub far
                               (graph-db::find-peer-device hub *ds-origin*))
                              nil)
                          (error (c) c))
                     (ignore-errors (usocket:socket-close far)))))
               :name "feed test push")))
        ;; A hub that refuses the push hangs up before it has read it:
        ;; its error is the answer then, not the write's.
        (handler-case
            (progn
              (loop for op in ops
                    for id from seq
                    for write = (first (graph-db::peer-op-writes op))
                    do (graph-db::write-packet
                        (graph-db::serialize-peer-meta
                         *ds-origin* (graph-db::peer-op-op-id op)
                         (graph-db::peer-op-lamport op)
                         graph-db::+peer-op-authored+)
                        near)
                       (graph-db::write-packet
                        (graph-db::tx-header-vector
                         (make-instance 'graph-db::tx-header
                                        :transaction-id id
                                        :writes (list write)
                                        :graph hub))
                        near)
                       (graph-db::write-packet
                        (graph-db::tx-write-vector write) near))
              (graph-db::peer-write-plist (list :peer-control :push-end)
                                          near))
          ((or stream-error usocket:socket-error) (c)
            (return-from %pf-push (or (bt:join-thread session)
                                      (error c)))))
        (when before-ack (funcall before-ack near))
        (let ((ack (handler-case
                       (getf (graph-db::read-plist-packet near) :push-ack)
                     (error () nil))))
          (or ack (bt:join-thread session)))))))

(defun %pf-edit-op (id age lamport)
  "An op of the device's that sets the age of the person ID."
  (let ((person (lookup-vertex id)))
    (make-authored-op person
                      `((:name . ,(slot-value person 'name))
                        (:age . ,(slot-value person 'age)))
                      `((:name . ,(slot-value person 'name)) (:age . ,age))
                      lamport *ds-origin*)))

(test an-op-is-flushed-before-it-is-acknowledged
  "On a relaxed hub too: a device that was told its op was taken does
not push it again, so the hub's disk must have it by then."
  (with-ds-hub (hub restart)
    (setf (graph-db::graph-durability hub) :relaxed)
    (let* ((id (toy-person "p"))
           (log (graph-db::commit-log hub)))
      (graph-db::commit-log-flush log)
      (let ((flushed (graph-db::commit-log-flushed-id log)))
        (%fd-call-with-held-flushes
         hub
         (lambda (let-through)
           (is (eql 7
                    (%pf-push
                     hub (%pf-edit-op id 30 50) 7
                     (lambda (near)
                       (is (null (graph-db::wait-for-socket near 1)))
                       ;; Taken, and not on the disk.
                       (is (eql 30 (second (toy-shows id))))
                       (is (= flushed (graph-db::commit-log-flushed-id log)))
                       (funcall let-through)))))
           (is (< flushed (graph-db::commit-log-flushed-id log)))))))))

(test a-push-waits-for-one-flush-not-for-each-op
  "GH #10098: on a hub at the default level the ops of a push are all
taken before any flush is let through, and acknowledged after one."
  (with-ds-hub (hub restart)
    (let* ((p (toy-person "p"))
           (q (toy-person "q"))
           (log (graph-db::commit-log hub)))
      (is (eq :flushed (graph-db::graph-durability hub)))
      (graph-db::commit-log-flush log)
      (let ((flushed (graph-db::commit-log-flushed-id log)))
        (%fd-call-with-held-flushes
         hub
         (lambda (let-through)
           (is (eql 8
                    (%pf-push
                     hub (list (%pf-edit-op p 30 50) (%pf-edit-op q 31 51))
                     7
                     (lambda (near)
                       (is (null (graph-db::wait-for-socket near 1)))
                       (is (eql 30 (second (toy-shows p))))
                       (is (eql 31 (second (toy-shows q))))
                       (is (= flushed
                              (graph-db::commit-log-flushed-id log)))
                       (funcall let-through)))))
           (is (< flushed (graph-db::commit-log-flushed-id log)))))))))

(test a-strict-hub-flushes-each-op-of-a-push
  "GH #10098: its record is on the disk before an op is applied, in a
push as anywhere."
  (with-ds-hub (hub restart)
    (let* ((p (toy-person "p"))
           (q (toy-person "q"))
           (log (graph-db::commit-log hub))
           (before (second (toy-shows p))))
      (setf (graph-db::graph-durability hub) :strict)
      (graph-db::commit-log-flush log)
      (%fd-call-with-held-flushes
       hub
       (lambda (let-through)
         (is (eql 8
                  (%pf-push
                   hub (list (%pf-edit-op p 30 50) (%pf-edit-op q 31 51))
                   7
                   (lambda (near)
                     (is (null (graph-db::wait-for-socket near 1)))
                     (is (eql before (second (toy-shows p))))
                     (funcall let-through)))))
         (is (eql 30 (second (toy-shows p))))
         (is (eql 31 (second (toy-shows q)))))))))

(test a-hub-in-doubt-acknowledges-nothing
  "Its flush fails: the device gets no word, keeps its op, and pushes it
again once the hub has been opened; the hub has it once."
  ;; The flush that fails is the push's own, not the log's thread's.
  ;; From before the first commit: that one wakes the thread too.
  (%tl-with ((graph-db::*log-flush-interval* 60))
    (with-ds-hub (hub restart)
      (setf (graph-db::graph-durability hub) :relaxed)
      (let* ((id (toy-person "p"))
             (op (%pf-edit-op id 30 50))
             (device (graph-db::find-peer-device hub *ds-origin*)))
        (graph-db::commit-log-flush (graph-db::commit-log hub))
        (%du-call-with-failing-log-flushes
         hub (lambda ()
               (is (typep (%pf-push hub op 7 nil)
                          'graph-db:commit-not-durable))))
        (is (= 0 (graph-db::peer-device-push-ack device)))
        (is (not (null (graph-db::store-stopped hub))))
        (restart)
        (is (eql 30 (second (toy-shows id))))
        (let ((ops (length (%pk-feed hub))))
          (is (eql 7 (%pf-push hub op 7 nil)))
          (is (= ops (length (%pk-feed hub)))
              "it is known, and taken once")
          (is (eql 30 (second (toy-shows id)))))))))

(test a-hub-in-doubt-answers-no-pull
  "Its flush fails: no packet of the pull leaves, and the session ends
with the error."
  ;; The flush that fails is the pull's own, not the log's thread's:
  ;; that one would stop the store first, and the pull be refused.
  ;; From before the first commit: that one wakes the thread too.
  (%tl-with ((graph-db::*log-flush-interval* 60))
    (with-ds-hub (hub restart)
      (setf (graph-db::graph-durability hub) :relaxed)
      (toy-person "p")
      (graph-db::commit-log-flush (graph-db::commit-log hub))
      (%du-call-with-failing-log-flushes
       hub (lambda ()
             (toy-person "q")
             (%sv-with-socket-pair (near far)
               (let ((session (%pf-serve hub far)))
                 (is (typep (bt:join-thread session)
                            'graph-db:commit-not-durable))
                 (is (null (ignore-errors
                            (graph-db::read-packet near))))))))
      (is (not (null (graph-db::store-stopped hub)))))))

(test a-stopped-hub-answers-no-pull-and-takes-no-push
  "A commit of its own was not applied whole: its state is not to be
shipped, nor another device's op put on top of it."
  (with-ds-hub (hub restart)
    (let* ((id (toy-person "p"))
           (op (%pf-edit-op id 30 50))
           (device (graph-db::find-peer-device hub *ds-origin*)))
      (graph-db::stop-store hub "a test stopped it")
      (%sv-with-socket-pair (near far)
        (let ((session (%pf-serve hub far)))
          (is (typep (bt:join-thread session)
                     'graph-db:store-not-accepting-error))
          (is (null (ignore-errors (graph-db::read-packet near))))))
      (is (typep (%pf-push hub op 7 nil)
                 'graph-db:store-not-accepting-error))
      (is (= 0 (graph-db::peer-device-push-ack device)))
      (is (eql 1 (second (toy-shows id)))))))

(test a-held-node-s-edits-come-from-the-log
  (with-ds-hub (hub restart)
    (let ((id (toy-person "p")))
      (multiple-value-bind (shipped authored cursor) (%pf-pull hub)
        (is (= 1 (length shipped)))
        (is (null authored))
        (dolist (age '(2 3 4)) (toy-set id 'age age))
        (let ((due (mapcar #'first (last (%pk-feed hub) 3))))
          (multiple-value-bind (shipped authored frontier)
              (%pf-pull hub cursor)
            (is (null shipped) "it is held, and not shipped again")
            (is (equal due authored))
            (is (= frontier (first (last due))))))))))

(test an-older-hub-s-feed-is-read-first
  "Two edits in the replication log of a hub of the files' engine, a
third in this engine's commit log: a device behind all three is sent
them in order."
  (let ((id nil) (cursor nil))
    (with-temp-directory (dir)
      (let ((old (let ((graph-db::*commits-to-files-p* t))
                   (ds-open #'make-graph dir))))
        (unwind-protect
             (let ((*graph* old))
               (ds-register old)
               (setf id (toy-person "p")
                     cursor (nth-value 2 (%pf-pull old)))
               (toy-set id 'age 2)
               (toy-set id 'age 3))
          (close-graph old :snapshot-p nil)
          (collect-garbage)))
      (let ((new (ds-open #'open-graph dir)))
        (unwind-protect
             (let ((*graph* new))
               (ds-register new :manifest (list id))
               (is (not (null (graph-db::commit-log new))))
               (toy-set id 'age 4)
               (let ((due (mapcar #'first (last (%pk-feed new) 3))))
                 (multiple-value-bind (shipped authored)
                     (%pf-pull new cursor)
                   (is (null shipped))
                   (is (equal due authored))
                   (is (apply #'< authored)))))
          (close-graph new :snapshot-p nil)
          (collect-garbage))))))

;;; --- A device pushes what is flushed --------------------------------------

(defun %pf-unpushed (g &rest keys)
  "The ids of the ops the device G has to push, by MAP-UNPUSHED-OPS's
KEYS."
  (let ((ids '()))
    (apply #'graph-db::map-unpushed-ops
           (lambda (meta header writes)
             (declare (ignore meta writes))
             (push (graph-db::transaction-id (%sv-header header)) ids))
           g keys)
    (nreverse ids)))

(defun %pf-read-push (socket)
  "Read a device's push from SOCKET, to its end.  => the ids of its ops."
  (let ((ids '()))
    (loop
      (let* ((packet (graph-db::read-packet socket))
             (type (aref packet 9)))
        (cond ((= type graph-db::+plist-packet-type-code+)
               (return (nreverse ids)))
              (t
               (let ((header (graph-db::deserialize-tx-header-vector
                              (graph-db::read-packet socket))))
                 (push (graph-db::transaction-id header) ids)
                 (loop repeat (graph-db::write-count header)
                       do (graph-db::read-packet socket)))))))))

(test a-device-pushes-nothing-its-disk-lacks
  "A relaxed device whose flush is held: its op has returned, and no
packet of it leaves until the flush is through."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pf-make path :device :durability :relaxed))
      (let ((log (graph-db::commit-log g)))
        (%sv-with-socket-pair (hub device)
          (%fd-call-with-held-flushes
           g (lambda (let-through)
               (%pk-commit "one")
               (let* ((seq (graph-db::load-highest-transaction-id g))
                      (push (bt:make-thread
                             (lambda ()
                               (handler-case
                                   (graph-db::peer-push-phase g device)
                                 (error (c) c)))
                             :name "feed test push")))
                 (is (null (graph-db::wait-for-socket hub 1)))
                 (is (= 0 (graph-db::commit-log-flushed-id log)))
                 (funcall let-through)
                 (is (equal (list seq) (%pf-read-push hub)))
                 (is (= seq (graph-db::commit-log-flushed-id log)))
                 (graph-db::peer-write-plist
                  (list :peer-control :push-ack :push-ack seq) hub)
                 (is (eql seq (bt:join-thread push)))
                 (is (= seq (graph-db::load-peer-push-ack g)))))))))))

(test an-unflushed-op-is-still-unpushed
  "A purge and a compaction go by all that is appended."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pf-make path :device :durability :relaxed))
      (%fd-call-with-held-flushes
       g (lambda (let-through)
           (declare (ignore let-through))
           (%pk-commit "one")
           (let ((seq (graph-db::load-highest-transaction-id g))
                 (id (id (%pf-user "one"))))
             (is (null (%pf-unpushed g)) "by itself: what is flushed")
             (is (equal (list seq) (%pf-unpushed g :upto :appended)))
             (is-true (gethash id (graph-db::unpushed-node-ids g)))
             (is-true (funcall (graph-db::make-unpushed-test g) id))
             (signals graph-db::device-not-compactable
               (graph-db::compact-device g))))))))

(test a-compacted-device-pushes-nothing
  "A device that has pulled and pushed nothing: the new store's log
holds no op, whatever the compaction left in it, and the next push has
the device's next op and no other."
  (%rl-with-store (path)
    (let ((g (%pf-make path :device)))
      (let ((*graph* g))
        (dolist (code '("one" "two" "three"))
          (graph-db::apply-peer-authored-op g (%pk-rehomed g code)))
        (is (= 0 (graph-db::load-peer-push-ack g)))
        (is (null (%pf-unpushed g :upto :appended))))
      (graph-db::compact-device g))
    (%rl-with-graph (g (%pf-open path :device))
      (is (equal '("one" "three" "two") (%pk-codes g)))
      ;; Today the compaction leaves no record at all: it loads the
      ;; new store without a log.
      (is (every (lambda (op) (= graph-db::+log-transaction+ (second op)))
                 (%pf-ops g)))
      (is (null (%pf-unpushed g :upto :appended)))
      (%pk-commit "four")
      (is (equal (list (graph-db::load-highest-transaction-id g))
                 (%pf-unpushed g))))))

(test a-memory-device-knows-what-it-has-to-push
  "Its feed is a replication log until GH #10079: the test of what is
unpushed goes by that log's size."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :device t))
      (let ((unpushed-p (graph-db::make-unpushed-test g)))
        (%pk-commit "one")
        (let ((one (id (%pf-user "one"))))
          (is-true (funcall unpushed-p one))
          (%pk-commit "two")
          (is-true (funcall unpushed-p (id (%pf-user "two"))))
          (graph-db::persist-peer-push-ack
           (graph-db::load-highest-transaction-id g) g)
          (funcall unpushed-p)
          (is-false (funcall unpushed-p one)))))))

(test a-master-sends-a-peer-s-op-without-its-identity
  "A store that was a device, opened as a master: a slave is sent the
header and the writes of the op's record, and nothing of what follows
them there."
  (%rl-with-store (path)
    (let ((id nil))
      (%rl-with-graph (g (%pf-make path :device))
        (%pk-commit "one")
        (setf id (graph-db::load-highest-transaction-id g)))
      (%rl-with-graph (g (open-graph *pu-graph-name* path
                                     :buffer-pool-size 1000
                                     :master-p t :replication-port 0
                                     :replication-key "k"))
        (is (= graph-db::+log-peer-op+ (second (first (%pf-ops g)))))
        (%pk-commit "two")
        (%fd-call-with-session
         g 0
         (lambda (client session)
           (declare (ignore session))
           ;; Each read whole: a stray packet would be no header.
           (is (equal (list id (graph-db::load-highest-transaction-id g))
                      (%fd-take client 2)))
           (is (null (%fd-next client 1/2)))))))))

(test a-store-that-was-plain-pushes-its-ops-only
  (%rl-with-store (path)
    (%rl-with-graph (g (make-graph *pu-graph-name* path
                                   :buffer-pool-size 1000))
      (%pk-commit "one")
      (%pk-commit "two"))
    (%rl-with-graph (g (%pf-open path :device))
      (is (null (%pf-unpushed g :upto :appended)))
      (%pk-commit "three")
      (is (equal (list graph-db::+log-transaction+
                       graph-db::+log-transaction+ graph-db::+log-peer-op+)
                 (mapcar #'second (%pf-ops g))))
      (is (equal (list (graph-db::load-highest-transaction-id g))
                 (%pf-unpushed g))))))

(test a-device-opened-plain-keeps-its-unpushed-ops
  "Its feed is a fact of the store, not of the open: opened as a plain
store between two syncs, with a commit there, it retires no segment,
and every op it has yet to push is still in its log."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pf-make path :device))
      (%pk-commit "one"))
    (%rl-with-graph (g (%pf-open path :device))
      (%pk-commit "two"))
    (dotimes (i 2)
      (%rl-with-graph (g (open-graph *pu-graph-name* path
                                     :buffer-pool-size 1000))
        (when (zerop i) (%pk-commit "three"))))
    (%rl-with-graph (g (%pf-open path :device))
      (is (= 2 (length (%pf-unpushed g :upto :appended))))
      (is (equal '("one" "three" "two") (%pk-codes g))))))

(test a-stopped-device-s-writer-passes-a-pull-over
  "Through the device's single writer, as a sync brings it: the pull's
barrier is answered with the refusal, nothing of the pull is applied,
its cursor stays, and the writer lives."
  (with-pv-device (g dir)
    (let ((edited (gen-id)))
      (pv-ship g edited (pv-data "old" 0.5 0.5))
      (graph-db::stop-store g "a test stopped it")
      (let* ((pull (graph-db::make-peer-pull))
             (edit (graph-db::make-peer-op
                    :kind :authored :pull pull
                    :op-id (graph-db::gen-op-id) :origin *pv-hub-origin*
                    :lamport (incf *pv-epoch*) :tx-id *pv-epoch*
                    :writes (list (pv-update g edited
                                             (pv-data "old" 0.5 0.5)
                                             (pv-data "new" 0.5 0.5)))))
             (barrier (graph-db::make-peer-op
                       :kind :barrier :pull pull :tx-id (incf *pv-epoch*)
                       :reply (graph-db::make-mailbox))))
        (dolist (op (list edit barrier))
          (graph-db::send-message (graph-db::peer-writer-mailbox g) op))
        (is (typep (graph-db::receive-message
                    (graph-db::peer-op-reply barrier) :timeout 30)
                   'graph-db:store-not-accepting-error))
        (is (equal "old" (title (lookup-vertex edited))))
        (is (= 0 (graph-db::load-peer-pull-cursor g)))
        (is (bt:thread-alive-p (graph-db::peer-writer-thread g)))))))

(test a-device-s-writer-that-errs-keeps-its-error
  "GH #10097: an op the writer cannot take ends its thread, not the
image; the device keeps the error, and a sync's wait sees that the
writer is gone."
  (with-pv-device (g dir)
    (graph-db::send-message (graph-db::peer-writer-mailbox g)
                            (graph-db::make-peer-op :kind :no-such-kind))
    (is-true (%sv-wait (lambda ()
                         (not (bt:thread-alive-p
                               (graph-db::peer-writer-thread g))))))
    (is (typep (graph-db:replication-ended-by g) 'error))
    (signals error
      (graph-db::%peer-await-barrier g (graph-db::make-mailbox) 1/20 5))))

(test a-hub-whose-port-is-taken-keeps-the-error
  "GH #10097: as a master's listener."
  (let ((other (graph-db::listen-on-port 0)))
    (unwind-protect
         (with-temp-directory (dir)
           (let ((g (%pf-make (namestring dir) :hub :replication-port
                              (usocket:get-local-port other))))
             (unwind-protect
                  (progn
                    (is-true (%sv-wait
                              (lambda ()
                                (graph-db:replication-ended-by g))))
                    (is (typep (graph-db:replication-ended-by g)
                               'usocket:address-in-use-error)))
               (close-graph g :snapshot-p nil)
               (collect-garbage))))
      (usocket:socket-close other))))

(test a-stopped-device-refuses-a-pull
  "What a hub sends is not applied over a commit that was not applied
whole."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pf-make path :device))
      (%pk-commit "one")
      (graph-db::stop-store g "a test stopped it")
      (signals graph-db:store-not-accepting-error
        (graph-db::apply-peer-authored-op g (%pk-rehomed g "pulled")))
      (is (equal '("one") (%pk-codes g))))))

;;; --- A power loss, as far as the feed goes --------------------------------

(test no-pull-is-ahead-of-the-hub-s-disk
  "The spec's test 3, for a hub: four threads commit to a relaxed hub
while a device pulls again and again.  Each frontier it is given is at
or below the log's flushed id, which is what a power loss leaves.  The
log's own thread is slowed to two seconds, so that a pull's flush is the
one that counts."
  (with-ds-hub (hub restart)
    (setf (graph-db::graph-durability hub) :relaxed)
    (let ((log (graph-db::commit-log hub))
          (system graph-db::*system-directory*)
          (registry graph-db::*type-registry*)
          (interval graph-db::*log-flush-interval*)
          (frontiers '()) (ahead '()) (pulls 0))
      ;; For the log's thread too.
      (setf graph-db::*log-flush-interval* 2)
      (unwind-protect
       (let ((writers
              (loop for w below 4
                    collect (let ((w w))
                              (bt:make-thread
                               (lambda ()
                                 (let ((*graph* hub)
                                       (graph-db::*system-directory* system)
                                       (graph-db::*type-registry* registry))
                                   ;; Until two pulls are through at
                                   ;; least: the test is of pulls beside
                                   ;; commits, on any machine.
                                   (loop for i from 0
                                         while (and (< i 5000)
                                                    (or (< i 25)
                                                        (< pulls 2)))
                                         do (toy-person
                                             (format nil "w~D-~D" w i)))))
                               :name "feed test writer")))))
        (loop with cursor = 0
              while (some #'bt:thread-alive-p writers)
              do (multiple-value-bind (shipped authored frontier)
                     (%pf-pull hub cursor)
                   (declare (ignore shipped authored))
                   (push frontier frontiers)
                   (incf pulls)
                   (unless (<= frontier
                               (graph-db::commit-log-flushed-id log))
                     (push frontier ahead))
                   (setf cursor frontier)))
        (mapc #'bt:join-thread writers))
        (setf graph-db::*log-flush-interval* interval))
      (is (< 1 (length frontiers)))
      (is (apply #'>= frontiers))
      (is (null ahead) "~D pulls were ahead of the disk" (length ahead)))))

;;; --- What a hub's and a device's log let go of (GH #10080) ----------------
;;; The spec's section 17.  A hub keeps *LOG-KEEP-SIZE* by default, 0 here.

(defun %pf-starts-above (g)
  (graph-db::commit-log-starts-above (graph-db::commit-log g)))

(test a-hub-keeps-what-a-pull-is-reading
  (%tl-with ((graph-db::*log-segment-size* 400)
             (graph-db::*log-keep-size* 0))
    (with-ds-hub (hub restart)
      (let ((id (toy-person "p")))
        (multiple-value-bind (shipped authored cursor)
            (%pf-pull
             hub 0
             (lambda (near)
               (declare (ignore near))
               ;; The pull is a reader, at its cursor.
               (is-true (%lg-wait-until
                         (lambda () (graph-db::log-readers hub)) 5))
               (is (equal '(0) (mapcar #'funcall
                                       (graph-db::log-readers hub))))
               (dolist (age '(2 3 4 5 6 7 8 9)) (toy-set id 'age age))
               (is (< 3 (length (%fd-segments hub))))
               (is (= 0 (graph-db::retire-log hub)))
               (is (= 0 (%pf-starts-above hub)))))
          (declare (ignore shipped authored cursor))
          ;; Answered and acknowledged: nobody reads, and nothing is kept.
          (is (null (graph-db::log-readers hub)))
          (is-true (%lg-wait-until
                    (lambda () (= 1 (length (%fd-segments hub)))) 5))
          (is (plusp (%pf-starts-above hub))))))))

(test a-hub-keeps-a-size-by-default
  (%tl-with ((graph-db::*log-segment-size* 400))
    (with-ds-hub (hub restart)
      (let ((id (toy-person "p")))
        (dolist (age '(2 3 4 5 6 7 8 9)) (toy-set id 'age age))
        (is (= graph-db::*log-keep-size*
               (graph-db::graph-log-keep-size hub)))
        (is (= 0 (graph-db::retire-log hub)))
        (is (= 0 (%pf-starts-above hub)))
        (is (= 9 (length (%pk-feed hub)))))))
  ;; With none to keep, a close and an open leave the last.
  (%tl-with ((graph-db::*log-segment-size* 400)
             (graph-db::*log-keep-size* 0))
    (with-ds-hub (hub restart)
      (let ((id (toy-person "p")))
        (dolist (age '(2 3 4 5 6 7 8 9)) (toy-set id 'age age))
        (restart)
        (is (= 1 (length (%fd-segments hub))))
        (is (null (%pk-feed hub)))
        (is (= 9 (%pf-starts-above hub)))))))

(defun %pf-device-with-ops (path count)
  "A device at PATH with COUNT ops, each in a segment of its own.  =>
the store, open."
  (let* ((g (%pf-make path :device))
         (*graph* g))
    (dotimes (i count) (%pk-commit (format nil "u~D" i)))
    g))

(test a-device-lets-go-of-what-its-hub-acknowledged
  (%tl-with ((graph-db::*log-segment-size* 100))
    (%rl-with-store (path)
      (%rl-with-graph (g (%pf-device-with-ops path 5))
        (let ((ids (mapcar #'first (%pf-ops g))))
          (is (= 5 (length (%fd-segments g))))
          ;; What a push leaves: the hub has the first three.
          (graph-db::persist-peer-push-ack (third ids) g)
          (is (= 3 (graph-db::retire-log g)))
          (is (equal (nthcdr 3 ids) (mapcar #'first (%pf-ops g))))
          (is (equal (nthcdr 3 ids) (%pf-unpushed g :upto :appended)))
          (is (= (third ids) (%pf-starts-above g)))))
      ;; And so at an open and a close.
      (%rl-with-graph (g (%pf-open path :device))
        (is (= 2 (length (%pf-unpushed g :upto :appended))))
        (graph-db::persist-peer-push-ack
         (first (first (last (%pf-ops g)))) g))
      (%rl-with-graph (g (%pf-open path :device))
        (is (null (%pf-unpushed g :upto :appended)))
        (is (= 1 (length (%fd-segments g))))))))

(test a-device-that-has-not-pushed-keeps-its-log
  (%tl-with ((graph-db::*log-segment-size* 100))
    (%rl-with-store (path)
      (%rl-with-graph (g (%pf-device-with-ops path 5))
        (is (= 0 (graph-db::retire-log g)))
        (is (= 5 (length (%pf-unpushed g :upto :appended)))))
      (%rl-with-graph (g (%pf-open path :device))
        (is (= 5 (length (%pf-unpushed g :upto :appended))))
        (is (= 0 (%pf-starts-above g)))))))

;;; --- A device that is behind its hub's log (GH #10080) --------------------
;;; The spec's section 17: it is sent its whole scope, and the hub takes
;;; as its manifest what it acknowledges.

(defun %pf-pull-as (hub cursor &key full (created #'identity))
  "%PF-PULL from CURSOR; with FULL as a pull the device asked to be
whole.  The device says it created (CREATED shipped) of the nodes it was
shipped, and moves its cursor to the frontier."
  (let ((device (graph-db::find-peer-device hub *ds-origin*)))
    (%sv-with-socket-pair (near far)
      (let ((session
              (bt:make-thread
               (lambda ()
                 (let ((*graph* hub))
                   (unwind-protect
                        (handler-case
                            (progn (graph-db::peer-pull-phase
                                    hub far device
                                    :min-cursor cursor :full-resync-p full)
                                   nil)
                          (error (c) c))
                     (ignore-errors (usocket:socket-close far)))))
               :name "feed test pull")))
        (multiple-value-bind (shipped authored frontier)
            (handler-case (%pf-read-pull near)
              (error (c)
                (error "~A; the hub: ~A" c (bt:join-thread session))))
          (graph-db::peer-write-plist
           (list :created (graph-db::peer-ids->string
                           (funcall created shipped))
                 :purged "" :pull-cursor frontier)
           near)
          (bt:join-thread session)
          (values shipped authored frontier))))))

(defun %pf-manifest (hub)
  (graph-db::peer-device-manifest
   (graph-db::find-peer-device hub *ds-origin*)))

(defun %pf-same-ids-p (ids others)
  (and (= (length ids) (length others))
       (null (set-difference ids others :test #'equalp))))

(defmacro %pf-with-hub-left-behind ((hub p q cursor) &body body)
  "BODY with HUB a hub whose device holds the persons P and Q and has
the cursor CURSOR, and whose log has since gone on past it."
  `(%tl-with ((graph-db::*log-segment-size* 400)
              (graph-db::*log-keep-size* 0))
     (with-ds-hub (,hub restart)
       (let* ((,p (toy-person "p"))
              (,q (toy-person "q"))
              (,cursor (nth-value 2 (%pf-pull ,hub))))
         (dolist (age '(2 3 4 5 6 7 8 9)) (toy-set ,p 'age age))
         (graph-db::retire-log ,hub)
         (assert (< ,cursor (graph-db::feed-starts-above ,hub)))
         (assert (%pf-same-ids-p (list ,p ,q) (%pf-manifest ,hub)))
         ,@body))))

(test a-device-behind-the-log-s-start-gets-its-scope
  (%pf-with-hub-left-behind (hub p q cursor)
    (let ((said nil))
      (multiple-value-bind (shipped authored frontier)
          (let (values)
            (setf said (%fd-logged-during
                        (lambda ()
                          (setf values
                                (multiple-value-list
                                 (%pf-pull-as hub cursor))))))
            (values-list values))
        ;; A create for every node in its scope, and no op of the log:
        ;; the ops between are gone.
        (is (%pf-same-ids-p (list p q) shipped))
        (is (null authored))
        (is (< cursor frontier))
        (is (search "its whole scope" said) "~S" said)
        (is (%pf-same-ids-p (list p q) (%pf-manifest hub)))
        ;; From its new cursor it is a device like any other.
        (toy-set p 'age 10)
        (multiple-value-bind (shipped authored) (%pf-pull-as hub frontier)
          (is (null shipped))
          (is (= 1 (length authored))))))))

(test a-create-put-off-in-a-whole-pull-is-sent-again
  "A device puts off the create of a node it has an op of its own to
push for.  It moved its cursor on, so the hub must not take that node
as held."
  (%pf-with-hub-left-behind (hub p q cursor)
    (multiple-value-bind (shipped authored frontier)
        (%pf-pull-as hub cursor
                     :created (lambda (shipped)
                                (remove q shipped :test #'equalp)))
      (declare (ignore authored))
      (is (%pf-same-ids-p (list p q) shipped))
      (is (%pf-same-ids-p (list p) (%pf-manifest hub)))
      (multiple-value-bind (shipped authored) (%pf-pull-as hub frontier)
        (is (%pf-same-ids-p (list q) shipped))
        (is (null authored))
        (is (%pf-same-ids-p (list p q) (%pf-manifest hub))))))
  ;; A pull the device asked to be whole: it kept its cursor, and the
  ;; nodes it holds stay held.
  (%pf-with-hub-left-behind (hub p q cursor)
    (multiple-value-bind (shipped authored)
        (%pf-pull-as hub (graph-db::feed-starts-above hub)
                     :full t :created (constantly '()))
      (declare (ignore authored))
      (is (%pf-same-ids-p (list p q) shipped))
      (is (%pf-same-ids-p (list p q) (%pf-manifest hub))))))

(test a-device-at-the-log-s-start-gets-ops
  (%pf-with-hub-left-behind (hub p q cursor)
    (toy-set p 'age 10)
    (toy-set q 'age 10)
    (is (< cursor (graph-db::feed-starts-above hub)))
    (graph-db::retire-log hub)
    (let ((start (graph-db::feed-starts-above hub))
          (due (mapcar #'first (%pk-feed hub))))
      (is (plusp (length due)))
      (is (< start (first due)))
      (multiple-value-bind (shipped authored) (%pf-pull-as hub start)
        (is (null shipped))
        (is (equal due authored)))
      ;; One below it has missed a record.
      (multiple-value-bind (shipped authored)
          (%pf-pull-as hub (1- start))
        (is (= 2 (length shipped)))
        (is (null authored))))))

;;; --- What the review of #10080 found --------------------------------------

(test an-older-peer-opened-plain-keeps-its-feed
  "An engine before the log wrote no note that its store feeds; its
replication logs say so.  Opened once as a plain store, a device still
has every op it has yet to push, and a hub its feed: on disk and in
memory."
  (loop for (role memory-p) in '((:device nil) (:hub nil)
                                 (:device t) (:hub t))
        do (%rl-with-store (path)
             (%rl-with-graph (g (%pk-make path role memory-p))
               (%pk-commit "one")
               (%pk-commit "two")
               (is (= 2 (length (%pk-feed g))) "~A ~A" role memory-p)
               ;; Closed with its image: a journal still to apply is
               ;; a peer's to finish (GH #10115).
               (when memory-p
                 (graph-db::checkpoint-memory-graph g)))
             (is (not (probe-file
                       (merge-pathnames
                        (format nil "tx/~A" graph-db::*log-feed-name*)
                        path))))
             ;; A script, or MIGRATE-GRAPH's read of its source.
             (%rl-with-graph
                 (g (if memory-p
                        (graph-db::open-memory-graph *pu-graph-name* path)
                        (open-graph *pu-graph-name* path
                                    :buffer-pool-size 1000
                                    :if-not-closed :recover)))
               (is (equal '("one" "two") (%pk-codes g))
                   "~A ~A" role memory-p))
             (%rl-with-graph
                 (g (if memory-p
                        (%ml-open-peer path role)
                        (%pf-open path role)))
               (is (= 2 (length (%pk-feed g))) "~A ~A" role memory-p)
               (when (eq role :device)
                 (is (= 2 (length (%pf-unpushed g :upto :appended)))
                     "memory ~A" memory-p))))))

;;; --- GH #10115: a peer's op is finished by a peer -------------------------

(defun %pf-open-as (path how)
  "Open the store at PATH in a role that is no peer's: :PLAIN, :MASTER,
or :MEMORY for a memory graph."
  (ecase how
    (:plain (open-graph *pu-graph-name* path :buffer-pool-size 1000
                                             :if-not-closed :recover))
    (:master (apply #'open-graph *pu-graph-name* path
                    :buffer-pool-size 1000 :if-not-closed :recover
                    *rl-master*))
    (:memory (graph-db::open-memory-graph *pu-graph-name* path))))

(defun %pf-refused-p (path how)
  "The UNFINISHED-PEER-OP-ERROR that %PF-OPEN-AS signals, or NIL.  A
store that it opened is closed."
  (handler-case (let ((g (%pf-open-as path how)))
                  (close-graph g :snapshot-p nil)
                  nil)
    (graph-db:unfinished-peer-op-error (c) c)))

(defun %pf-txn-names (path)
  (sort (mapcar #'file-namestring
                (directory (merge-pathnames "tx/*.txn" path)))
        #'string<))

(defun %pf-kill-older-peer (path role memory-p)
  "Leave at PATH a peer of the files' engine, killed in its second
commit with nothing of it logged."
  (%rl-with-graph (g (%pk-make path role memory-p))
    (%pk-commit "one")
    (%rl-kill-at g 0 (lambda () (%pk-commit "two"))))
  (unless memory-p (%oh-leave-marker path)))

(test an-open-that-is-no-peer-s-refuses-an-older-peer-s-file
  "A device and a hub of the files' engine, killed in a commit.  An open
as a plain store or as a master applies nothing, and the peer's own open
then finishes the op: it is in the feed, and known when it comes back.
On disk and in memory."
  (loop for (role how) in '((:device :plain) (:hub :plain)
                            (:device :master)
                            (:device :memory) (:hub :memory))
        for memory-p = (eq how :memory)
        do (%rl-with-store (path)
             (%pf-kill-older-peer path role memory-p)
             (let ((files (%pf-txn-names path)))
               (is (not (null files)))
               (is-true (%pf-refused-p path how) "~A ~A" role how)
               (is (equal files (%pf-txn-names path)) "~A ~A" role how))
             (%rl-with-graph
                 (g (if memory-p
                        (%ml-open-peer path role)
                        (%pf-open path role)))
               (let ((feed (%pk-feed g)))
                 (is (equal '("one" "two") (%pk-codes g))
                     "~A ~A" role how)
                 (is (equal '(1 2) (mapcar #'first feed))
                     "~A ~A" role how)
                 (is (every (lambda (op)
                              (graph-db::op-applied-p g (second op)))
                            feed)
                     "~A ~A" role how))))))

(test an-open-that-is-no-peer-s-refuses-a-peer-s-record
  "The same of this engine's peers, whose op is a record above the mark:
a hub stopped while it re-homed a device's op, and a memory device
killed after its commits."
  (%rl-with-store (path)
    (let ((op nil))
      (%rl-with-graph (g (%pf-make path :hub))
        (%pk-commit "one")
        (setf op (%pk-rehomed g "two"))
        (%pf-call-failing-once
         'graph-db::record-committed-op
         (lambda ()
           (signals error (graph-db::rehome-authored-op g op)))))
      (dolist (how '(:plain :master))
        (let ((refusal (%pf-refused-p path how)))
          (is-true refusal "~A" how)
          ;; It says which op, and how to go on all the same.
          (is (eql 2 (graph-db:unfinished-peer-op-error-id refusal)))
          (is (eq *pu-graph-name*
                  (graph-db:unfinished-peer-op-error-name refusal)))
          (is (search "transaction 2" (princ-to-string refusal)))
          (is (search "APPLY-UNRECORDED" (princ-to-string refusal)))))
      (%rl-with-graph (g (%pf-open path :hub))
        (is (equal '("one" "two") (%pk-codes g)))
        (is (equalp *pk-author*
                    (graph-db::get-node-origin g (id (%pf-user "two")))))
        (is (null (graph-db::rehome-authored-op g op))
            "the second push is known")
        (is (= 2 (length (%pf-ops g)))))))
  (%ml-with-peer-store (path)
    (let ((copy nil))
      (%rl-with-graph (g (%ml-make-peer path :device))
        (%pk-commit "one")
        (%pk-commit "two")
        (setf copy (%ml-crash g)))
      (is-true (%pf-refused-p copy :memory))
      (%rl-with-graph (g (%ml-open-peer copy :device))
        (is (equal '("one" "two") (%pk-codes g)))
        (is (= 2 (length (%pk-feed g))))
        (is (= 2 (length (%pf-unpushed g :upto :appended))))))))

(test a-file-cut-short-has-no-op-to-finish
  "The look before the replay, at a .txn file that damage cut in its
header or in its writes: no identity is read past its end.  The replay
is what signals on such a file."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :device nil))
      (%rl-uncleaned (lambda () (%pk-commit "one")))
      (let* ((file (first (%rl-files g "txn")))
             (octets (%rl-octets file)))
        (is-true (graph-db::transaction-file-op-p file))
        (dolist (cut (list 10 (1- (%pk-writes-end octets))))
          (%sv-write-file file (subseq octets 0 cut))
          (is-false (graph-db::transaction-file-op-p file) "~D" cut))
        (%sv-write-file file octets)))))

(test a-peer-s-op-is-finished-by-another-role-when-asked
  "The restart APPLY-UNRECORDED, for a copy that will not be a peer's
again: the
op's writes are applied, and an older engine's file is put in the feed
with its identity (GH #10109).  On disk and in memory."
  (loop for (role memory-p) in '((:device nil) (:hub nil)
                                 (:device t) (:hub t))
        do (%rl-with-store (path)
             (%pf-kill-older-peer path role memory-p)
             (%rl-with-graph
                 (g (handler-bind ((graph-db:unfinished-peer-op-error
                                     #'%pk-apply-unrecorded))
                      (%pf-open-as path (if memory-p :memory :plain))))
               (is (equal '("one" "two") (%pk-codes g))
                   "~A ~A" role memory-p))
             (%rl-with-graph
                 (g (if memory-p
                        (%ml-open-peer path role)
                        (%pf-open path role)))
               (let ((feed (%pk-feed g)))
                 (is (equal '(1 2) (mapcar #'first feed))
                     "~A ~A" role memory-p)
                 (is (every (lambda (op) (equalp *pu-dev-origin* (third op)))
                            feed)
                     "~A ~A" role memory-p))
               (when (eq role :device)
                 (is (= 2 (length (%pf-unpushed g :upto :appended)))
                     "memory ~A" memory-p))))))
