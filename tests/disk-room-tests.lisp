;;;; A commit on a disk that is almost full (GH #10008).
;;;;
;;;; Where a store's files have holes, a full disk shows up at a write to
;;;; mapped memory, half way through a commit.  So the room is asked for
;;;; first; docs/windows.md.  %DISK-ROOM is swapped here, so these run on
;;;; every platform.

(in-package #:graph-db/test)

(def-suite disk-room-suite
  :description "Commits and replays on a disk that is almost full."
  :in graph-db-suite)

(in-suite disk-room-suite)

(defmacro with-disk-room ((octets) &body body)
  "Run BODY while the engine is told that OCTETS, a form, are free."
  (let ((old (gensym "OLD")) (path (gensym "PATH")))
    `(call-with-engine-function
      'graph-db::%disk-room
      (lambda (,old)
        (declare (ignore ,old))
        (lambda (,path) (declare (ignore ,path)) ,octets))
      (lambda () ,@body))))

(defvar *dr-enough* (+ *minimum-disk-room* (expt 2 20))
  "The minimum, and room for a small transaction.")

(defun %dr-transaction-files (g)
  (append (%rl-files g "txn") (%rl-files g "txn-tmp")))

(test a-commit-on-a-low-disk-is-refused
  "Before it writes anything; with room again the graph goes on."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (let ((low (1- *minimum-disk-room*)))
        (handler-case
            (progn (with-disk-room (low) (%af-add "x"))
                   (fail "the commit was not refused"))
          (disk-room-low-error (c)
            (is (eql low (disk-room-low-room c)))
            (is (equal path (namestring (disk-room-low-location c))))
            (is (search "255 MB" (princ-to-string c)))))
        (is (null (%dr-transaction-files g)))
        (is (null (%af-find "x")))
        (is (null (%af-state g)))
        (with-disk-room (*dr-enough*) (%af-add "x"))
        (is-true (%af-find "x"))
        (with-disk-room (low)
          (let ((*minimum-disk-room* nil)) (%af-add "y")))
        (is-true (%af-find "y"))))))

(test a-commit-asks-for-room-by-its-size
  "Applied, one takes about its log file's size again, small nodes with
indexes more.  Refused once the file is written, which goes again."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (let ((label (make-string (expt 2 20) :initial-element #\a)))
        (handler-case
            (progn (with-disk-room (*dr-enough*) (%af-add "x" :label label))
                   (fail "the commit was not refused"))
          (disk-room-low-error (c)
            (is (eql *dr-enough* (disk-room-low-room c)))
            (is (< (* 2 (expt 2 20))
                   (- (disk-room-low-needed c) *minimum-disk-room*)
                   (* 2.1 (expt 2 20))))
            (is (search "257 MB free" (princ-to-string c)))
            (is (search "259 MB" (princ-to-string c)))))
        (is (null (%dr-transaction-files g)))
        (is (null (%af-find "x")))
        (with-disk-room (*dr-enough*) (%af-add "y"))
        (with-disk-room ((+ *dr-enough* (* 2 (expt 2 20))))
          (%af-add "x" :label label))
        (is (equal label (%af-label "x")))))))

(test a-bulk-load-on-a-low-disk-is-refused
  "It writes no log file that would fail."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (setf (graph-db:wal-suppressed-p g) t)
      (signals disk-room-low-error (with-disk-room (0) (%af-add "x")))
      (is (null (%af-find "x")))
      (%af-add "x")
      (is-true (%af-find "x")))))

(test a-disk-whose-room-is-not-known-refuses-nothing
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (with-disk-room (nil) (%af-add "x"))
      (with-disk-room ((error "injected")) (%af-add "y"))
      (is (= 2 (length (%af-state g)))))))

(test reading-needs-no-room
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (%af-add "x")
      (with-disk-room (0)
        (is (equal "new" (with-transaction () (%af-label "x"))))))))

(test a-replay-on-a-low-disk-waits
  "The open is refused with the transaction's file still there; one with
room replays it."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (catch 'killed
        (setf graph-db::*after-apply-tx-writes-hook*
              (lambda () (throw 'killed nil)))
        (%af-add "x")))
    (flet ((files () (directory (merge-pathnames "tx/*.txn" path))))
      (is (= 1 (length (files))))
      (dolist (room (list 0 *minimum-disk-room*))
        (signals disk-room-low-error
          (with-disk-room (room) (close-graph (%af-open path))))
        (is (= 1 (length (files)))))
      (%rl-with-graph (g (%af-open path))
        (is-true (%af-find "x"))
        (is (null (files))))
      ;; Nothing to replay: it opens.
      (with-disk-room (0)
        (%rl-with-graph (g (%af-open path))
          (is-true (%af-find "x")))))))

(test a-memory-graph-asks-for-no-room
  "It maps no files: its log write fails by itself."
  (with-temp-directory (dir)
    (let ((g (graph-db::make-memory-graph :oh-mem-graph (namestring dir))))
      (unwind-protect
           (let ((*graph* g))
             (with-disk-room (0)
               (with-transaction () (make-oh-mem-thing :label "x")))
             (is (= 1 (length (map-vertices #'identity g :collect-p t)))))
        (close-graph g :snapshot-p nil)))))

;;; --- What a slave and a device are sent (GH #10011) -----------------------

(test a-slave-on-a-low-disk-asks-again
  "Refused, a transaction is not written at all, and is asked for again;
with room the slave goes on."
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind ((id . tx)) txs
      (let ((room (list 0 0)) (left '()))
        (flet ((session (s) (apply #'%sv-send s tx)))
          (%sv-with-reconnect-delay (1/10)
            (with-disk-room ((progn
                               (dolist (type '("txn" "txn-replica-tmp"))
                                 (setf left (append (%rl-files *graph* type)
                                                    left)))
                               (if room (pop room) (expt 2 40))))
              (%sv-with-slave (g stub ended-by)
                  (handshake #'session #'session #'session)
                (is-true (%sv-reaches g id))
                (is (null (ended-by)))
                (is (equal '(0 0 0) (%sv-asked-ids stub)))
                (is (null left))))))))))

(test a-slave-asks-for-room-by-the-size
  (multiple-value-bind (handshake txs)
      (%sv-with-master (g)
        (with-transaction ()
          (make-ix-claim :ns "ops" :rel "at"
                         :key (make-string (expt 2 20)
                                           :initial-element #\a)))
        (values (graph-db::handshake-plist g)
                (%sv-log-transactions (graph-db::replication-log-file g))))
    (destructuring-bind ((id . tx)) txs
      (let ((room (list *dr-enough*)))
        (flet ((session (s) (apply #'%sv-send s tx)))
          (%sv-with-reconnect-delay (1/10)
            (with-disk-room ((or (pop room)
                                 (+ *minimum-disk-room* (expt 2 22))))
              (%sv-with-slave (g stub ended-by)
                  (handshake #'session #'session)
                (is-true (%sv-reaches g id))
                (is (null (ended-by)))
                (is (equal '(0 0) (%sv-asked-ids stub)))))))))))

(defun %dr-ship (graph socket ids title purge end-p)
  "Play GRAPH's hub over SOCKET: a pull that ships IDS, called TITLE, and
purges the ids PURGE, and with END-P its end and the push."
  (let* ((*graph* graph)
         (version (graph-db::peer-schema-version graph)))
    (graph-db::peer-write-plist
     (list :peer-protocol-version graph-db::*peer-protocol-version*
           :schema-major (first version) :schema-minor (second version))
     socket)
    (graph-db::read-plist-packet socket)
    (graph-db::peer-write-plist
     (list :peer-control :auth-ok
           :type-table (graph-db::peer-type-table-string
                        (graph-db::%peer-registry graph)))
     socket)
    (dolist (id ids)
      (graph-db::write-node-as-create
       socket graph (pv-node graph id (pv-data title 0.5 0.5))))
    (when purge
      (graph-db::write-packet (graph-db::serialize-purge-packet purge)
                              socket))
    (when end-p
      (graph-db::peer-write-plist
       (list :peer-control :pull-end :cursor 7) socket)
      (graph-db::read-plist-packet socket) ; what the device took
      (graph-db::read-plist-packet socket) ; the end of its push
      (graph-db::peer-write-plist (list :push-ack 0) socket))))

(defun %dr-sync (graph ids &key (title "shipped") purge (end-p t))
  "PEER-SYNC of the device GRAPH with a hub that ships IDS, called TITLE,
and purges the ids PURGE.  => its value, or the error."
  (let* ((listener (graph-db::listen-on-port 0))
         (hub (bordeaux-threads:make-thread
               (lambda ()
                 (ignore-errors
                  (when (graph-db::wait-for-socket listener 20)
                    (let ((socket (usocket:socket-accept
                                   listener
                                   :element-type '(unsigned-byte 8))))
                      (unwind-protect (%dr-ship graph socket ids title
                                                 purge end-p)
                        (usocket:socket-close socket)))))))))
    (setf (graph-db::replication-port graph)
          (usocket:get-local-port listener))
    (unwind-protect (handler-case (graph-db::peer-sync graph)
                      (error (c) c))
      (bordeaux-threads:join-thread hub)
      (usocket:socket-close listener))))

(test a-device-on-a-low-disk-stops-its-pull
  "What it applied stays, PEER-SYNC's caller gets the error, and the next
sync brings the rest."
  (with-pv-device (g dir)
    (let ((ids (loop repeat 3 collect (gen-id))) (old (gen-id)) (asked 0))
      (pv-ship g old (pv-data "old" 0.5 0.5))
      (flet ((there-p (id) (and (lookup-vertex id) t)))
        (is (typep (with-disk-room ((if (= 2 (incf asked)) 0 (expt 2 40)))
                     (%dr-sync g ids :purge (list old)))
                   'disk-room-low-error))
        (is (= 2 asked) "nothing after the refusal is asked for")
        (is (equal '(t nil nil) (mapcar #'there-p ids)))
        (is-true (there-p old))
        (is (= 0 (graph-db::load-peer-pull-cursor g)))
        (let ((taken (%dr-sync g ids :purge (list old))))
          (is (= 3 (length (getf taken :created))))
          (is (equalp (list old) (getf taken :purged)))
          (is (equal '(t t t) (mapcar #'there-p ids)))
          (is (not (there-p old)))
          (is (= 7 (graph-db::load-peer-pull-cursor g))))))))

(test a-device-asks-for-room-by-the-size
  (with-pv-device (g dir)
    (let ((ids (list (gen-id)))
          (long (make-string (expt 2 20) :initial-element #\a)))
      (with-disk-room (*dr-enough*)
        (is (typep (%dr-sync g ids :title long) 'disk-room-low-error))
        (is (null (lookup-vertex (first ids))))
        (is (equalp ids (getf (%dr-sync g ids) :created)))))))

(defun %dr-edit (graph pull id title)
  "An op of PULL: the hub's edit of the node ID, which was called \"old\"."
  (graph-db::make-peer-op
   :kind :authored :pull pull
   :op-id (graph-db::gen-op-id) :origin *pv-hub-origin*
   :lamport (incf *pv-epoch*) :tx-id *pv-epoch*
   :writes (list (pv-update graph id (pv-data "old" 0.5 0.5)
                            (pv-data title 0.5 0.5)))))

(defun %dr-barrier (pull)
  (graph-db::make-peer-op :kind :barrier :pull pull
                          :tx-id (incf *pv-epoch*)
                          :reply (graph-db::make-mailbox)))

(defun %dr-write (graph room &rest ops)
  "Have GRAPH's writer do OPS, the last a barrier, with ROOM, a list, the
octets free each time it asks.  => the answers to the barriers, and what is
left of ROOM."
  (with-disk-room ((pop room))
    (dolist (op ops)
      (graph-db::send-message (graph-db::peer-writer-mailbox graph) op))
    (values (loop for op in ops
                  for reply = (graph-db::peer-op-reply op)
                  when reply
                    collect (graph-db::receive-message reply :timeout 30))
            room)))

(test a-device-on-a-low-disk-takes-no-edit-and-no-purge
  "Whichever comes first in the pull.  No cursor moves, or the hub would not
send an edit again."
  (with-pv-device (g dir)
    (let ((edited (gen-id)) (purged (gen-id)) (much (expt 2 40)))
      (dolist (id (list edited purged))
        (pv-ship g id (pv-data "old" 0.5 0.5)))
      (flet ((purge (pull)
               (graph-db::make-peer-op :kind :purge :pull pull
                                       :ids (list purged)))
             (shows ()
               (list (title (lookup-vertex edited))
                     (and (lookup-vertex purged) t)
                     (graph-db::load-peer-pull-cursor g))))
        (dolist (first '(edit purge))
          (let ((pull (graph-db::make-peer-pull)))
            (multiple-value-bind (answers left)
                (%dr-write g (list 0 much much)
                           (ecase first
                             (edit (%dr-edit g pull edited "new"))
                             (purge (purge pull)))
                           (%dr-edit g pull edited "newer")
                           (purge pull)
                           (%dr-barrier pull))
              (is (typep (first answers) 'disk-room-low-error))
              (is (equal (list much much) left)
                  "after ~A was refused, room for more was asked for" first)
              (is (equal '("old" t 0) (shows))))))
        (let* ((pull (graph-db::make-peer-pull))
               (edit (%dr-edit g pull edited "new"))
               (barrier (%dr-barrier pull))
               ;; The end of a pull takes no room.
               (answers (%dr-write g (list much much 0)
                                   edit (purge pull) barrier)))
          (is (equalp (list purged) (getf (first answers) :purged)))
          (is (equal (list "new" nil (graph-db::peer-op-tx-id barrier))
                     (shows))))))))

(test a-refusal-ends-its-own-pull-only
  "Of two syncs of a device at once.  An edit that the first still brings
would move the cursor past the one that was refused."
  (with-pv-device (g dir)
    (let ((one (gen-id)) (two (gen-id)) (much (expt 2 40))
          (first (graph-db::make-peer-pull))
          (second (graph-db::make-peer-pull)))
      (dolist (id (list one two))
        (pv-ship g id (pv-data "old" 0.5 0.5)))
      (flet ((shows ()
               (list (title (lookup-vertex one)) (title (lookup-vertex two))
                     (graph-db::load-peer-pull-cursor g))))
        (let ((again (%dr-edit g second one "new")))
          (destructuring-bind (answer)
              (%dr-write g (list 0 much much)
                         (%dr-edit g first one "new")
                         again
                         (%dr-edit g first two "new")
                         (%dr-barrier first))
            (is (typep answer 'disk-room-low-error))
            (is (equal (list "new" "old" (graph-db::peer-op-tx-id again))
                       (shows)))))
        (let* ((edit (%dr-edit g second two "new"))
               (barrier (%dr-barrier second)))
          (is (consp (first (%dr-write g (list much) edit barrier))))
          (is (equal (list "new" "new" (graph-db::peer-op-tx-id barrier))
                     (shows))))))))

(test a-refusal-does-not-outlive-its-pull
  "Its connection ends before the caller could be told."
  (with-pv-device (g dir)
    (let ((ids (list (gen-id))) (asked 0))
      (with-disk-room ((progn (incf asked) 0))
        (is (typep (%dr-sync g ids :end-p nil) 'error))
        (is-true (%sv-wait (lambda () (= 1 asked)))))
      (is (null (lookup-vertex (first ids))))
      (is (equalp ids (getf (%dr-sync g ids) :created)))
      (is-true (lookup-vertex (first ids))))))

;;; --- A plain store, whose commits go to its log (GH #10077) ---------------

(defun %dr-log-last (g)
  (graph-db::commit-log-highest-id (graph-db::commit-log g)))

(test a-commit-to-a-log-on-a-low-disk-is-refused
  "Before its record is appended; with room again the store goes on."
  (let ((after (%du-after)))            ; makes a store of the same name
    (%du-with-store (g path)
      (let ((before (%cs-state g))
            (last (%dr-log-last g))
            (low (1- *minimum-disk-room*)))
        (handler-case
            (progn (with-disk-room (low) (%cs-commit))
                   (fail "the commit was not refused"))
          (disk-room-low-error (c)
            (is (eql low (disk-room-low-room c)))
            (is (equal path (namestring (disk-room-low-location c))))))
        (is (eql last (%dr-log-last g)))
        (is (equal before (%cs-state g)))
        (is (null (graph-db::store-stopped g)))
        (with-disk-room (*dr-enough*) (%cs-commit))
        (is (eql (1+ last) (%dr-log-last g)))
        (is (equal after (%cs-state g)))))))

(test a-commit-to-a-log-asks-for-room-by-its-record
  (%du-with-store (g path)
    (let ((last (%dr-log-last g))
          (label (make-string (expt 2 20) :initial-element #\a)))
      (flet ((add ()
               (with-transaction ()
                 (make-cs-item :tag "big" :size 9 :label label))))
        (handler-case
            (progn (with-disk-room (*dr-enough*) (add))
                   (fail "the commit was not refused"))
          (disk-room-low-error (c)
            (is (equal path (namestring (disk-room-low-location c))))
            (is (< (* 2 (expt 2 20))
                   (- (disk-room-low-needed c) *minimum-disk-room*)
                   (* 2.1 (expt 2 20))))))
        (is (eql last (%dr-log-last g)))
        (is (null (%cs-find "big")))
        (with-disk-room ((+ *dr-enough* (* 2 (expt 2 20)))) (add))
        (is (equal label (slot-value (%cs-find "big") 'label)))))))

(test a-log-s-replay-on-a-low-disk-waits
  "The open is refused with the record still above the mark; one with
room applies it."
  (%du-with-store (g path)
    (%cs-commit)
    (let ((after (%cs-state g)))
      (%cs-close g)
      (leave-last-commit-to-replay g)
      (dolist (room (list 0 *minimum-disk-room*))
        (signals disk-room-low-error
          (with-disk-room (room) (%cs-close (%cs-open :commit path)))))
      (%du-with-open (again path)
        (is (equal after (%cs-state again))))
      ;; Nothing to replay: it opens.
      (with-disk-room (0)
        (%du-with-open (again path)
          (is (equal after (%cs-state again))))))))
