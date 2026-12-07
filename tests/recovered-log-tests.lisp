;;;; tests/recovered-log-tests.lisp -- what a killed master's next open
;;;; does with its replication log (GH #551).  The order of its steps is
;;;; checked by docs/tla/SlaveCatchup.tla; a master that is really killed
;;;; is tests/replication/'s.

(in-package #:graph-db/test)

(def-suite recovered-log-suite
  :description "The replication log of a master that was killed."
  :in graph-db-suite)

(in-suite recovered-log-suite)

;;; The schema is count-index-tests', the helpers named %SV-
;;; slave-connection-tests'.

(defclass %rl-cutting-stream
    (trivial-gray-streams:fundamental-binary-output-stream)
  ((inner :initarg :inner :reader %rl-inner)
   (cut :initarg :cut :reader %rl-cut))
  (:documentation "A replication log that writes the first CUT octets of
an append, or all but -CUT, and leaves by a throw to %RL-KILLED."))

(defmethod trivial-gray-streams:stream-write-sequence
    ((s %rl-cutting-stream) seq start end &key)
  (declare (ignore end))
  (let* ((size (length seq))
         (cut (%rl-cut s)))
    (write-sequence seq (%rl-inner s)
                    :start start
                    :end (if (minusp cut) (+ size cut) (min cut size)))
    (finish-output (%rl-inner s))
    (throw '%rl-killed nil)))

(defconstant +rl-whole+ most-positive-fixnum
  "As a cut: killed after the append, before the apply.")

(defun %rl-octets (file)
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((octets (graph-db::make-byte-vector (file-length in))))
      (read-sequence octets in)
      octets)))

(defun %rl-files (g type)
  "The files of TYPE in G's transaction directory, in id order."
  (sort (directory
         (make-pathname :name :wild :type type
                        :defaults (graph-db::persistent-transaction-directory
                                   g)))
        #'string< :key #'pathname-name))

(defun %rl-open (path &rest roles)
  (apply #'open-graph *ix-graph-name* path :buffer-pool-size 1000
         :if-not-closed :recover roles))

(defparameter *rl-master*
  '(:master-p t :replication-port 0 :replication-key "k"))

(defmacro %rl-with-graph ((g form) &body body)
  `(let* ((,g ,form) (*graph* ,g))
     (unwind-protect (progn ,@body)
       (close-graph ,g :snapshot-p nil))))

(defmacro %rl-with-store ((path) &body body)
  "Run BODY with PATH the name of a scratch directory for a store."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,path (namestring ,dir)))
         (unwind-protect (progn ,@body)
           (collect-garbage))))))

(defun %rl-log-files (path)
  (directory (merge-pathnames "tx/*.log" path)))

(defun %rl-commit-cut (g cut)
  "Commit a claim to the master G, killed with CUT octets of it logged."
  (let* ((tm (graph-db::transaction-manager g))
         (inner (graph-db::replication-log tm)))
    (setf (graph-db::replication-log tm)
          (make-instance '%rl-cutting-stream :inner inner :cut cut))
    (unwind-protect (catch '%rl-killed (%sv-commit "killed"))
      (setf (graph-db::replication-log tm) inner))))

(defun %rl-commit-uncleaned (key)
  "Commit a claim, killed before its .txn file is removed."
  (let ((graph-db::*delete-committed-transaction-files* nil))
    (%sv-commit key))
  (dolist (file (%rl-files *graph* "committed"))
    (rename-file file (make-pathname :type "txn" :defaults file))))

(defun %rl-killed-master (path kill)
  "Leave at PATH the store of a master that committed claims one and two,
was closed and opened, so that it has a second log, and was killed
in claim four, which KILL makes, called on the master.  => the octets
each log should hold."
  (%rl-with-graph (g (apply #'make-graph *ix-graph-name* path
                            :buffer-pool-size 1000 *rl-master*))
    (%sv-commit "one")
    (%sv-commit "two"))
  (prog1 (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
           (%sv-commit "three")
           (destructuring-bind (older last)
               (mapcar #'%rl-octets (%rl-files g "log"))
             (funcall kill g)
             (list older
                   (%sv-octets
                    (list last
                          (%rl-octets (first (%rl-files g "txn"))))))))
    (%oh-leave-marker path)))

(defun %rl-logs (g)
  "The octets of each of G's logs."
  (mapcar #'%rl-octets (%rl-files g "log")))

(defun %rl-sent (g highest)
  "The octets G's logs bring a slave that has applied HIGHEST."
  (%sv-with-socket-pair (client server)
    (graph-db::stream-logged-transactions
     g (make-instance 'graph-db::slave-session
                      :socket server :highest-transaction-id highest))
    (%sv-arrived client server)))

(defun %rl-logged-ids (g)
  "The ids in each of G's logs."
  (loop for log in (%rl-files g "log")
        collect (mapcar #'first (%sv-log-transactions log))))

;;; --- A master killed in a commit ------------------------------------------

(defun %rl-check-recovery (kill)
  "Check the next open of a master killed by KILL: what was not logged is
logged, and a slave is sent each transaction once."
  (%rl-with-store (path)
    (let ((due (%rl-killed-master path kill)))
      (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
        (is (equalp due (butlast (%rl-logs g))))
        (%sv-commit "after")
        (is (equal '((1 2) (3 4) (5)) (%rl-logged-ids g)))
        (is (equal (list 5 '(5 nil) 5) (%ra-state g)))
        (is (equalp (%sv-octets (%rl-logs g)) (%rl-sent g 0)))
        (is (equalp (%sv-octets (last (%rl-logs g))) (%rl-sent g 4)))))))

(test a-master-killed-before-the-append-logs-it-when-it-recovers
  (%rl-check-recovery (lambda (g) (%rl-commit-cut g 0))))

(test a-master-killed-in-the-append-completes-it-when-it-recovers
  (%rl-check-recovery (lambda (g) (%rl-commit-cut g 60))))

(test a-master-killed-after-the-append-does-not-log-it-again
  "Before the apply, and after it, before the .txn file is removed."
  (%rl-check-recovery (lambda (g) (%rl-commit-cut g +rl-whole+)))
  (%rl-check-recovery (lambda (g)
                        (declare (ignore g))
                        (%rl-commit-uncleaned "killed"))))

(test a-recovered-transaction-is-logged-before-its-file-goes
  "A master killed again, in its recovery, must still have one or the
other: the log is whole when the replay applies the first write."
  (%rl-with-store (path)
    (let ((due (%rl-killed-master path (lambda (g) (%rl-commit-cut g 5))))
          (found nil))
      (unwind-protect
           (progn
             (setf graph-db::*after-apply-tx-writes-hook*
                   (lambda () (setf found (%rl-logs *graph*))))
             (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
               (is (equalp due found))
               (is (null (%rl-files g "txn")))))
        (setf graph-db::*after-apply-tx-writes-hook* nil)))))

(test every-transaction-the-log-lacks-is-logged
  "Three files, of which the log holds the first and part of the
second."
  (%rl-with-store (path)
    (let ((due nil))
      (%rl-with-graph (g (apply #'make-graph *ix-graph-name* path
                                :buffer-pool-size 1000 *rl-master*))
        (mapc #'%rl-commit-uncleaned '("one" "two" "three"))
        (setf due (first (%rl-logs g)))
        (is (= 3 (length (%rl-files g "txn")))))
      (%sv-write-file (first (%rl-log-files path))
                      (subseq due 0 (floor (length due) 2)))
      (%oh-leave-marker path)
      (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
        (is (equalp due (first (%rl-logs g))))
        (is (equalp due (%rl-sent g 0)))))))

(test a-master-whose-logs-are-gone-logs-what-it-recovers
  "Someone removed them.  The new one starts at the recovered id."
  (%rl-with-store (path)
    (%rl-killed-master path (lambda (g) (%rl-commit-cut g 0)))
    (mapc #'delete-file (%rl-log-files path))
    (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
      (is (equal '((4) ()) (%rl-logged-ids g)))
      (is (equalp (%sv-octets (%rl-logs g)) (%rl-sent g 3))))))

(test only-a-master-logs-what-it-recovers
  "A graph that is no master logs nothing it commits, nor this."
  (%rl-with-store (path)
    (%rl-with-graph (g (make-graph *ix-graph-name* path
                                   :buffer-pool-size 1000))
      (%rl-commit-uncleaned "one"))
    (%oh-leave-marker path)
    (%rl-with-graph (g (%rl-open path))
      (is (equal (list 1 '(1 nil) 1) (%ra-state g)))
      (is (every #'null (%rl-logged-ids g))))))

(test a-peer-does-not-log-what-it-recovers
  "GH #555: an entry of a peer's feed starts with the op's identity,
which the .txn file does not hold, so one copied from it would make
the feed unreadable."
  (%rl-with-store (path)
    (let ((role (list :peer-role :hub :origin-id (graph-db::gen-op-id)
                      :replication-port 0 :replication-key "k")))
      (%rl-with-graph (g (apply #'make-graph *ix-graph-name* path
                                :buffer-pool-size 1000 role))
        (%rl-commit-cut g 0))
      (%oh-leave-marker path)
      (%rl-with-graph (g (apply #'%rl-open path role))
        (is (equal (list 1 '(1 nil) 1) (%ra-state g)))
        (is (every (lambda (octets) (zerop (length octets)))
                   (%rl-logs g)))))))

;;; --- The log file alone ---------------------------------------------------

(defun %rl-write-txn (dir id octets)
  "Write OCTETS as the .txn file of the transaction ID.  => the file."
  (let ((file (make-pathname :name (format nil "~16,'0X" id) :type "txn"
                             :defaults dir)))
    (%sv-write-file file octets)
    file))

(defmacro %rl-with-transactions ((dir txs claims) &body body)
  "Run BODY with TXS the transactions of %SV-RECORDING, DIR a scratch
directory, and *GRAPH* a graph of their schema."
  (let ((store (gensym "STORE")) (g (gensym "G")))
    `(let ((,txs (nth-value 1 (%sv-recording ,claims))))
       (%rl-with-store (,store)
         (with-temp-directory (,dir)
           (%rl-with-graph (,g (make-graph *ix-graph-name* ,store
                                           :buffer-pool-size 1000))
             ,@body))))))

(test a-log-cut-anywhere-is-completed
  "A log of three transactions cut at every octet, none included, with
the files of all three."
  (%rl-with-transactions (dir txs '(1 2 1))
    (let* ((log (merge-pathnames "replication-0000000000000001.log" dir))
           (files (loop for (id . tx) in txs
                        collect (%rl-write-txn dir id (%sv-octets tx))))
           (all (%sv-octets (mapcan #'copy-list (mapcar #'rest txs))))
           (wrong '()))
      (loop for cut from 0 to (length all)
            do (%sv-write-file log (subseq all 0 cut))
               (graph-db::complete-replication-log log files)
               (unless (equalp all (%rl-octets log))
                 (push cut wrong)))
      (is (null wrong) "~D of ~D cuts" (length wrong)
          (1+ (length all))))))

(test a-transaction-of-an-earlier-log-is-not-logged-again
  "An empty log takes no id below the one it is named for."
  (%rl-with-transactions (dir txs '(1 1))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (let ((log (merge-pathnames "replication-0000000000000002.log" dir)))
        (%sv-write-file log #())
        (graph-db::complete-replication-log
         log (list (%rl-write-txn dir id1 (%sv-octets tx1))
                   (%rl-write-txn dir id2 (%sv-octets tx2))))
        (is (equalp (%sv-octets tx2) (%rl-octets log)))))))

(test a-file-without-its-id-is-logged-with-it
  "GH #537: an engine before 5.2 wrote the id after the rename, so a
kill could leave a file whose header says 0."
  (%rl-with-transactions (dir txs '(1))
    (let* ((octets (%sv-octets (rest (first txs))))
           (log (merge-pathnames "replication-0000000000000001.log" dir))
           (without (copy-seq octets)))
      (fill without 0 :start graph-db::+tx-header-id-offset+
                      :end (+ 8 graph-db::+tx-header-id-offset+))
      (is (not (equalp octets without)))
      (graph-db::complete-replication-log
       log (list (%rl-write-txn dir 1 without)))
      (is (equalp octets (%rl-octets log))))))

(test a-log-that-ends-in-something-else-is-left-alone
  "The end of the log is no part of the transaction to add, shorter than
it or longer: nothing is written over it."
  (%rl-with-transactions (dir txs '(1 1 3))
    (destructuring-bind (one two three)
        (mapcar (lambda (tx) (%sv-octets (rest tx))) txs)
      (dolist (cut (list 20 60 (1+ (length two))))
        (let ((log (merge-pathnames "replication-0000000000000001.log" dir))
              (octets (%sv-octets (list one (subseq three 0 cut)))))
          (%sv-write-file log octets)
          (is-false (graph-db::complete-replication-log
                     log (list (%rl-write-txn dir 2 two))))
          (is (equalp octets (%rl-octets log)) "~D octets" cut))))))

(test a-file-the-replay-would-refuse-is-not-logged
  "It is cut short: the open that calls this fails too."
  (%rl-with-transactions (dir txs '(1 2))
    (destructuring-bind (one two)
        (mapcar (lambda (tx) (%sv-octets (rest tx))) txs)
      (let ((log (merge-pathnames "replication-0000000000000001.log" dir)))
        (%sv-write-file log one)
        (signals error
          (graph-db::complete-replication-log
           log (list (%rl-write-txn dir 2 (subseq two 0 60)))))
        (is (equalp one (%rl-octets log)))))))
