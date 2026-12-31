;;;; tests/recovered-log-tests.lisp -- what a killed master's next open
;;;; does with its replication log (GH #551), and what a commit does when
;;;; it cannot write to it (GH #556).  The order of a recovery's steps is
;;;; checked by docs/tla/SlaveCatchup.tla; a master that is really killed
;;;; is tests/replication/'s.

(in-package #:graph-db/test)

(def-suite recovered-log-suite
  :description "A replication log after a kill or a failed append."
  :in graph-db-suite)

(in-suite recovered-log-suite)

;;; The schema is count-index-tests', the helpers named %SV-
;;; slave-connection-tests'.

(defconstant +rl-whole+ most-positive-fixnum
  "As a cut: killed after the append, before the apply.")

(defun %rl-octets (file)
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((octets (graph-db::make-byte-vector (file-length in))))
      (read-sequence octets in)
      octets)))

(defun %rl-write-file (octets file)
  (with-open-file (out file :direction :output
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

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

;;; A master as an engine before the commit log made it, with a .txn file
;;; for each commit and a replication log: what this file is about.  The
;;; engine opens such a store, and keeps the path for a memory graph (GH
;;; #10078; a master of today is tests/commit-feed-tests.lisp's).

(defun %rl-make-master (path)
  (let ((graph-db::*commits-to-files-p* t))
    (apply #'make-graph *ix-graph-name* path :buffer-pool-size 1000
           *rl-master*)))

(defun %rl-open-master (path)
  (let ((graph-db::*commits-to-files-p* t))
    (apply #'%rl-open path *rl-master*)))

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

(defun %rl-kill-at (g cut commit)
  "Call COMMIT, which commits to G, killed with CUT octets logged, or all
but -CUT.  A kill is a throw here, and leaving a commit that way undoes
it, so the files are put back as the kill would have left them."
  (let ((log (graph-db::replication-log-file g))
        (files nil))
    (catch '%rl-killed
      (%sv-call-with-append
       g
       (lambda (fd octets offset)
         (%sv-write-part fd octets offset cut)
         (setf files (loop for file in (cons log (%rl-files g "txn"))
                           collect (cons file (%rl-octets file))))
         (throw '%rl-killed nil))
       commit))
    (loop for (file . octets) in files
          do (%sv-write-file file octets))))

(defun %rl-commit-cut (g cut)
  "Commit a claim to the master G, killed with CUT octets of it logged."
  (%rl-kill-at g cut (lambda () (%sv-commit "killed"))))

(defun %rl-uncleaned (commit)
  "Call COMMIT, which commits to *GRAPH*, killed before the .txn file is
removed."
  (let ((graph-db::*delete-committed-transaction-files* nil))
    (funcall commit))
  (dolist (file (%rl-files *graph* "committed"))
    (rename-file file (make-pathname :type "txn" :defaults file))))

(defun %rl-commit-uncleaned (key)
  (%rl-uncleaned (lambda () (%sv-commit key))))

(defun %rl-killed-master (path kill)
  "Leave at PATH the store of a master that committed claims one and two,
was closed and opened, so that it has a second log, and was killed
in claim four, which KILL makes, called on the master.  => the octets
each log should hold."
  (%rl-with-graph (g (%rl-make-master path))
    (%sv-commit "one")
    (%sv-commit "two"))
  (prog1 (%rl-with-graph (g (%rl-open-master path))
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
      (%rl-with-graph (g (%rl-open-master path))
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
             (%rl-with-graph (g (%rl-open-master path))
               (is (equalp due found))
               (is (null (%rl-files g "txn")))))
        (setf graph-db::*after-apply-tx-writes-hook* nil)))))

(test every-transaction-the-log-lacks-is-logged
  "Three files, of which the log holds the first and part of the
second."
  (%rl-with-store (path)
    (let ((due nil))
      (%rl-with-graph (g (%rl-make-master path))
        (mapc #'%rl-commit-uncleaned '("one" "two" "three"))
        (setf due (first (%rl-logs g)))
        (is (= 3 (length (%rl-files g "txn")))))
      (%sv-write-file (first (%rl-log-files path))
                      (subseq due 0 (floor (length due) 2)))
      (%oh-leave-marker path)
      (%rl-with-graph (g (%rl-open-master path))
        (is (equalp due (first (%rl-logs g))))
        (is (equalp due (%rl-sent g 0)))))))

(test a-master-whose-logs-are-gone-logs-what-it-recovers
  "Someone removed them.  The new one starts at the recovered id."
  (%rl-with-store (path)
    (%rl-killed-master path (lambda (g) (%rl-commit-cut g 0)))
    (mapc #'delete-file (%rl-log-files path))
    (%rl-with-graph (g (%rl-open-master path))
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

;;; --- An append that fails --------------------------------------------------

(define-condition %rl-disk-full (error) ())

(defun %rl-fail-at (g cut commit &key (leave (lambda ()
                                               (error '%rl-disk-full))))
  "Call COMMIT, which commits to G, with an append that writes CUT octets
and calls LEAVE."
  (%sv-call-with-append g
                        (lambda (fd octets offset)
                          (%sv-write-part fd octets offset cut)
                          (funcall leave))
                        commit))

(test a-commit-that-cannot-be-logged-is-not-committed
  "After none of it, part of its write, and all of it: the caller gets
the error, the transaction is nowhere, and the master goes on."
  (dolist (cut (list 0 60 +rl-whole+))
    (%rl-with-store (path)
      (%rl-with-graph (g (%rl-make-master path))
        (%sv-commit "one")
        (let ((one (%rl-logs g)))
          (signals %rl-disk-full
            (%rl-fail-at g cut (lambda () (%sv-commit "two"))))
          (is (equalp one (%rl-logs g)) "~D: the log is as it was" cut)
          (is (null (%rl-files g "txn")))
          (is (equal (list 1 '(1 nil) 1) (%ra-state g))))
        (%sv-commit "three")
        (is (equal '((1 3)) (%rl-logged-ids g)))
        (is (equalp (%sv-octets (%rl-logs g)) (%rl-sent g 0))))
      (%rl-with-graph (g (%rl-open-master path))
        (is (equal (list 2 '(2 nil) 3) (%ra-state g))
            "the next open does not bring it back")))))

(test a-refused-commit-whose-file-is-gone-still-signals-its-error
  "The twin where the refused commit's .txn file is gone before it is
withdrawn: the removal that fails is logged, and the caller still gets
the append's error, not the removal's (GH #604)."
  (%rl-with-store (path)
    (%rl-with-graph (g (%rl-make-master path))
      (%sv-commit "one")
      (signals %rl-disk-full
        (%rl-fail-at g 0 (lambda () (%sv-commit "two"))
                     :leave (lambda ()
                              (mapc #'delete-file (%rl-files g "txn"))
                              (error '%rl-disk-full))))
      (is (null (%rl-files g "txn")))
      (is (equal (list 1 '(1 nil) 1) (%ra-state g))))))

(test a-commit-left-during-its-append-is-not-committed
  "By a throw, as a timeout leaves it, not an error."
  (%rl-with-store (path)
    (%rl-with-graph (g (%rl-make-master path))
      (catch '%rl-left
        (%rl-fail-at g 60 (lambda () (%sv-commit "one"))
                     :leave (lambda () (throw '%rl-left nil))))
      (is (null (%rl-files g "txn")))
      (is (equalp '(#()) (%rl-logs g)))
      (%sv-commit "two")
      (is (equal '((2)) (%rl-logged-ids g))))))

(defun %rl-with-failing-truncate (fun)
  (let ((truncate #'graph-db::%posix-ftruncate))
    (unwind-protect
         (progn (setf (fdefinition 'graph-db::%posix-ftruncate)
                      (lambda (fd length)
                        (declare (ignore fd length))
                        (error '%rl-disk-full)))
                (funcall fun))
      (setf (fdefinition 'graph-db::%posix-ftruncate) truncate))))

(test nothing-is-logged-after-a-part-that-cannot-be-removed
  "The log could not be cut back either.  A commit is refused until it
can, and then goes where the part was."
  (%rl-with-store (path)
    (%rl-with-graph (g (%rl-make-master path))
      (%sv-commit "one")
      (%rl-with-failing-truncate
       (lambda ()
         (signals %rl-disk-full
           (%rl-fail-at g -1 (lambda () (%sv-commit "a-longer-claim" 3))))
         (signals %rl-disk-full (%sv-commit "refused"))
         (is (null (%rl-files g "txn")))))
      (%sv-commit "two")
      (is (equal (list 2 '(2 nil) 4) (%ra-state g)))
      (is (equal '((1 4)) (%rl-logged-ids g))))))

(test a-close-removes-a-part-that-could-not-be-removed
  "Left in an older log, it would stop every slave that catches up."
  (%rl-with-store (path)
    (let ((one nil))
      (%rl-with-graph (g (%rl-make-master path))
        (%sv-commit "one")
        (setf one (%rl-logs g))
        (%rl-with-failing-truncate
         (lambda ()
           (signals %rl-disk-full
             (%rl-fail-at g 60 (lambda () (%sv-commit "two")))))))
      (is (equalp one (mapcar #'%rl-octets (%rl-log-files path)))))))

(test an-open-removes-a-part-that-could-not-be-removed
  "Nor at the close.  Nothing was committed since the log was started, so
the next open has a log of the same name."
  (%rl-with-store (path)
    (%rl-with-failing-truncate
     (lambda ()
       (%rl-with-graph (g (%rl-make-master path))
         (signals %rl-disk-full
           (%rl-fail-at g -1 (lambda () (%sv-commit "longer" 3)))))))
    (is (plusp (length (%rl-octets (first (%rl-log-files path))))))
    (%rl-with-graph (g (%rl-open-master path))
      (is (equalp '(#()) (%rl-logs g)))
      (%sv-commit "one")
      (is (equal '((1)) (%rl-logged-ids g))))))

(test an-open-goes-on-after-what-its-log-holds
  "No commit and open in turn make a log that the next open finds with
something in it; a store put back from a copy can."
  (%rl-with-store (path)
    (%rl-with-graph (g (%rl-make-master path))
      (%sv-commit "one"))
    (let* ((log (first (%rl-log-files path)))
           (one (%rl-octets log)))
      (%sv-write-file (make-pathname :name "replication-0000000000000002"
                                     :defaults log)
                      one)
      (%rl-with-graph (g (%rl-open-master path))
        (%sv-commit "two")
        (is (equal '((1) (1 2)) (%rl-logged-ids g)))
        (is (equalp one (subseq (second (%rl-logs g)) 0 (length one))))))))

(test a-size-past-the-end-of-the-log-is-not-allocated
  "An older release could go on after part of a transaction, and what
follows was then read as its size."
  (%rl-with-transactions (dir txs '(1 1))
    (destructuring-bind (one two)
        (mapcar (lambda (tx) (%sv-octets (rest tx))) txs)
      (let ((log (merge-pathnames "replication-0000000000000001.log" dir))
            (bad (copy-seq two)))
        (graph-db::serialize-uint64 bad (expt 2 45) 26) ; the write size
        (%sv-write-file log (%sv-octets (list one bad)))
        (%sv-with-socket-pair (client server)
          (is-false (graph-db::stream-replication-log server log 1))
          (is (equalp one (%sv-arrived client server))))
        ;; The same in a write's own size, which a peer reads.
        (let ((bad (copy-seq two)))
          (graph-db::serialize-uint64 bad (expt 2 45) 34)
          (%sv-write-file log bad)
          (with-open-file (in log :element-type '(unsigned-byte 8))
            (graph-db::read-stream-packet in)
            (signals error (graph-db::read-stream-packet in))))))))

;;; --- GH #10109: the first open is in a role that does not feed ------------

(test a-plain-open-logs-what-a-killed-master-left
  "The store of a master of the files' engine, killed in a commit, and
opened first as a plain store by this engine: its replication logs end
as the master's own recovery leaves them, whatever the kill left of the
transaction there, and a slave is sent it."
  (dolist (kill (list (lambda (g) (%rl-commit-cut g 0))
                      (lambda (g) (%rl-commit-cut g 60))
                      (lambda (g) (%rl-commit-cut g +rl-whole+))))
    (%rl-with-store (path)
      (let ((due (%rl-killed-master path kill)))
        (%rl-with-graph (g (%rl-open path))
          (is (equalp due (%rl-logs g))))
        (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
          (is (equalp due (%rl-logs g)))
          (is (equal '((1 2) (3 4)) (%rl-logged-ids g)))
          (is (equalp (second due) (%rl-sent g 2))))))))

(test the-last-id-of-a-growing-log-is-read-each-time
  "A store without a commit log writes its replication log at each
commit: what GH #10110 remembers is not for it."
  (%rl-with-store (path)
    (%rl-with-graph (g (%rl-make-master path))
      (%sv-commit "one")
      (is (= 1 (graph-db::older-feed-end g)))
      (%sv-commit "two")
      (is (= 2 (graph-db::older-feed-end g))))))
