;;;; tests/peer-recovery-tests.lisp -- what a killed peer's next open does
;;;; with its feed (GH #555): GH #551 for a hub or a device, whose entries
;;;; start with the op's identity.

(in-package #:graph-db/test)

(def-suite peer-recovery-suite
  :description "The feed of a peer that was killed."
  :in graph-db-suite)

(in-suite peer-recovery-suite)

;;; The schema is peer-unique-tests': PU-USER, whose CODE is unique to
;;; each author.  The helpers named %RL- are recovered-log-tests'.

(defparameter *pk-author* (id16 6) "The author of an op a hub re-homes.")

(defun %pk-role (role)
  (list* :peer-role role :origin-id *pu-dev-origin* :replication-key "k"
         (ecase role
           (:hub '(:replication-port 0))
           (:device '(:replication-port 1 :peer-host "127.0.0.1")))))

(defun %pk-make (path role memory-p)
  (if memory-p
      (apply #'graph-db::make-memory-graph *pu-graph-name* path (%pk-role role))
      (apply #'make-graph *pu-graph-name* path :buffer-pool-size 1000
             (%pk-role role))))

(defun %pk-open (path role memory-p)
  (if memory-p
      (apply #'graph-db::open-memory-graph *pu-graph-name* path (%pk-role role))
      (apply #'open-graph *pu-graph-name* path :buffer-pool-size 1000
             :if-not-closed :recover (%pk-role role))))

(defun %pk-commit (code)
  (with-transaction () (make-pu-user :code code)))

(defun %pk-codes (g)
  (sort (map-vertices #'pu-code g :collect-p t :vertex-type 'pu-user)
        #'string<))

(defun %pk-feed (g)
  "Each op in G's feed, as (ID OP-ID ORIGIN LAMPORT)."
  (loop for log in (graph-db::all-replication-logs g)
        nconc (with-open-file (in log :element-type '(unsigned-byte 8))
                (loop for meta = (graph-db::read-stream-packet in)
                      while meta
                      collect (multiple-value-bind (origin op-id lamport)
                                  (graph-db::deserialize-peer-meta meta)
                                (let ((header
                                        (%sv-header
                                         (graph-db::read-stream-packet
                                          in))))
                                  (loop repeat (graph-db::write-count header)
                                        do (graph-db::read-stream-packet in))
                                  (list (graph-db::transaction-id header)
                                        op-id origin lamport)))))))

(defun %pk-rehomed (g code)
  "An op *PK-AUTHOR* pushes to the hub G: a user of CODE."
  (values (pu-authored-create g 'pu-user `((:code . ,code)) *pk-author*
                              :lamport 40)))

;;; --- A peer killed in a commit --------------------------------------------

(defparameter *pk-kills*
  (append (loop for cut in (list 0 20 70 +rl-whole+)
                collect (let ((cut cut))
                          (lambda (g commit) (%rl-kill-at g cut commit))))
          (list (lambda (g commit)
                  (declare (ignore g))
                  (%rl-uncleaned commit))))
  "Nothing in the feed; part of the identity; that and part of the
transaction; all of it; and applied.")

(defun %pk-check-own (role memory-p kill)
  "KILL a peer in its second commit, and check its next two opens."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path role memory-p))
      (%pk-commit "one")
      (funcall kill g (lambda () (%pk-commit "two"))))
    (unless memory-p (%oh-leave-marker path))
    (let ((feed nil))
      (%rl-with-graph (g (%pk-open path role memory-p))
        (setf feed (%pk-feed g))
        (is (equal '("one" "two") (%pk-codes g)))
        (is (equal '(1 2) (mapcar #'first feed)))
        (is (every (lambda (op) (graph-db::op-applied-p g (second op)))
                   feed)
            "each op is known when it comes back from the hub")
        (is (every (lambda (op) (equalp *pu-dev-origin* (third op))) feed))
        (%pk-commit "three")
        (is (apply #'< (mapcar #'fourth (%pk-feed g)))))
      (%rl-with-graph (g (%pk-open path role memory-p))
        (is (equal '("one" "three" "two") (%pk-codes g)))
        (is (equal '(1 2 3) (mapcar #'first (%pk-feed g))))
        (is (equalp feed (butlast (%pk-feed g)))
            "an op keeps its identity")))))

(test a-killed-devices-op-is-in-its-feed-once
  (dolist (kill *pk-kills*)
    (%pk-check-own :device nil kill)))

(test a-killed-hubs-own-op-is-in-its-feed-once
  (%pk-check-own :hub nil (second *pk-kills*)))

(test a-killed-memory-devices-op-is-in-its-feed-once
  "It keeps its .txn files until a checkpoint, and replays every one at
each open."
  (dolist (kill (list (first *pk-kills*) (third *pk-kills*)
                      (first (last *pk-kills*))))
    (%pk-check-own :device t kill)))

(test a-killed-hub-re-homes-an-op-once-and-as-its-authors
  "The device has no answer, so it pushes the op again."
  (dolist (kill *pk-kills*)
    (%rl-with-store (path)
      (let ((op nil))
        (%rl-with-graph (g (%pk-make path :hub nil))
          (%pk-commit "one")
          (setf op (%pk-rehomed g "two"))
          (funcall kill g (lambda ()
                            (graph-db::rehome-authored-op g op))))
        (%oh-leave-marker path)
        (%rl-with-graph (g (%pk-open path :hub nil))
          (is (equalp (list 2 (graph-db::peer-op-op-id op) *pk-author* 40)
                      (second (%pk-feed g))))
          (is (null (graph-db::rehome-authored-op g op))
              "the second push is known")
          (is (equal '("one" "two") (%pk-codes g)))
          (%pk-commit "three")
          (is (equal '(1 2 3) (mapcar #'first (%pk-feed g))))
          (is (< 40 (fourth (third (%pk-feed g))))
              "the hub's clock is past the op it took in"))))))

(test a-replayed-op-is-its-authors
  "PU-USER's CODE is unique to each author: after the replay the hub may
use the code itself, and the author may not use it again."
  (dolist (memory-p '(nil t))
    (%rl-with-store (path)
      (%rl-with-graph (g (%pk-make path :hub memory-p))
        (%rl-kill-at g 0 (lambda ()
                       (graph-db::rehome-authored-op
                        g (%pk-rehomed g "taken")))))
      (unless memory-p (%oh-leave-marker path))
      (%rl-with-graph (g (%pk-open path :hub memory-p))
        (finishes (%pk-commit "taken"))
        (signals unique-constraint-violation
          (graph-db::rehome-authored-op g (%pk-rehomed g "taken")))))))

(test a-feed-cut-anywhere-is-completed
  "A feed of three ops cut at every octet, with the files of all three."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :hub nil))
      (dolist (code '("one" "two" "three"))
        (%rl-uncleaned (lambda () (%pk-commit code))))
      (with-temp-directory (dir)
        (let ((all (%rl-octets (graph-db::replication-log-file g)))
              (log (merge-pathnames "replication-0000000000000001.log" dir))
              (files (%rl-files g "txn"))
              (wrong '()))
          (loop for cut from 0 to (length all)
                do (%sv-write-file log (subseq all 0 cut))
                   (graph-db::complete-replication-log log files)
                   (unless (equalp all (%rl-octets log))
                     (push cut wrong)))
          (is (= 3 (length files)))
          (is (null wrong) "~D of ~D cuts" (length wrong)
              (1+ (length all))))))))

(test an-op-a-hub-cannot-log-is-taken-in-when-it-is-pushed-again
  "GH #556: the failed commit leaves nothing that makes it look applied."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :hub nil))
      (let ((op (%pk-rehomed g "one")))
        (signals %rl-disk-full
          (%rl-fail-at g 70 (lambda ()
                              (graph-db::rehome-authored-op g op))))
        (is (null (%pk-codes g)))
        (is (null (%pk-feed g)))
        (is-true (graph-db::rehome-authored-op g op))
        (is (equal '("one") (%pk-codes g)))
        (is (equalp (list (list 2 (graph-db::peer-op-op-id op)
                                *pk-author* 40))
                    (%pk-feed g)))))))

;;; --- A .txn file with no identity -----------------------------------------

(defun %pk-strip-identity (file &optional (left 0))
  "Make FILE, a peer's .txn file, what release 5.2.1 wrote, or that and
LEFT octets of an identity."
  (let ((octets (%rl-octets file)))
    (%sv-write-file file (subseq octets 0
                                 (+ left
                                    (- (length octets)
                                       graph-db::+peer-meta-packet-size+))))))

(test an-older-releases-file-is-given-an-identity
  "Written to the file before the feed: a recovery that is killed too
goes on with the same one."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :device nil))
      (%pk-commit "one")
      (%rl-kill-at g 0 (lambda () (%pk-commit "two")))
      (%pk-strip-identity (first (%rl-files g "txn"))))
    (%oh-leave-marker path)
    (let ((file nil) (log nil))
      (unwind-protect
           (progn
             (setf graph-db::*after-apply-tx-writes-hook*
                   (lambda ()
                     (setf file (%rl-octets
                                 (first (%rl-files *graph* "txn")))
                           log (%rl-octets
                                (first (%rl-files *graph* "log"))))))
             (%rl-with-graph (g (%pk-open path :device nil))
               (let ((feed (%pk-feed g)))
                 (is (equal '(1 2) (mapcar #'first feed)))
                 (is (equalp *pu-dev-origin* (third (second feed))))
                 (is (< (fourth (first feed)) (fourth (second feed))))
                 (is-true (graph-db::op-applied-p
                           g (second (second feed))))
                 (is (search (second (second feed)) file :test #'=)
                     "the identity is in the file")
                 (is (search (second (second feed)) log :test #'=)
                     "and in the feed, before the replay"))))
        (setf graph-db::*after-apply-tx-writes-hook* nil)))))

(test a-file-with-part-of-an-identity-is-given-a-whole-one
  "The recovery that gave it one was killed as it wrote it."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :device nil))
      (%rl-kill-at g 0 (lambda () (%pk-commit "one")))
      (%pk-strip-identity (first (%rl-files g "txn")) 20))
    (%oh-leave-marker path)
    (%rl-with-graph (g (%pk-open path :device nil))
      (is (equal '("one") (%pk-codes g)))
      (destructuring-bind ((id op-id origin lamport)) (%pk-feed g)
        (is (= 1 id))
        (is-true (graph-db::op-applied-p g op-id))
        (is (equalp *pu-dev-origin* origin))
        (is (= 2 lamport) "the second stamp: the kill took the first")))))

(test a-peers-file-recovered-by-a-master-is-logged-without-the-identity
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :hub nil))
      (%rl-kill-at g 0 (lambda () (%pk-commit "one"))))
    (%oh-leave-marker path)
    (%rl-with-graph (g (apply #'open-graph *pu-graph-name* path
                              :buffer-pool-size 1000
                              :if-not-closed :recover *rl-master*))
      (is (equal '((1) ()) (%rl-logged-ids g))))))

;;; --- The rest of a peer's state -------------------------------------------

(test a-memory-peer-keeps-its-rejections
  "It never loaded them, and its next close wrote none over them."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :device t))
      (graph-db::record-peer-rejection
       g (graph-db::make-peer-rejection
          :op-id (graph-db::gen-op-id) :origin *pu-dev-origin*
          :lamport 1 :device-seq 1 :condition "C" :message "M")))
    (loop repeat 2
          do (%rl-with-graph (g (%pk-open path :device t))
               (is (= 1 (length (graph-db::get-peer-rejections g))))))))
