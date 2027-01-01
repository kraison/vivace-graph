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

;;; A peer here is one of the files' engine, on disk or in memory, with
;;; a .txn file for each commit and a replication log
;;; (GRAPH-DB::*COMMITS-TO-FILES-P*): the engine opens what such an
;;; engine left.  A peer on the commit log: tests/peer-feed-tests.lisp,
;;; and in memory tests/memory-log-tests.lisp (GH #10079).

(defun %pk-make (path role memory-p)
  (let ((graph-db::*commits-to-files-p* t))
    (if memory-p
        (apply #'graph-db::make-memory-graph *pu-graph-name* path
               (%pk-role role))
        (apply #'make-graph *pu-graph-name* path :buffer-pool-size 1000
               (%pk-role role)))))

(defun %pk-open (path role memory-p)
  (let ((graph-db::*commits-to-files-p* t))
    (if memory-p
        (apply #'graph-db::open-memory-graph *pu-graph-name* path
               (%pk-role role))
        (apply #'open-graph *pu-graph-name* path :buffer-pool-size 1000
               :if-not-closed :recover (%pk-role role)))))

(defun %pk-commit (code)
  (with-transaction () (make-pu-user :code code)))

(defun %pk-codes (g)
  (sort (map-vertices #'pu-code g :collect-p t :vertex-type 'pu-user)
        #'string<))

(defun %pk-feed (g)
  "Each op in G's feed, as (ID OP-ID ORIGIN LAMPORT): of its replication
logs, and of its commit log when it has one."
  (let ((ops '()))
    (graph-db::map-peer-ops
     (lambda (meta header writes)
       (declare (ignore writes))
       (multiple-value-bind (origin op-id lamport)
           (graph-db::deserialize-peer-meta meta)
         (push (list (graph-db::transaction-id (%sv-header header))
                     op-id origin lamport)
               ops)))
     g :upto :appended)
    (nreverse ops)))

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

(defun %pk-writes-end (octets)
  "Where the writes end in OCTETS, a .txn file's."
  (+ graph-db::+tx-header-size+
     (graph-db::write-size
      (graph-db::deserialize-tx-header-vector
       (subseq octets 0 graph-db::+tx-header-size+)))))

(defun %pk-strip-identity (file &optional (left 0))
  "Make FILE, a peer's .txn file, what release 5.2.1 wrote, or that and
LEFT octets of an identity."
  (let ((octets (%rl-octets file)))
    (%sv-write-file file (subseq octets 0 (+ left (%pk-writes-end octets))))))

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

(defun %pk-apply-unrecorded (condition)
  "A handler of UNFINISHED-PEER-OP-ERROR that asks for the open."
  (declare (ignore condition))
  (invoke-restart 'graph-db:apply-unrecorded))

(test a-peers-file-recovered-by-a-master-is-logged-without-the-identity
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-make path :hub nil))
      (%rl-kill-at g 0 (lambda () (%pk-commit "one"))))
    (%oh-leave-marker path)
    (flet ((open-master ()
             (apply #'open-graph *pu-graph-name* path
                    :buffer-pool-size 1000
                    :if-not-closed :recover *rl-master*)))
      ;; Refused, unless the caller asks (GH #10115).
      (signals graph-db:unfinished-peer-op-error (open-master))
      (%rl-with-graph (g (handler-bind ((graph-db:unfinished-peer-op-error
                                          #'%pk-apply-unrecorded))
                           (open-master)))
        ;; The peer's log alone: a master's open makes no replication
        ;; log of its own since GH #10078.
        (is (equal '((1)) (%rl-logged-ids g)))))))

;;; --- A conflict a re-homed op surfaces (GH #558) ---------------------------

;;; The schema is graph-tests', the policy peer-merge-apply-tests': a
;;; G-PERSON's NAME is a safety field, its AGE goes to the later edit.

(defvar *pk-files-p* nil
  "True while %PK-POLICY-HUB is to make or open a hub of the files'
engine (GRAPH-DB::*COMMITS-TO-FILES-P*).")

(defun %pk-policy-hub (path &rest open-args)
  (let ((graph-db::*commits-to-files-p* *pk-files-p*))
    (apply (if open-args #'open-graph #'make-graph)
           *integration-graph-name* path :buffer-pool-size 1000
           :merge-policy *apply-policy*
           (append open-args (%pk-role :hub)))))

(defun %pk-state-files (g)
  "What a kill leaves of G beside its tables: its log, its .txn files,
its conflicts, and its stamps and origins with their logs."
  (append (%rl-files g "log") (%rl-files g "txn") (%rl-files g "vgl")
          (remove-if-not #'probe-file
                         (list (graph-db::peer-conflicts-file g)
                               (graph-db::field-stamps-file g)
                               (graph-db::field-stamps-log g)
                               (graph-db::node-origins-file g)
                               (graph-db::node-origins-log g)))))

(defun %pk-left (g)
  "=> a function that puts G's files back as they are now, for when G is
closed."
  (let ((left (loop for file in (%pk-state-files g)
                    collect (cons file (%rl-octets file)))))
    (lambda ()
      (mapc #'delete-file (%pk-state-files g))
      (loop for (file . octets) in left
            do (%sv-write-file file octets)))))

(defun %pk-kill-in (g name here-p fun)
  "Call FUN, killed at the first call of the function NAME whose arguments
HERE-P accepts.  => a function that puts G's files back as the kill left
them, for when G is closed: a throw undoes a commit, and a close writes
what is only in memory.  NIL when FUN was not killed."
  (let ((function (fdefinition name))
        (left nil))
    (unwind-protect
         (catch '%pk-killed
           (setf (fdefinition name)
                 (lambda (&rest args)
                   (when (apply here-p args)
                     (setf left (%pk-left g))
                     (throw '%pk-killed nil))
                   (apply function args)))
           (funcall fun))
      (setf (fdefinition name) function))
    left))

(defun %pk-renames-to (type)
  (lambda (old new)
    (declare (ignore old))
    (search type (namestring new))))

(defun %pk-check-conflict (name here-p)
  "Kill a hub in NAME while it re-homes a release of a hazard, which its
policy refuses, and check it after the device has pushed that again."
  (%rl-with-store (path)
    (let ((op nil) (id nil) (put-back nil))
      (%rl-with-graph (g (%pk-policy-hub path))
        (setf id (id (with-transaction ()
                       (make-g-person :name "DANGER" :age 5)))
              op (make-authored-op (lookup-vertex id)
                                   '((:name . "DANGER") (:age . 5))
                                   '((:name . "SAFE") (:age . 9))
                                   10 *pk-author*)
              put-back (%pk-kill-in
                        g name (funcall here-p g)
                        (lambda () (graph-db::rehome-authored-op g op)))))
      (is-true put-back "~(~A~) is called" name)
      (when put-back
        (funcall put-back)
        (%oh-leave-marker path)
        (%rl-with-graph (g (%pk-policy-hub path :if-not-closed :recover))
          (graph-db::rehome-authored-op g op)
          (let ((conflicts (graph-db::get-peer-conflicts g))
                (person (lookup-vertex id)))
            (is (= 1 (length conflicts)) "killed in ~(~A~)" name)
            (is (equal '("DANGER" "SAFE")
                       (loop for c in conflicts
                             collect (graph-db::peer-conflict-kept-value c)
                             collect (graph-db::peer-conflict-loser-value
                                      c))))
            (is (equal '("DANGER" 9) (list (slot-value person 'name)
                                           (slot-value person 'age))))
            (is (= 1 (count (graph-db::peer-op-op-id op) (%pk-feed g)
                            :key #'second :test #'equalp)))))))))

(test a-killed-hub-has-the-conflict-once
  "Killed before the conflict is recorded; with it written and not in
place; with it recorded and the op not committed; with the op's record
in the log and neither its stamps made nor the op known as applied; and
with all of that done."
  (flet ((anywhere (g) (declare (ignore g)) (constantly t)))
    (%pk-check-conflict 'graph-db::record-peer-conflicts #'anywhere)
    (%pk-check-conflict 'graph-db::%posix-rename
                        (lambda (g)
                          (declare (ignore g))
                          (%pk-renames-to "conflicts.dat")))
    (%pk-check-conflict 'graph-db::commit-log-append #'anywhere)
    (%pk-check-conflict 'graph-db::record-committed-op #'anywhere)
    (%pk-check-conflict 'graph-db::record-applied-op #'anywhere)
    (%pk-check-conflict 'graph-db::apply-stamp-changes #'anywhere)))

(test a-killed-hub-of-the-files-engine-has-the-conflict-once
  "As above, at that engine's steps: with the conflict recorded and the
op not committed; with the op committed and not in the feed; in the feed
and not known as applied."
  (let ((*pk-files-p* t))
    (flet ((anywhere (g) (declare (ignore g)) (constantly t)))
      (%pk-check-conflict 'graph-db::record-peer-conflicts #'anywhere)
      (%pk-check-conflict 'graph-db::%posix-rename
                          (lambda (g)
                            (declare (ignore g))
                            (%pk-renames-to "conflicts.dat")))
      (%pk-check-conflict 'graph-db::%posix-rename
                          (lambda (g)
                            (declare (ignore g))
                            (%pk-renames-to ".txn")))
      (%pk-check-conflict 'graph-db::%posix-pwrite-octets
                          (lambda (g)
                            (let ((log (graph-db::replication-log
                                        (graph-db::transaction-manager g))))
                              (lambda (fd octets offset)
                                (declare (ignore octets offset))
                                (eql fd log)))))
      (%pk-check-conflict 'graph-db::record-applied-op #'anywhere)
      (%pk-check-conflict 'graph-db::apply-stamp-changes #'anywhere))))

(test an-op-a-hub-refuses-leaves-no-conflict
  "A commit validator refuses it after the merge has surfaced one."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-policy-hub path))
      (let* ((person (with-transaction ()
                       (make-g-person :name "DANGER" :age 5)))
             (op (make-authored-op person
                                   '((:name . "DANGER") (:age . 5))
                                   '((:name . "SAFE") (:age . 9))
                                   10 *pk-author*))
             (graph-db::*commit-validators*
               (cons (lambda (tx graph)
                       (declare (ignore tx graph))
                       (error '%rl-disk-full))
                     graph-db::*commit-validators*)))
        (signals %rl-disk-full (graph-db::rehome-authored-op g op))
        (is (null (graph-db::get-peer-conflicts g)))))))

(defun %pk-release-op (people lamport)
  "One op that sets the NAME of each of PEOPLE from DANGER to SAFE."
  (let ((ops (loop for person in people
                   collect (make-authored-op person
                                             '((:name . "DANGER"))
                                             '((:name . "SAFE"))
                                             lamport *pk-author*))))
    (setf (graph-db::peer-op-writes (first ops))
          (mapcan (lambda (op) (copy-list (graph-db::peer-op-writes op)))
                  ops))
    (first ops)))

(defun %pk-fail-rename (type fun)
  "Call FUN with every rename to a name that has TYPE in it failing."
  (let ((function (fdefinition 'graph-db::%posix-rename)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%posix-rename)
                 (lambda (old new)
                   (if (search type (namestring new))
                       (error '%rl-disk-full)
                       (funcall function old new))))
           (funcall fun))
      (setf (fdefinition 'graph-db::%posix-rename) function))))

(test a-conflict-that-cannot-be-written-stops-its-op
  "The op is not committed, so the device pushes it again, and then the
conflict is on disk and not only in memory."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-policy-hub path))
      (let* ((person (with-transaction ()
                       (make-g-person :name "DANGER" :age 5)))
             (op (make-authored-op person
                                   '((:name . "DANGER") (:age . 5))
                                   '((:name . "SAFE") (:age . 9))
                                   10 *pk-author*)))
        (flet ((push-op () (graph-db::rehome-authored-op g op)))
          (signals %rl-disk-full (%pk-fail-rename "conflicts.dat" #'push-op))
          (is (= 5 (slot-value (lookup-vertex (id person)) 'age)))
          (is (null (graph-db::get-peer-conflicts g)))
          (is-true (push-op))
          (is (= 9 (slot-value (lookup-vertex (id person)) 'age)))
          (graph-db::load-peer-conflicts g)
          (is (= 1 (length (graph-db::get-peer-conflicts g)))))))))

(test a-rejection-that-cannot-be-written-is-written-the-next-time
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-policy-hub path))
      (flet ((refuse ()
               (graph-db::record-peer-rejection
                g (graph-db::make-peer-rejection
                   :op-id (id16 1) :origin (id16 1) :lamport 1
                   :device-seq 1 :condition "C" :message "M"))))
        (signals %rl-disk-full (%pk-fail-rename "rejections.dat" #'refuse))
        (refuse)
        (graph-db::load-peer-rejections g)
        (is (= 1 (length (graph-db::get-peer-rejections g))))))))

(test every-conflict-of-an-op-is-recorded-as-that-ops
  "Two ops release two hazards each: four conflicts, the newest first."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-policy-hub path))
      (let* ((people (with-transaction ()
                       (list (make-g-person :name "DANGER" :age 1)
                             (make-g-person :name "DANGER" :age 2))))
             (ops (loop for lamport in '(10 11)
                        collect (%pk-release-op people lamport)))
             (op-ids (mapcar #'graph-db::peer-op-op-id ops)))
        (dolist (op ops)
          (is-true (graph-db::rehome-authored-op g op)))
        (is (equalp (loop for op-id in (reverse op-ids)
                          nconc (loop for person in (reverse people)
                                      collect (list (id person) op-id)))
                    (loop for c in (graph-db::get-peer-conflicts g)
                          collect (list (graph-db::peer-conflict-node-id c)
                                        (graph-db::peer-conflict-op-id
                                         c)))))))))

(defun %pk-policy (surface-p)
  "A policy that takes the incoming NAME, and surfaces the one it replaces
when SURFACE-P, called each time, is true."
  (graph-db::make-merge-policy
   :field-bucket (lambda (type slot)
                   (declare (ignore type))
                   (if (eq slot :name) :safety :lww))
   :safety-merge (lambda (slot local incoming local-newer-p)
                   (declare (ignore slot local local-newer-p))
                   (values incoming (funcall surface-p)))))

(test a-retried-op-has-the-conflicts-of-its-last-attempt
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-policy-hub path))
      (let* ((merges 0)
             (person (with-transaction ()
                       (make-g-person :name "DANGER" :age 5)))
             (op (%pk-release-op (list person) 10))
             (graph-db::*commit-validators*
               (cons (lambda (tx graph)
                       (declare (ignore graph))
                       (when (= merges 1)
                         (error 'graph-db::validation-conflict
                                :transaction tx)))
                     graph-db::*commit-validators*)))
        (setf (graph-db::merge-policy g)
              (%pk-policy (lambda () (= 1 (incf merges)))))
        (is-true (graph-db::rehome-authored-op g op))
        (is (= 2 merges))
        (is (null (graph-db::get-peer-conflicts g)))))))

(test a-killed-device-has-the-conflict-once
  "The device takes the incoming value, so once it has applied the op the
two are equal, and a merge has nothing to surface."
  (dolist (name '(graph-db::record-peer-conflicts
                  graph-db::apply-tx-writes
                  graph-db::apply-stamp-changes
                  graph-db::record-applied-op))
    (%rl-with-store (path)
      (%rl-with-graph (g (apply #'make-graph *integration-graph-name* path
                                :buffer-pool-size 1000
                                :merge-policy (%pk-policy (constantly t))
                                (%pk-role :device)))
        (let* ((person (with-transaction ()
                         (make-g-person :name "DANGER" :age 5)))
               (op (%pk-release-op (list person) 10)))
          (flet ((apply-op () (graph-db::apply-peer-authored-op g op)))
            (is-true (%pk-kill-in g name (constantly t) #'apply-op)
                     "~(~A~) is called" name)
            (is-true (apply-op))
            (is (equal '(("SAFE" "DANGER"))
                       (loop for c in (graph-db::get-peer-conflicts g)
                             collect (list (graph-db::peer-conflict-kept-value
                                            c)
                                           (graph-db::peer-conflict-loser-value
                                            c))))
                "killed in ~(~A~)" name)
            (is (equal "SAFE" (slot-value (lookup-vertex (id person))
                                          'name)))))))))

(test a-close-writes-what-was-recorded-while-it-waited
  "PERSIST-PEER-CONFLICTS and -REJECTIONS read their lists under the lock."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-policy-hub path))
      (flet ((check (lock persist record load count)
               (let ((thread nil))
                 ;; The gate before the lock, as every writer of a
                 ;; store's file takes them (GH #10119).
                 (graph-db::with-store-gate (g)
                   (bordeaux-threads:with-recursive-lock-held
                       ((funcall lock g))
                     (setf thread (bordeaux-threads:make-thread
                                   (lambda () (funcall persist g))))
                     ;; Long enough for it to come to the lock.
                     (sleep 0.3)
                     (funcall record)))
                 (bordeaux-threads:join-thread thread)
                 (funcall load g)
                 (is (= 1 (length (funcall count g)))))))
        (check #'graph-db::peer-conflicts-lock
               #'graph-db::persist-peer-conflicts
               (lambda ()
                 (graph-db::record-peer-conflict
                  g (graph-db::make-peer-conflict
                     :node-id (id16 1) :slot :name :op-id (id16 1))))
               #'graph-db::load-peer-conflicts
               #'graph-db::get-peer-conflicts)
        (check #'graph-db::peer-rejections-lock
               #'graph-db::persist-peer-rejections
               (lambda ()
                 (graph-db::record-peer-rejection
                  g (graph-db::make-peer-rejection
                     :op-id (id16 1) :origin (id16 1) :lamport 1
                     :device-seq 1 :condition "C" :message "M")))
               #'graph-db::load-peer-rejections
               #'graph-db::get-peer-rejections)))))

(test a-kept-edge-surfaces-its-conflict-with-nothing-to-write
  "The hub keeps an edge a device removed: the op's transaction is empty,
and the conflict is all there is of it."
  (with-edge-hub (g)
    (destructuring-bind (a b)
        (with-transaction ()
          (list (make-g-person :name "a") (make-g-person :name "b")))
      (let* ((edge (with-transaction () (make-g-knows :from a :to b)))
             (op (make-edge-delete-op edge *pk-author* 10)))
        (is-true (graph-db::rehome-authored-op g op))
        (is (= 1 (length (graph-db::get-peer-conflicts g))))
        (is (null (graph-db::rehome-authored-op g op)))
        (is (= 1 (length (graph-db::get-peer-conflicts g))))))))

(test a-peers-files-are-replaced-whole
  "A peer killed while it writes one has the one before it: a part cannot
be read, and the next open failed on it."
  (%rl-with-store (path)
    (%rl-with-graph (g (%pk-policy-hub path))
      (flet ((conflict (n)
               (graph-db::record-peer-conflict
                g (graph-db::make-peer-conflict
                   :node-id (id16 n) :slot :name :op-id (id16 n))))
             (rejection (n)
               (graph-db::record-peer-rejection
                g (graph-db::make-peer-rejection
                   :op-id (id16 n) :origin (id16 n) :lamport n
                   :device-seq n :condition "C" :message "M")))
             (stamps (n)
               (graph-db::set-node-field-stamp g (id16 n) :name n (id16 n))
               (graph-db::persist-field-stamps g))
             (origins (n)
               (graph-db::set-node-origin g (id16 n) (id16 n))
               (graph-db::persist-node-origins g)))
        (loop for (write file) in
              (list (list #'conflict (graph-db::peer-conflicts-file g))
                    (list #'rejection (graph-db::peer-rejections-file g))
                    (list #'stamps (graph-db::field-stamps-file g))
                    (list #'origins (graph-db::node-origins-file g)))
              do (funcall write 1)
                 (let ((before (%rl-octets file)))
                   (is (plusp (length before)))
                   (%pk-kill-in g 'graph-db::%posix-rename (constantly t)
                                (lambda () (funcall write 2)))
                   (is (equalp before (%rl-octets file))
                       "~A" (pathname-name file))
                   (funcall write 3)
                   (is (< (length before) (length (%rl-octets file))))))))))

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
