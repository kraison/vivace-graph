;;;; tests/applied-flag-tests.lisp -- a transaction's log file says when
;;;; it has been applied, or refused, and no open replays it then (GH
;;;; #10027).  So a file that cannot be deleted, as Windows refuses while
;;;; another program holds it, stops nothing (GH #10008).
;;;;
;;;; The stores here are masters: a plain store has a commit log and no
;;;; such file since GH #10077 (tests/commit-durability-tests.lisp); a
;;;; master, a slave, a peer and a memory graph keep theirs.

(in-package #:graph-db/test)

(def-suite applied-flag-suite
  :description "Log files that outlive their transaction."
  :in graph-db-suite)

(in-suite applied-flag-suite)

(def-vertex af-item ()
  ((tag :type string :unique t)
   (size :type integer :index t)
   (label :type string))
  :af-graph)

;;; --- Helpers --------------------------------------------------------------

(defun %af-call-swapping (name function thunk)
  "Call THUNK while the engine's function NAME is (FUNCTION old).  For
every thread: a slave applies in its own."
  (let ((old (fdefinition name)))
    (unwind-protect
         (progn (setf (fdefinition name) (funcall function old))
                (funcall thunk))
      (setf (fdefinition name) old))))

(defun %af-call-with-kept-files (stays-p thunk)
  "Call THUNK while no log file for which STAYS-P is true can be
deleted, or renamed to .committed."
  (flet ((check (file)
           (when (and (equal "txn" (pathname-type (pathname file)))
                      (funcall stays-p file))
             (error "~A is held" file))))
    (%af-call-swapping
     'graph-db::%delete-file
     (lambda (old)
       (lambda (file &rest args) (check file) (apply old file args)))
     (lambda ()
       (%af-call-swapping
        'graph-db::%posix-rename
        (lambda (old)
          (lambda (from to)
            (when (search ".committed" (namestring to)) (check from))
            (funcall old from to)))
        thunk)))))

(defmacro with-kept-files ((&optional (stays-p '(constantly t))) &body body)
  `(%af-call-with-kept-files ,stays-p (lambda () ,@body)))

(defun %af-make (path)
  (make-graph :af-graph path :buffer-pool-size 1000
                             :master-p t :replication-port 0
                             :replication-key "k"))

(defun %af-open (path)
  (open-graph :af-graph path :buffer-pool-size 1000
                             :if-not-closed :recover
                             :master-p t :replication-port 0
                             :replication-key "k"))

(defun %af-add (tag &key (size 1) (label "new"))
  "Commit an item to *GRAPH*."
  (with-transaction () (make-af-item :tag tag :size size :label label)))

(defun %af-find (tag) (unique-lookup *graph* 'af-item 'tag tag))

(defun %af-label (tag) (slot-value (%af-find tag) 'label))

(defun %af-relabel (tag label)
  "Commit LABEL as that of the item TAG of *GRAPH*."
  (with-transaction ()
    (let ((node (copy (%af-find tag))))
      (setf (slot-value node 'label) label)
      (save node))))

(defun %af-state (g)
  "G's items by a scan, sorted; and whether both indexes say the same."
  (let ((items (map-vertices (lambda (n)
                               (list (slot-value n 'tag)
                                     (slot-value n 'size)
                                     (slot-value n 'label)))
                             g :collect-p t :vertex-type 'af-item)))
    (values
     (sort (copy-list items) #'string< :key #'first)
     (and (loop for (tag) in items
                for n = (unique-lookup g 'af-item 'tag tag)
                always (and n (equal tag (slot-value n 'tag))))
          (loop for size from 0 below 10
                always (= (count size items :key #'second)
                          (length (index-lookup g 'af-item 'size size))))))))

;;; --- A kill ---------------------------------------------------------------

(test a-newer-commit-outlives-an-older-ones-file
  "GH #10027: thread A has applied its commit and not yet deleted its
file; thread B commits to the same node and deletes its own; then the
process dies.  The next open brought A's value back."
  (%rl-with-store (path)
    (let ((reached (bt:make-semaphore)) (go-on (bt:make-semaphore))
          (main (bt:current-thread)) (kept nil))
      (%rl-with-graph (g (%af-make path))
        (%af-add "x")
        (%af-call-swapping
         'graph-db::%delete-file
         (lambda (old)
           (lambda (file &rest args)
             (unless (eq main (bt:current-thread))
               (setf kept (cons file (%rl-octets file)))
               (bt:signal-semaphore reached)
               (bt:wait-on-semaphore go-on :timeout 30))
             (apply old file args)))
         (lambda ()
           (let ((a (bt:make-thread
                     (lambda () (let ((*graph* g)) (%af-relabel "x" "one"))))))
             (is-true (bt:wait-on-semaphore reached :timeout 30))
             (%af-relabel "x" "two")
             (bt:signal-semaphore go-on)
             (bt:join-thread a))))
        (is (equal "two" (%af-label "x"))))
      ;; As the kill would have left it.
      (%sv-write-file (car kept) (cdr kept))
      (%oh-leave-marker path))
    (%rl-with-graph (g (%af-open path))
      (is (equal "two" (%af-label "x")))
      (is (null (%rl-files g "txn"))))))

#+sbcl
(test a-commits-file-is-marked-under-the-manager-lock
  "Marked later, a newer commit could be applied, and its file deleted,
before a kill that leaves this one unmarked."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (let ((held '())
            (lock (graph-db::tried-lock-mutex
                   (graph-db::lock (graph-db::transaction-manager g)))))
        (%af-call-swapping
         'graph-db::%flag-transaction-file
         (lambda (old)
           (lambda (&rest args)
             (push (sb-thread:holding-mutex-p lock) held)
             (apply old args)))
         (lambda () (%af-add "x")))
        (is (= 1 (length held)))
        (is-true (first held))))))

(test a-commit-killed-while-it-is-applied-is-replayed
  "Its file does not say it was applied, as no file of an older release
does: the unique index lacks the node until the replay."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (catch 'killed
        (setf graph-db::*after-apply-tx-writes-hook*
              (lambda () (throw 'killed nil)))
        (%af-add "x"))
      (is (null (%af-find "x")))
      (let ((files (%rl-files g "txn")))
        (is (= 1 (length files)))
        (is (= 0 (aref (%rl-octets (first files)) 8)))))
    (%rl-with-graph (g (%af-open path))
      (is-true (%af-find "x"))
      (is (null (%rl-files g "txn"))))))

;;; --- A file that cannot go ------------------------------------------------

(test a-stuck-log-file-stops-nothing
  "Commits, transactions, scans and snapshots go on, and the first commit
after the files are let go takes them all."
  (dolist (delete-p '(t nil))
    (%rl-with-store (path)
      (%rl-with-graph (g (%af-make path))
        (let ((graph-db::*delete-committed-transaction-files* delete-p))
          (with-kept-files ()
            (dotimes (i 20) (%af-add (format nil "t~D" i)))
            (is (= 20 (length (%rl-files g "txn"))))
            (is (equal "new" (with-transaction () (%af-label "t3"))))
            (graph-db::with-read-snapshot (g)
              (is (= 20 (length (%af-state g))))))
          (%af-add "after")
          (is (null (%rl-files g "txn")))
          ;; The transaction that only read has a file too.
          (is (= (if delete-p 0 22) (length (%rl-files g "committed"))))
          (is (= 21 (length (%af-state g)))))))))

(defun %af-random-commits (n)
  "N commits to *GRAPH*, each a create, a change or a delete of one of
twenty tags."
  (dotimes (i n)
    (let* ((tag (format nil "t~D" (random 20))) (node (%af-find tag)))
      (cond ((null node) (%af-add tag :size (random 10)))
            ((zerop (random 3)) (with-transaction () (mark-deleted node)))
            (t (with-transaction ()
                 (let ((new (copy node)))
                   (setf (slot-value new 'size) (random 10)
                         (slot-value new 'label)
                         (make-string (random 200) :initial-element #\x))
                   (save new))))))))

(test stuck-files-are-never-replayed
  "Whatever the commits did, an open finds the store as the close left
it, and reads none of their files as a transaction to apply."
  (let ((*random-state* #+sbcl (sb-ext:seed-random-state 27)
                        #-sbcl (make-random-state t))
        (logged "") (replayed 0))
    (%rl-with-store (path)
      (let (before)
        (flet ((work ()
                  (with-kept-files ()
                    (%rl-with-graph (g (%af-make path))
                      (%af-random-commits 100)
                      (setf before (%af-state g)))
                    (%rl-with-graph (g (%af-open path))
                      (is (= 100 (length (%rl-files g "txn"))))
                      (is (equal (list before t)
                                 (multiple-value-list (%af-state g))))
                      (%af-random-commits 20)
                      (setf before (%af-state g))))
                  (%rl-with-graph (g (%af-open path))
                    (is (equal (list before t)
                               (multiple-value-list (%af-state g))))
                    (is (null (%rl-files g "txn"))))))
          (setf logged
                (%ucp-logged
                 (lambda ()
                   (%af-call-swapping
                    'graph-db::load-recovery-transaction
                    (lambda (old)
                      (lambda (file) (incf replayed) (funcall old file)))
                    #'work)))))))
    (is (= 0 replayed))
    (is (null (search "reaper" logged)) "~A" logged)))

(test a-close-takes-the-stuck-files
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (with-kept-files () (%af-add "x"))
      (is (= 1 (length (%rl-files g "txn")))))
    (is (null (directory (merge-pathnames "tx/*.txn" path))))))

(test a-commit-whose-file-cannot-be-marked-succeeds
  "The disk is failing; the file is deleted as ever."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (%af-call-swapping 'graph-db::%flag-transaction-file
                         (lambda (old)
                           (declare (ignore old))
                           (lambda (&rest args)
                             (declare (ignore args))
                             (error "no disk")))
                         (lambda () (%af-add "x")))
      (is-true (%af-find "x"))
      (is (null (%rl-files g "txn"))))))

;;; --- A refused commit -----------------------------------------------------

(test a-refused-commit-stays-refused
  "Its log append failed and its file cannot go: the caller was told, and
no open applies it.  Nor does a later transaction get its id."
  (%rl-with-store (path)
    (with-kept-files ()
      (%rl-with-graph (g (apply #'make-graph *ix-graph-name* path
                                :buffer-pool-size 1000 *rl-master*))
        (%sv-commit "one")
        (signals %rl-disk-full
          (%rl-fail-at g 60 (lambda () (%sv-commit "two"))))
        (is (equal (list 1 '(1 nil) 1) (%ra-state g))))
      (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
        (is (equal (list 1 '(1 nil) 1) (%ra-state g)))
        (is (= 2 (length (%rl-files g "txn"))))
        (%sv-commit "three")
        (is (equal (list 2 '(2 nil) 3) (%ra-state g)))))
    (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
      (is (equal (list 2 '(2 nil) 3) (%ra-state g)))
      (is (equal '((1) (3) ()) (%rl-logged-ids g)))
      (is (null (%rl-files g "txn"))))))

(test a-refused-commit-that-cannot-be-marked-is-still-removed
  "The caller gets the append's error, not the mark's."
  (%rl-with-store (path)
    (%rl-with-graph (g (apply #'make-graph *ix-graph-name* path
                              :buffer-pool-size 1000 *rl-master*))
      (%sv-commit "one")
      (signals %rl-disk-full
        (%af-call-swapping
         'graph-db::%flag-transaction-file
         (lambda (old)
           (declare (ignore old))
           (lambda (&rest args)
             (declare (ignore args))
             (error "cannot be marked")))
         (lambda () (%rl-fail-at g 60 (lambda () (%sv-commit "two"))))))
      (is (null (%rl-files g "txn")))
      (is (equal (list 1 '(1 nil) 1) (%ra-state g))))))

(test a-commit-whose-log-file-cannot-be-written-leaves-none
  "A full disk refuses the write: nothing is committed or left behind."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (%af-add "x")
      (signals %rl-disk-full
        (%af-call-swapping
         'graph-db::%posix-write-octets
         (lambda (old)
           (lambda (fd octets)
             (funcall old fd (subseq octets 0 10))
             (error '%rl-disk-full)))
         (lambda () (%af-add "y"))))
      (is (null (%rl-files g "txn")))
      (is (null (%rl-files g "txn-tmp")))
      (is (null (%af-find "y")))
      (%af-add "y")
      (is-true (%af-find "y")))))

(test a-left-file-that-someone-deleted-is-forgotten
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (let ((tm (graph-db::transaction-manager g)))
        (with-kept-files () (%af-add "x"))
        (is (= 1 (length (graph-db::left-files tm))))
        (mapc #'delete-file (%rl-files g "txn"))
        (%af-add "y")
        (is (null (graph-db::left-files tm)))
        (is (null (%rl-files g "txn")))))))

(test a-log-file-cut-before-its-mark-is-not-marked
  (with-temp-directory (dir)
    (let ((file (merge-pathnames "0000000000000001.txn" dir)))
      (dolist (length (list 0 graph-db::+tx-header-flags-offset+))
        (with-open-file (s file :direction :output :if-exists :supersede
                                :element-type '(unsigned-byte 8))
          (dotimes (i length) (write-byte graph-db::+tx-applied+ s)))
        (is-false (graph-db::transaction-file-flagged-p file))))))

(test a-refused-commit-is-not-kept-as-committed
  "Where the files of commits are kept, under the type \"committed\"."
  (%rl-with-store (path)
    (let ((graph-db::*delete-committed-transaction-files* nil))
      (%rl-with-graph (g (apply #'make-graph *ix-graph-name* path
                                :buffer-pool-size 1000 *rl-master*))
        (%sv-commit "one")
        (signals %rl-disk-full
          (%rl-fail-at g 60 (lambda () (%sv-commit "two"))))
        (is (= 1 (length (%rl-files g "committed"))))
        (is (null (%rl-files g "txn")))))))

;;; --- Recovery -------------------------------------------------------------

(test a-file-that-cannot-be-marked-is-not-applied
  "The open is refused before the replay; the next one replays it."
  (%rl-with-store (path)
    (%af-killed-after-one path)
    (let ((applied 0))
      (%af-call-swapping
       'graph-db::apply-transaction
       (lambda (old)
         (lambda (&rest args) (incf applied) (apply old args)))
       (lambda ()
         (signals %rl-disk-full
           (%af-call-swapping
            'graph-db::%posix-reopen
            (lambda (old)
              (declare (ignore old))
              (lambda (&rest args)
                (declare (ignore args))
                (error '%rl-disk-full)))
            (lambda () (close-graph (%af-open path)))))
         (is (zerop applied))
         (%rl-with-graph (g (%af-open path))
           (is (= 1 applied))
           (is (equal "one" (%af-label "x")))
           (is (null (%rl-files g "txn")))))))))

(test a-peers-marked-file-is-passed-over
  "A hub and a device killed with an applied file left: each op is in the
feed once, as it was, and the next has an id of its own."
  (dolist (role '(:hub :device))
    (%rl-with-store (path)
      (with-kept-files ()
        (let ((feed nil))
          (%rl-with-graph (g (%pk-make path role nil))
            (%pk-commit "one")
            (%pk-commit "two")
            (setf feed (%pk-feed g)))
          (%oh-leave-marker path)
          (%rl-with-graph (g (%pk-open path role nil))
            (is (= 2 (length (%rl-files g "txn"))))
            (is (equal '("one" "two") (%pk-codes g)))
            (is (equalp feed (%pk-feed g)))
            (%pk-commit "three")
            (is (equal '(1 2 3) (mapcar #'first (%pk-feed g))))))))))

(test a-masters-marked-file-is-passed-over
  (%rl-with-store (path)
    (with-kept-files ()
      (%rl-with-graph (g (apply #'make-graph *ix-graph-name* path
                                :buffer-pool-size 1000 *rl-master*))
        (%sv-commit "one")
        (%sv-commit "two"))
      (%oh-leave-marker path)
      (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
        (is (equal (list 2 '(2 nil) 2) (%ra-state g)))
        (%sv-commit "three")
        (is (equal '(1 2 3) (apply #'append (%rl-logged-ids g))))))))

(test a-marked-file-is-a-kills-trace-only-with-the-marker
  "An open that follows a kill derives the spatial indexes again; one that
follows a clean close, with a file that could not go, does not."
  (dolist (killed-p '(t nil))
    (%rl-with-store (path)
      (with-kept-files ()
        (%rl-with-graph (g (%af-make path)) (%af-add "x"))
        (when killed-p (%oh-leave-marker path))
        (let ((asked 0))
          (%af-call-swapping
           'graph-db::%graph-may-hold-geometry-p
           (lambda (old) (lambda (g) (incf asked) (funcall old g)))
           (lambda () (%rl-with-graph (g (%af-open path))
                        (is-true (%af-find "x")))))
          (is (= (if killed-p 1 0) asked)))))))

(defun %af-killed-after-one (path)
  "Leave at PATH a store killed after it committed \"one\", with that
commit's file as an older release writes it."
  (%rl-with-graph (g (%af-make path))
    (%af-add "x")
    (%rl-uncleaned (lambda () (%af-relabel "x" "one"))))
  (%oh-leave-marker path))

(test a-replayed-file-that-stays-is-not-replayed-again
  (%rl-with-store (path)
    (%af-killed-after-one path)
    (with-kept-files ()
      (%rl-with-graph (g (%af-open path))
        (is (equal "one" (%af-label "x")))
        (is (= 1 (length (%rl-files g "txn"))))
        (%af-relabel "x" "two")))
    (%rl-with-graph (g (%af-open path))
      (is (equal "two" (%af-label "x")))
      (is (null (%rl-files g "txn"))))))

(test an-open-that-can-neither-mark-nor-delete-a-file-signals
  "Nothing newer is committed, so the next open replays it safely."
  (%rl-with-store (path)
    (%af-killed-after-one path)
    (with-kept-files ()
      (signals error
        (%af-call-swapping 'graph-db::%flag-transaction-file
                           (lambda (old)
                             (declare (ignore old))
                             (lambda (&rest args)
                               (declare (ignore args))
                               (error "no disk")))
                           (lambda () (%af-open path)))))
    (%rl-with-graph (g (%af-open path))
      (is (equal "one" (%af-label "x")))
      (is (null (%rl-files g "txn"))))))

(test a-slave-goes-on-past-a-stuck-file
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (declare (ignore id1))
      (let ((slave nil))
        (with-kept-files ()
          (%sv-with-slave (g stub ended-by)
              (handshake
               (lambda (s)
                 (%sv-wait (lambda () slave))
                 (apply #'%sv-send s (append tx1 tx2))))
            (setf slave g)
            (is-true (%sv-reaches g id2))
            (is (equal (list 3 '(3 nil) id2) (%ra-state g)))
            (is-true (%sv-wait
                      (lambda ()
                        (let ((files (%rl-files g "txn")))
                          (and (= 2 (length files))
                               (null (graph-db::recovery-transaction-files
                                      g))))))
                     "an open would replay ~A"
                     (graph-db::recovery-transaction-files g))
            (is (null (ended-by)))))))))

(test a-slave-asks-again-for-what-it-cannot-mark
  "It applies nothing it could not keep from being applied twice."
  (multiple-value-bind (handshake txs) (%sv-recording '(1))
    (destructuring-bind ((id . tx)) txs
      (let ((refused 0) (applied-then nil))
        (flet ((session (s) (apply #'%sv-send s tx)))
          (%af-call-swapping
           'graph-db::%posix-reopen
           (lambda (old)
             (lambda (&rest args)
               (when (= 1 (incf refused))
                 (setf applied-then
                       (graph-db::load-highest-transaction-id *graph*))
                 (error "held"))
               (apply old args)))
           (lambda ()
             (%sv-with-reconnect-delay (1/10)
               (%sv-with-slave (g stub ended-by)
                   (handshake #'session #'session)
                 (is-true (%sv-reaches g id))
                 (is (eql 0 applied-then))
                 (is (equal '(0 0) (%sv-asked-ids stub)))
                 (is (equal (list 1 '(1 nil) id) (%ra-state g)))
                 (is (null (ended-by))))))))))))

(test a-slave-marks-a-second-copy-before-it-has-its-name
  "GH #504's: killed before it drops that copy, the slave would replay it
at the next open, over what came after."
  (multiple-value-bind (handshake txs) (%sv-recording '(1 2))
    (destructuring-bind ((id1 . tx1) (id2 . tx2)) txs
      (let ((slave nil) (seen '()))
        (%af-call-swapping
         'graph-db::apply-replicated-transaction
         (lambda (old)
           (lambda (transaction graph)
             (push (list (graph-db::transaction-id transaction)
                         (graph-db::transaction-file-flagged-p
                          (graph-db::transaction-pathname transaction)))
                   seen)
             (funcall old transaction graph)))
         (lambda ()
           (%sv-with-slave (g stub ended-by)
               (handshake
                (lambda (s)
                  (%sv-wait (lambda () slave))
                  (apply #'%sv-send s tx1)
                  (%sv-reaches slave id1)
                  (apply #'%sv-send s tx2)
                  (%sv-reaches slave id2)
                  (apply #'%sv-send s tx1)))
             (setf slave g)
             (is-true (%sv-wait (lambda () (= 3 (length seen)))))
             (is (equal (list (list id1 nil) (list id2 nil) (list id1 t))
                        (reverse seen)))
             (is-true (%sv-wait (lambda () (null (%rl-files g "txn")))))
             (is (equal (list 3 '(3 nil) id2) (%ra-state g)))
             (is (null (ended-by))))))))))

(test a-commit-beside-a-memory-checkpoint-is-kept
  "It was written after the image and its file was deleted with the rest."
  (%rl-with-store (path)
    (%rl-with-graph (g (graph-db::make-memory-graph :af-graph path))
      (%af-add "x")
      (let ((late nil))
        (%af-call-swapping
         'graph-db::write-memory-image
         (lambda (old)
           (lambda (graph)
             (funcall old graph)
             (setf late (bt:make-thread
                         (lambda ()
                           (let ((*graph* graph)) (%af-add "late")))))
             ;; Given the time, it commits here unless it has to wait.
             (loop repeat 20 while (bt:thread-alive-p late)
                   do (sleep 1/20))))
         (lambda () (graph-db::checkpoint-memory-graph g)))
        (bt:join-thread late)))
    (%rl-with-graph (g (graph-db::open-memory-graph :af-graph path))
      (is-true (%af-find "x"))
      (is-true (%af-find "late")))))

(test a-memory-checkpoint-passes-a-file-it-cannot-read
  "Neither deleted nor readable, it may be one an open is to replay: the
rest stay, and the checkpoint is done."
  (%rl-with-store (path)
    (%rl-with-graph (g (graph-db::make-memory-graph :af-graph path))
      (%af-add "x")
      (%af-add "y")
      (with-kept-files ()
        (%af-call-swapping
         'graph-db::transaction-file-flagged-p
         (lambda (old)
           (declare (ignore old))
           (lambda (file) (error "~A is held" file)))
         (lambda () (graph-db::checkpoint-memory-graph g))))
      (is (= 2 (length (%rl-files g "txn")))))
    (%rl-with-graph (g (graph-db::open-memory-graph :af-graph path))
      (is-true (%af-find "x"))
      (is-true (%af-find "y")))))

(test a-memory-checkpoint-goes-on-past-a-marked-file
  "No open replays it, so the later ones need not stay for it."
  (%rl-with-store (path)
    (%rl-with-graph (g (graph-db::make-memory-graph :af-graph path))
      (%af-add "x")
      (%af-add "y")
      (let ((first (first (sort (%rl-files g "txn") #'string<
                                :key #'pathname-name))))
        (graph-db::%flag-transaction-file-at first)
        (with-kept-files ((lambda (file)
                            (equal (pathname-name first)
                                   (pathname-name file))))
          (graph-db::checkpoint-memory-graph g))
        (is (equal (list (pathname-name first))
                   (mapcar #'pathname-name (%rl-files g "txn"))))))))

(test a-memory-checkpoint-leaves-no-gap
  "A memory graph's journal is its data: no file says it was applied.  One
that stays keeps every later one, or an open would replay it over the
newer image."
  (%rl-with-store (path)
    (%rl-with-graph (g (graph-db::make-memory-graph :af-graph path))
      (%af-add "x")
      (%af-relabel "x" "one")
      (%af-relabel "x" "two")
      (is (= 3 (length (graph-db::recovery-transaction-files g)))
          "killed here, an open replays all three")
      (let ((first (pathname-name (first (%rl-files g "txn")))))
        (with-kept-files ((lambda (file) (equal first (pathname-name file))))
          (graph-db::checkpoint-memory-graph g)
          (is (= 3 (length (%rl-files g "txn")))))))
    (%rl-with-graph (g (graph-db::open-memory-graph :af-graph path))
      (is (equal "two" (%af-label "x")))
      (graph-db::checkpoint-memory-graph g)
      (is (null (%rl-files g "txn"))))))

#+win32
(test w32-a-replay-waits-for-a-program-that-lets-nobody-write
  "It shares its reads alone.  For a moment, and then for good: nothing is
applied, and the error names the file."
  (%rl-with-store (path)
    (%af-killed-after-one path)
    (let* ((file (first (directory (merge-pathnames "tx/*.txn" path))))
           (handle (%w32-hold file 1)))
      (is (/= -1 handle))
      (handler-case (progn (close-graph (%af-open path))
                           (fail "the open was not refused"))
        (graph-db::win32-error (e)
          (is (= 32 (graph-db::win32-error-code e)))
          (is (search (file-namestring file) (princ-to-string e)))))
      (let ((thread (bt:make-thread
                     (lambda ()
                       (sleep 0.3)
                       (graph-db::%posix-close handle)))))
        (%rl-with-graph (g (%af-open path))
          (is (equal "one" (%af-label "x")))
          (is (null (%rl-files g "txn"))))
        (bt:join-thread thread)))))

#+win32
(test w32-a-memory-close-passes-a-file-held-from-everyone
  (%rl-with-store (path)
    (let ((g (graph-db::make-memory-graph :af-graph path)) (handle nil))
      (let ((*graph* g)) (%af-add "x"))
      (setf handle (%w32-hold (first (%rl-files g "txn")) 0))
      (is (/= -1 handle))
      (unwind-protect (finishes (close-graph g))
        (graph-db::%posix-close handle)))
    (%rl-with-graph (g (graph-db::open-memory-graph :af-graph path))
      (is-true (%af-find "x")))))

#+win32
(test w32-a-held-log-file-costs-no-wait
  "A second for each of these would be twenty."
  (%rl-with-store (path)
    (%rl-with-graph (g (%af-make path))
      (let ((held '()))
        (unwind-protect
             (let ((seconds
                     (%w32-seconds
                      (lambda ()
                        (dotimes (i 20)
                          (setf graph-db::*after-apply-tx-writes-hook*
                                (lambda ()
                                  (push (%w32-hold
                                         (first (last (%rl-files g "txn"))))
                                        held)))
                          (%af-add (format nil "t~D" i)))))))
               (is (< seconds 5) "~A s" seconds)
               (is (notany (lambda (handle) (= -1 handle)) held))
               (is (= 20 (length (%rl-files g "txn")))))
          (mapc #'graph-db::%posix-close held)))
      (%af-add "after")
      (is (null (%rl-files g "txn"))))))

;;; --- A file that is neither marked nor deleted (GH #10029) ----------------

(defun %af-call-with-unmarked-files (unmarked-p thunk)
  "Call THUNK while no log file can be marked when UNMARKED-P says so."
  (%af-call-swapping
   'graph-db::%flag-transaction-file
   (lambda (old)
     (lambda (&rest args)
       (when (funcall unmarked-p) (error "no disk"))
       (apply old args)))
   thunk))

(defmacro with-stuck-files ((mark-p delete-p) &body body)
  "BODY while a log file is marked only where the form MARK-P is true, and
goes only where DELETE-P is."
  `(%af-call-with-unmarked-files
    (lambda () (not ,mark-p))
    (lambda ()
      (with-kept-files ((lambda (file) (declare (ignore file)) (not ,delete-p)))
        ,@body))))

(defun %af-unsettled (thunk)
  "The name of the file for which THUNK's commit is refused, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (older-transaction-unsettled-error (c)
      (and (older-transaction-cause c)
           (search "try again" (princ-to-string c))
           (pathname-name (older-transaction-file c))))))

(defun %af-file-names (g)
  (mapcar #'pathname-name (%rl-files g "txn")))

(test a-newer-commit-waits-for-an-older-file-to-be-settled
  "Mark and delete both fail: the first commit stands, the second is
refused and changes nothing.  Once either works, the next goes on, and a
kill then brings back nothing old."
  (dolist (cure '(:mark :delete))
    (%rl-with-store (path)
      (let ((mark-p t) (delete-p t))
        (with-stuck-files (mark-p delete-p)
          (%rl-with-graph (g (%af-make path))
            (%af-add "x")
            (setf mark-p nil delete-p nil)
            (%af-relabel "x" "one")
            (let ((files (%af-file-names g))
                  (highest (graph-db::load-highest-transaction-id g)))
              (is (= 1 (length files)))
              (dotimes (i 2)
                (is (equal files
                           (list (%af-unsettled
                                  (lambda () (%af-relabel "x" "two")))))))
              (is (equal files (%af-file-names g)))
              (is (equal "one" (%af-label "x")))
              (is (= highest (graph-db::load-highest-transaction-id g)))
              ;; What only reads goes on.
              (is (equal "one" (with-transaction () (%af-label "x")))))
            (ecase cure
              (:mark (setf mark-p t))
              (:delete (setf delete-p t)))
            (%af-relabel "x" "two")
            (is (equal "two" (%af-label "x")))
            ;; Whatever stays at the kill is marked.
            (setf mark-p t delete-p nil)
            (%af-relabel "x" "three"))
          (%oh-leave-marker path)
          (setf delete-p t)
          (%rl-with-graph (g (%af-open path))
            (is (equal "three" (%af-label "x")))
            (is (null (%rl-files g "txn")))))))))

(test a-refused-transactions-file-is-settled-first-too
  "The master's log could not be written, and the refused transaction's
file can be neither marked nor deleted.  No newer commit joins it, so none
is replaced by it when a kill comes."
  (dolist (cure '(:mark :delete))
    (%rl-with-store (path)
      (let ((mark-p t) (delete-p t))
        (with-stuck-files (mark-p delete-p)
          (%rl-with-graph (g (apply #'make-graph *ix-graph-name* path
                                    :buffer-pool-size 1000 *rl-master*))
            (%sv-commit "one")
            (setf mark-p nil delete-p nil)
            (signals %rl-disk-full
              (%rl-fail-at g 60 (lambda () (%sv-commit "two"))))
            (is (equal (%af-file-names g)
                       (list (%af-unsettled
                              (lambda () (%sv-commit "three"))))))
            (is (equal (list 1 '(1 nil) 1) (%ra-state g)))
            (ecase cure
              (:mark (setf mark-p t))
              (:delete (setf delete-p t)))
            (%sv-commit "three")
            (is (equal (list 2 '(2 nil) 3) (%ra-state g)))
            (setf mark-p t delete-p nil))
          (%oh-leave-marker path)
          (setf delete-p t)
          (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
            (is (equal (list 2 '(2 nil) 3) (%ra-state g)))
            (is (equal '((1 3) ()) (%rl-logged-ids g)))))))))

(test an-unsettled-file-does-not-change-what-an-open-finds
  "After a close and after a kill: the open applies the transaction again,
over the values it wrote."
  (dolist (killed-p '(nil t))
    (%rl-with-store (path)
      (let ((stuck-p nil) (before nil))
        (with-stuck-files ((not stuck-p) (not stuck-p))
          (%rl-with-graph (g (%af-make path))
            (dotimes (i 3) (%af-add (format nil "t~D" i) :size i))
            (setf stuck-p t)
            (with-transaction ()
              (let ((new (copy (%af-find "t1"))))
                (setf (slot-value new 'size) 7)
                (save new))
              (mark-deleted (%af-find "t2"))
              (make-af-item :tag "t3" :size 7 :label "new"))
            (setf before (multiple-value-list (%af-state g))))
          (is (= 1 (length (directory (merge-pathnames "tx/*.txn" path)))))
          (when killed-p (%oh-leave-marker path))
          (setf stuck-p nil)
          (%rl-with-graph (g (%af-open path))
            (is (equal before (multiple-value-list (%af-state g))))
            (is-true (second before))
            (is (null (%rl-files g "txn")))))))))

(test a-close-marks-what-a-commit-could-not
  "A refused transaction's file that is still held: the next open does not
apply it."
  (%rl-with-store (path)
    (let ((mark-p t) (delete-p t))
      (with-stuck-files (mark-p delete-p)
        (%rl-with-graph (g (apply #'make-graph *ix-graph-name* path
                                  :buffer-pool-size 1000 *rl-master*))
          (%sv-commit "one")
          (setf mark-p nil delete-p nil)
          (signals %rl-disk-full
            (%rl-fail-at g 60 (lambda () (%sv-commit "two"))))
          (setf mark-p t))
        (%rl-with-graph (g (apply #'%rl-open path *rl-master*))
          (is (equal (list 1 '(1 nil) 1) (%ra-state g))))))))
