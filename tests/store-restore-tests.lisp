;;;; tests/store-restore-tests.lisp -- the restore of a store from its
;;;; checkpoint at an open, and the count of changes without a log
;;;; record (GH #10120; docs/superpowers/specs/
;;;; 2026-12-31-checkpoints-design.md, sections 6, 8 and 16; the plan,
;;;; docs/superpowers/plans/2027-01-01-checkpoints-3-restore-and-count.md).
;;;;
;;;; A test cannot cut the power: it copies a store's directory while
;;;; the store is open, damages the copy's held files, and opens the
;;;; copy under another boot identity.

(in-package #:graph-db/test)

(def-suite store-restore-suite
  :description "What an open restores from a checkpoint, and when."
  :in graph-db-suite)

(in-suite store-restore-suite)

;;; What a checkpoint does not hold (the plan's task 2).

(defparameter *rst-unheld*
  '("conflicts.dat" "rejections.dat" "policy.dat" "migrations.sexp")
  "The files that no restore puts back (the plan's decision 4).")

(defun %rst-hub-reset ()
  (let ((left (graph-db:lookup-graph *pv-graph-name*)))
    (when left
      (ignore-errors
       (graph-db::open-store-gate (graph-db::graph-gate left)))
      (ignore-errors (close-graph left :snapshot-p nil)))))

(defun %rst-hub-keys ()
  (list :peer-role :hub :origin-id *pv-hub-origin* :replication-port 0
        :buffer-pool-size 1000 :durability :relaxed))

(defmacro with-rst-hub ((g root) &body body)
  "BODY with G and *GRAPH* a fresh hub's store on disk at ROOT."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (%rst-hub-reset)
       (let* ((,root (namestring ,dir))
              (,g (apply #'make-graph *pv-graph-name* ,root
                         (%rst-hub-keys))))
         (declare (ignorable ,root))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (%rst-hub-reset)
           (collect-garbage))))))

(defun %rst-conflict (g n)
  (graph-db::with-store-gate (g)
    (graph-db::record-peer-conflict
     g (graph-db::make-peer-conflict
        :node-id (id16 n) :slot :name :bucket :safety
        :kept-value "Confirmed" :loser-value "SAFE"
        :op-id (id16 (+ 100 n))))))

(defun %rst-rejection (g n &optional (lamport n))
  (graph-db::record-peer-rejection
   g (graph-db::make-peer-rejection
      :op-id (id16 n) :origin (id16 1) :lamport lamport
      :device-seq n :condition "C" :message "M")))

(defun %rst-policy (root)
  (graph-db::set-store-recovery-policy root :derivable))

(defun %rst-migration-record (g root &optional (step "a-step"))
  (graph-db::with-store-gate (g)
    (graph-db::write-store-migration-record
     root (list :done (list (list step :fingerprint nil :finished 1
                                       :epoch 1 :counts nil))
                :in-progress nil)
     g)))

(defun %rst-fill-unheld (g root)
  "Write each of *RST-UNHELD* in the hub G at ROOT."
  (%rst-conflict g 7)
  (%rst-rejection g 9)
  (%rst-policy root)
  (%rst-migration-record g root))

(test four-files-are-not-in-a-checkpoint
  (with-rst-hub (g root)
    (with-transaction ()
      (make-pv-doc :title "own" :embedding (pv-vec 0.1 0.2)))
    (%rst-fill-unheld g root)
    (let* ((id (graph-db:checkpoint-graph g))
           (there (%ck-root root id))
           (held (%sfl-relative root (graph-db::%held-files root))))
      (dolist (name *rst-unheld*)
        (is-true (probe-file (concatenate 'string root name))
                 "~A is not in the store" name)
        (is-false (probe-file (concatenate 'string there name))
                  "~A is in the checkpoint" name)
        (is-false (member name held :test #'string=)
                  "~A is among the held files" name))
      ;; What a restore needs of a hub is there.
      (is-true (probe-file (concatenate 'string there "lamport.dat"))))))

(defun %rst-flushed-whole-p (root name thunk)
  "True when THUNK flushed the temporary file of NAME, then ROOT."
  (let ((events '()))
    (with-flushes-recorded (events) (funcall thunk))
    (let* ((in-order (reverse events))
           (tmp (concatenate 'string name ".tmp"))
           (bare (string-right-trim "/" root))
           (file (position-if
                  (lambda (event)
                    (and (eq :file (first event))
                         (search tmp (second event))))
                  in-order))
           (directory (position-if
                       (lambda (event)
                         (and (eq :directory (first event))
                              (string= bare (string-right-trim
                                             "/" (second event)))))
                       in-order :from-end t)))
      (and file directory (< file directory)))))

(test each-is-flushed-at-its-write
  (with-rst-hub (g root)
    (is-true (%rst-flushed-whole-p root "conflicts.dat"
                                   (lambda () (%rst-conflict g 7))))
    (is-true (%rst-flushed-whole-p root "rejections.dat"
                                   (lambda () (%rst-rejection g 9))))
    (is-true (%rst-flushed-whole-p root "policy.dat"
                                   (lambda () (%rst-policy root))))
    (is-true (%rst-flushed-whole-p
              root "migrations.sexp"
              (lambda () (%rst-migration-record g root))))
    ;; Each reads back whole.
    (is (= 1 (length (graph-db::load-peer-conflicts g))))
    (is (= 1 (length (graph-db::load-peer-rejections g))))
    (is (eq :derivable (graph-db::store-recovery-policy root)))
    (is (equal "a-step"
               (first (first (getf (graph-db::read-store-migration-record
                                    root)
                                   :done)))))))

(test the-migration-record-follows-the-log
  ;; At :RELAXED a commit returns before its flush: a record that says
  ;; a step is done must not be on the disk before the step's commits.
  (with-rst-hub (g root)
    (with-transaction ()
      (make-pv-doc :title "a step's work" :embedding (pv-vec 0.1 0.2)))
    (let ((log (graph-db::commit-log g))
          (behind :never-asked))
      (%sfl-call-with-flushes
       (lambda (kind path)
         (when (and (eq kind :file)
                    (search "migrations.sexp.tmp" (namestring path)))
           (setf behind (- (graph-db::commit-log-appended log)
                           (graph-db::commit-log-flushed log)))))
       (lambda () (%rst-migration-record g root)))
      (is (eql 0 behind)
          "the log was ~A octets behind at the record's flush" behind))))

;;; The count of changes without a log record (the plan's task 3).

(defun %rst-counts (root)
  "(TX HELD): the count in ROOT's tx/ and the one among its held files."
  (list (graph-db::unlogged-count root)
        (graph-db::unlogged-count root :held t)))

(defun %rst-root (g)
  (namestring (graph-db::location g)))

(test count-starts-at-nothing
  (with-ck-graph (g root)
    (is (equal '(0 0) (%rst-counts root)))
    (%ck-commit "a" 1)
    (graph-db:checkpoint-graph g)
    (is (equal '(0 0) (%rst-counts root)))
    (is-false (probe-file (concatenate 'string root "tx/unlogged")))))

(test an-unlogged-change-raises-both-and-ends-with-a-checkpoint
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((before (graph-db:checkpoint-graph g))
          (events '()) (seen nil))
      (with-flushes-recorded (events)
        (graph-db::with-unlogged-change (g)
          ;; tx/'s is raised, and on the disk, before the change begins.
          (setf seen (list (%rst-counts root)
                           (and (find-if (lambda (event)
                                           (search "tx/unlogged"
                                                   (second event)))
                                         events)
                                t)))
          (%ck-commit "b" 2)))
      (is (equal '((1 0) t) seen))
      (is (equal '(1 1) (%rst-counts root)))
      ;; It returned after a checkpoint that holds the new count.
      (let ((id (graph-db:graph-checkpoint-id g)))
        (is (> id before))
        (is (equal (list (%ck-name id)) (%ck-names root)))
        (is (= 1 (graph-db::unlogged-count (%ck-root root id)
                                           :held t)))))))

(test a-change-that-fails-leaves-the-counts-equal
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((id (graph-db:checkpoint-graph g)))
      (signals simple-error
        (graph-db::with-unlogged-change (g) (error "no")))
      (is (equal '(1 1) (%rst-counts root)))
      ;; And takes no checkpoint: the one that stands is behind it,
      ;; and the next holds what it left.
      (is (equal (list (%ck-name id)) (%ck-names root)))
      (is (= 0 (graph-db::unlogged-count (%ck-root root id) :held t)))
      (is (equal (list nil :unlogged-change id) (%rst-usable root))))))

(test a-store-without-a-checkpoint-counts-nothing
  ;; It has none to be ahead of: its first checkpoint will hold the
  ;; change.  A recovery that replays a dump into a new store takes no
  ;; copy of it, and needs no room for one.
  (with-sg-graph (g :reopen t)
    (let ((root (%rst-root g)))
      (let ((doc (with-transaction ()
                   (make-sg-doc :title "d"
                                :embedding (%sg-embedding 1.0)))))
        (with-transaction () (graph-db:mark-deleted doc)))
      (is-true (graph-db::reset-vector-segment g 'sg-doc 'embedding))
      (graph-db:delete-view g 'sg-thing 'sg-by-label)
      (with-temp-directory (empty)
        (graph-db:replay g (namestring empty) :graph-db/test
                         :check-integrity-p nil))
      (is (equal '(0 0) (%rst-counts root)))
      (is (null (%ck-names root)))
      (is (null (graph-db:graph-checkpoint-id g)))
      ;; Nor from inside a write of it.
      (let ((ran nil))
        (graph-db::with-store-gate (g)
          (graph-db::with-unlogged-change (g) (setf ran t)))
        (is-true ran)))))

(test a-counted-change-inside-a-write-counts-and-takes-no-checkpoint
  "No checkpoint can end it there: the one that is there is behind the
count until another is taken (a view's function may drop a view,
COMMIT-PLAN-SUITE)."
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((id (graph-db:checkpoint-graph g))
          (ran nil))
      (graph-db::with-store-gate (g)
        (graph-db::with-unlogged-change (g) (setf ran t)))
      (is-true ran)
      (is (equal '(1 1) (%rst-counts root)))
      (is (eql id (graph-db:graph-checkpoint-id g)))
      (is (equal '(nil :unlogged-change)
                 (subseq (multiple-value-list
                          (graph-db::usable-checkpoint root))
                         0 2)))
      ;; The next checkpoint holds the change.
      (%ck-commit "b" 2)
      (graph-db:checkpoint-graph g)
      (is (integerp (graph-db::usable-checkpoint root))))))

(test each-counted-change-counts
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory :reopen t)
      (let ((root (%rst-root g)))
        (flet ((tx () (first (%rst-counts root))))
          ;; What the open does again does not count.
          (let ((doc (with-transaction ()
                       (make-sg-doc :title "d"
                                    :embedding (%sg-embedding 1.0)))))
            (with-transaction () (make-sg-thing :label "a"))
            (with-transaction () (graph-db:mark-deleted doc)))
          (unless memory (graph-db::gc-heap g))
          (graph-db::set-store-recovery-policy root :derivable)
          ;; A checkpoint stands: from here such a change counts.
          (graph-db:checkpoint-graph g)
          (is (= 0 (tx)))
          ;; Nor a reset with no segment to drop.
          (is-true (graph-db::reset-vector-segment g 'sg-doc 'embedding))
          (is (= 1 (tx)))
          (is-false (graph-db::reset-vector-segment g 'sg-doc
                                                    'embedding))
          (is (= 1 (tx)))
          (graph-db:delete-view g 'sg-thing 'sg-by-label)
          (is (= 2 (tx)))
          (let ((n 2))
            (unless memory
              (with-temp-directory (empty)
                (graph-db:replay g (namestring empty) :graph-db/test
                                 :check-integrity-p nil))
              (setf n 3))
            (is (equal (list n n) (%rst-counts root)))
            ;; Each ended with a checkpoint: the last holds the count.
            (let ((id (graph-db:graph-checkpoint-id g)))
              (is-true id)
              (is (= n (graph-db::unlogged-count (%ck-root root id)
                                                 :held t))))))))))

(test a-store-that-is-not-open-counts-nothing
  ;; A replay at a make runs before the store can take a checkpoint,
  ;; and has none to be behind.
  (with-ck-graph (g root)
    (let ((ran nil))
      (setf (graph-db::graph-open-p g) nil)
      (unwind-protect
           (graph-db::with-unlogged-change (g) (setf ran t))
        (setf (graph-db::graph-open-p g) t))
      (is-true ran)
      (is (equal '(0 0) (%rst-counts root)))
      (is (null (%ck-names root))))))

(test an-open-after-a-kill-settles-the-count
  ;; A kill between the two raises leaves tx/'s ahead: every later
  ;; checkpoint would hold the lower one.
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (graph-db::%write-unlogged root nil 3)
    (is (equal '(3 0) (%rst-counts root)))
    (with-temp-directory (dir)
      (let ((copy (namestring dir)))
        (graph-db::%copy-directory-tree root dir)
        (let ((*graph* (%ck-open copy)))
          (unwind-protect
               (progn
                 (is (equal '(3 3) (%rst-counts copy)))
                 (is (equal '(("a" . 1)) (%ck-things *graph*))))
            ;; Before its folder goes (CI run 114).
            (%ck-reset)))))))

(test gate-holds-a-counted-change
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
      (with-transaction () (make-sg-thing :label "a"))
      (graph-db:checkpoint-graph g)
      (is-true (%sg-held-p
                g (lambda ()
                    (graph-db::with-unlogged-change (g) nil))))
      (is (equal '(1 1) (%rst-counts (%rst-root g)))))))

;;; What an open finds, and the check of a checkpoint (the plan's
;;; task 4).

(defun %rst-finding (root &optional (boot "boot-a"))
  "What an open of ROOT finds on a machine in the boot BOOT."
  (with-cj-boot (boot)
    (multiple-value-list (graph-db::store-open-finding root))))

(defun %rst-tx (root)
  (merge-pathnames "tx/" root))

(test each-finding-is-told
  (with-cj-boot ("boot-a")
    (with-ck-graph (g root)
      (%ck-commit "a" 1)
      (is (equal '(:killed nil) (%rst-finding root)))
      (is (equal '(:power-loss nil) (%rst-finding root "boot-b")))
      ;; No identity to compare: as a power loss.
      (is (equal '(:power-loss nil) (%rst-finding root nil)))
      (close-graph g :snapshot-p nil)
      (is (equal '(:clean nil) (%rst-finding root)))
      (is (equal '(:clean nil) (%rst-finding root "boot-b")))
      ;; A log in doubt, in the boot its flush failed in and after.
      (graph-db::%write-note (%rst-tx root))
      (is (equal '(:log-in-doubt-now nil) (%rst-finding root)))
      (is (equal '(:log-in-doubt nil) (%rst-finding root "boot-b")))
      ;; A restore that was cut comes before the rest.
      (graph-db::%write-restoring-note root 42)
      (is (equal '(:restoring 42) (%rst-finding root)))
      (is (equal '(:restoring 42) (%rst-finding root "boot-b"))))))

(test the-logs-note-knows-its-boot
  (with-temp-directory (dir)
    (let ((root (namestring dir))
          (tx (merge-pathnames "tx/" dir)))
      (flet ((kind (boot)
               (with-cj-boot (boot) (graph-db::%log-note-kind root))))
        (ensure-directories-exist tx)
        (is (null (kind "boot-a")))
        (with-cj-boot ("boot-a") (graph-db::%write-note tx))
        (is (eq :now (kind "boot-a")))
        (is (eq :before (kind "boot-b")))
        ;; An older engine's note is empty, and a machine may have no
        ;; identity: neither is known to be of an earlier boot.
        (is (eq :now (kind nil)))
        (with-open-file (out (merge-pathnames "log-in-doubt" tx)
                             :direction :output :if-exists :supersede)
          out)
        (is (eq :now (kind "boot-b")))
        (with-cj-boot (nil) (graph-db::%write-note tx))
        (is (eq :now (kind "boot-b")))))))

(defun %rst-log-print (root)
  "What the files of ROOT's tx/ hold."
  (graph-db::%held-fingerprint (%rst-tx root)))

(test log-start-is-read-without-opening
  (with-temp-directory (dir)
    (is (null (graph-db::log-starts-above-at dir)))
    (is (null (graph-db::log-starts-above-at
               (merge-pathnames "tx/" dir)))))
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-ck-graph (g root :log-keep-size 0)
      (flet ((agree ()
               (let ((before (%rst-log-print root))
                     (read (graph-db::log-starts-above-at
                            (%rst-tx root))))
                 (is (eql (graph-db::commit-log-starts-above
                           (graph-db::commit-log g))
                          read))
                 (is (equal before (%rst-log-print root)))
                 read)))
        ;; One segment with no record, one with some, several.
        (agree)
        (%ck-commit "a" 1)
        (agree)
        ;; A checkpoint keeps the log above it.  The retirement it asks
        ;; for is made here, not by the log's thread meanwhile.
        (graph-db:checkpoint-graph g)
        (graph-db::retire-log g)
        (dotimes (i 200) (%ck-commit (format nil "b~D" i) i))
        (is (< 3 (length (graph-db::%segment-files (%rst-tx root)))))
        (let ((first (agree)))
          ;; After a retirement it starts higher.
          (graph-db:checkpoint-graph g)
          (graph-db::retire-log g)
          (is (< first (agree))))))))

(defun %rst-store-with-a-checkpoint (g &key (before 5) (after 5))
  "BEFORE commits to G, a checkpoint, AFTER more.  => its id."
  (dotimes (i before) (%ck-commit (format nil "b~D" i) i))
  (prog1 (graph-db:checkpoint-graph g)
    (dotimes (i after) (%ck-commit (format nil "a~D" i) i))))

(defun %rst-usable (root)
  (multiple-value-list (graph-db::usable-checkpoint root)))

(test a-whole-checkpoint-is-usable
  (with-ck-graph (g root)
    (is (equal '(nil :none) (%rst-usable root)))
    (let ((id (%rst-store-with-a-checkpoint g)))
      (is (equal (list id) (%rst-usable root))))))

(defmacro with-rst-copy ((copy root) &body body)
  "BODY with COPY the namestring of a copy of the directory ROOT as it
is now: what a kill, or a power loss, would leave.  A store that BODY
leaves open in the copy is closed before the copy goes."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (graph-db::%copy-directory-tree ,root ,dir)
       (let ((,copy (namestring ,dir)))
         (unwind-protect (progn ,@body)
           (%ck-close-under ,dir))))))

(test a-damaged-checkpoint-is-not-used
  (with-ck-graph (g root)
    (let ((id (%rst-store-with-a-checkpoint g)))
      (flet ((damaged (damage)
               (with-rst-copy (copy root)
                 (funcall damage (%ck-root copy id))
                 (%rst-usable copy))))
        (is (equal '(nil :damaged)
                   (damaged (lambda (there)
                              (delete-file
                               (concatenate 'string there
                                            "vertex/table.dat"))))))
        (is (equal '(nil :damaged)
                   (damaged (lambda (there)
                              (delete-file
                               (concatenate 'string there
                                            "schema.dat"))))))
        (is (equal '(nil :damaged)
                   (damaged (lambda (there)
                              (graph-db::%write-mark-file
                               (concatenate 'string there
                                            "transaction-id.dat")
                               (1+ id))))))
        (is (equal '(nil :damaged)
                   (damaged (lambda (there)
                              (with-open-file
                                  (out (concatenate 'string there
                                                    "transaction-id.dat")
                                       :direction :output
                                       :if-exists :supersede)
                                out)))))
        ;; A file that is there and cannot be opened.
        (let ((answer
                (damaged
                 (lambda (there)
                   (let ((heap (concatenate 'string there "heap.dat")))
                     (delete-file heap)
                     (graph-db-test-scratch:make-symlink
                      "/no/such/file" heap))))))
          (is (equal '(nil :damaged) answer)))
        ;; Untouched, it is usable.
        (is (equal (list id) (damaged #'identity)))))))

(test a-log-that-starts-above-the-checkpoint-is-not-used
  ;; An engine before checkpoints let the log go below the store's
  ;; mark, whatever checkpoint stood.
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-ck-graph (g root)
      (let ((id (%rst-store-with-a-checkpoint g :after 200)))
        (with-rst-copy (copy root)
          (let ((segments (graph-db::%segment-files (%rst-tx copy))))
            (is (< 3 (length segments)))
            (is (equal (list id) (%rst-usable copy)))
            ;; The oldest two go, as that engine's retirement did it.
            (delete-file (cdr (first segments)))
            (delete-file (cdr (second segments)))
            (is (< id (graph-db::log-starts-above-at (%rst-tx copy))))
            (is (equal '(nil :log-starts-above) (%rst-usable copy)))
            ;; And a store without a log was never one of this engine's.
            (dolist (segment (cddr segments))
              (delete-file (cdr segment)))
            (is (equal '(nil :log-starts-above)
                       (%rst-usable copy)))))))))

(test an-unlogged-change-since-the-checkpoint-is-seen
  (with-ck-graph (g root)
    (let ((id (%rst-store-with-a-checkpoint g)))
      (with-rst-copy (copy root)
        ;; As a kill leaves it after the first raise.
        (graph-db::%write-unlogged copy nil 1)
        (is (equal (list nil :unlogged-change id) (%rst-usable copy)))))))

(test a-checkpoint-set-aside-is-found
  ;; A replacement of the same id that was cut between its renames.
  (with-ck-graph (g root)
    (let ((id (%rst-store-with-a-checkpoint g)))
      (with-rst-copy (copy root)
        (rename-file (string-right-trim "/" (%ck-root copy id))
                     (format nil "~A.old" (%ck-name id)))
        (is (equal (list (format nil "~A.old" (%ck-name id)))
                   (%ck-names copy)))
        (is (equal (list id) (%rst-usable copy)))))))

(test a-make-refuses-a-half-restored-directory
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (graph-db::%write-restoring-note root 7)
      (%ck-reset)
      (signals graph-db:store-already-exists-error
        (make-graph :ck-graph root :buffer-pool-size 1000))
      (is-true (probe-file (merge-pathnames "checkpoints/restoring"
                                            dir))))))

(test the-refusals-say-what-to-do
  (flet ((says (condition &rest words)
           (let ((text (princ-to-string condition)))
             (every (lambda (word) (search word text)) words))))
    (is-true (says (make-condition 'graph-db:no-whole-checkpoint-error
                                   :location "/a/" :found :power-loss
                                   :why :none)
                   "/a/" "no checkpoint" "TRUST-FILES" "backup"))
    (is-true (says (make-condition 'graph-db:no-whole-checkpoint-error
                                   :location "/a/" :found :power-loss
                                   :why :log-starts-above)
                   "log" "does not reach"))
    (is-true (says (make-condition 'graph-db:unlogged-change-error
                                   :location "/a/" :checkpoint 1
                                   :now 2)
                   "/a/" "RESTORE-ANYWAY"))
    (is-true (says (make-condition 'graph-db:store-restored-warning
                                   :location "/a/" :checkpoint 255
                                   :replayed 50)
                   "/a/" "50"))
    ;; Neither tells the operator to delete the marker.
    (dolist (found '(:restoring :power-loss))
      (let ((text (princ-to-string
                   (make-condition
                    'graph-db:store-not-closed-cleanly-error
                    :location "/a/" :found found))))
        (is-true (search ":IF-NOT-CLOSED :RECOVER" text))
        (is-false (search "delete" text))))))

;;; The restore of a store on disk (the plan's task 5).  A store is made
;;; in the boot "boot-a"; a copy of its directory, damaged, is opened
;;; in "boot-b": what a power loss leaves, as far as a test can make it.

(defun %rst-open (root &rest keys)
  "Open the store at ROOT with :RECOVER.  => the graph, and the
warnings it signalled."
  (%ck-reset)
  (let ((warnings '()))
    (values
     (handler-bind ((warning (lambda (w)
                               (push w warnings)
                               (muffle-warning w))))
       (apply #'open-graph :ck-graph root :buffer-pool-size 1000
              :durability :relaxed :if-not-closed :recover keys))
     (reverse warnings))))

(defun %rst-restored (warnings)
  "(ID REPLAYED) of the STORE-RESTORED-WARNING among WARNINGS, or NIL."
  (let ((w (find-if (lambda (w) (typep w 'graph-db:store-restored-warning))
                    warnings)))
    (and w (list (graph-db:store-restored-checkpoint w)
                 (graph-db:store-restored-replayed w)))))

(defun %rst-zero (file from count)
  "Write COUNT zero octets into FILE from the octet FROM."
  (with-open-file (out file :direction :output :if-exists :overwrite
                            :element-type '(unsigned-byte 8))
    (file-position out from)
    (write-sequence (make-array count :element-type '(unsigned-byte 8)
                                      :initial-element 0)
                    out)))

(defun %rst-cut (file)
  "Leave FILE with no octet."
  (with-open-file (out file :direction :output :if-exists :supersede)
    out))

(defun %rst-tear (copy)
  "Damage the held files of COPY as a power loss could."
  (%rst-zero (concatenate 'string copy "heap.dat") 0 (* 1024 1024))
  (%rst-cut (concatenate 'string copy "vertex/table.dat"))
  (%rst-cut (concatenate 'string copy "schema.dat")))

(defstruct (%rst-work (:conc-name %rw-))
  "What a test committed: IDS by label, and EXPECTED, (LABEL . N)."
  (ids (make-hash-table :test 'equal)) (expected '()))

(defun %rst-put (work label n)
  (setf (gethash label (%rw-ids work)) (%ck-commit label n))
  (push (cons label n) (%rw-expected work)))

(defun %rst-change (work label n)
  (let ((id (gethash label (%rw-ids work))))
    (with-transaction ()
      (let ((thing (copy (lookup-vertex id))))
        (setf (slot-value thing 'n) n)
        (save thing))))
  (setf (cdr (assoc label (%rw-expected work) :test #'string=)) n))

(defun %rst-drop (work label)
  (let ((id (gethash label (%rw-ids work))))
    (with-transaction () (graph-db:mark-deleted (lookup-vertex id))))
  (setf (%rw-expected work)
        (remove label (%rw-expected work) :key #'car :test #'string=)))

(defun %rst-held (work)
  (sort (copy-alist (%rw-expected work)) #'string< :key #'car))

(defun %rst-fill (g work &key (before 40) (after 12))
  "BEFORE commits to G, a checkpoint, then AFTER new things, a change
and a delete of older ones.  => the checkpoint's id, and how many
records are above it."
  (dotimes (i before) (%rst-put work (format nil "t~3,'0D" i) i))
  (let ((id (graph-db:checkpoint-graph g)))
    (dotimes (i after) (%rst-put work (format nil "u~3,'0D" i) i))
    (%rst-change work "t003" 1003)
    (%rst-drop work "t005")
    (values id (+ after 2))))

(defvar *rst-left* nil
  "(TAKEN-P . DIRECTORY): where WITH-RST-POWER-LOSS keeps the store's
directory as it was when the power went.")

(defun %rst-left (root)
  "A copy of ROOT as it was at the first call in this test, while the
store was open: a later call finds the store closed by the open of an
earlier copy, under the same name."
  (unless (car *rst-left*)
    (graph-db::%copy-directory-tree root (cdr *rst-left*))
    (setf (car *rst-left*) t))
  (namestring (cdr *rst-left*)))

(defmacro with-rst-power-loss ((copy root &key damage) &body body)
  "BODY in another boot of the machine, with COPY a copy of ROOT as it
was when the power went (%RST-LEFT), DAMAGE, a function of the copy,
applied to it."
  `(with-rst-copy (,copy (%rst-left ,root))
     (funcall (or ,damage #'identity) ,copy)
     (with-cj-boot ("boot-b") ,@body)))

(defmacro with-rst-store ((g root work &rest keys) &body body)
  "BODY with G a fresh store at ROOT made in the boot boot-a, and WORK
a %RST-WORK for what is committed to it."
  (let ((left (gensym "LEFT")))
    `(with-cj-boot ("boot-a")
       (with-temp-directory (,left)
         (let ((*rst-left* (cons nil ,left)))
           (with-ck-graph (,g ,root ,@keys)
             (let ((,work (make-%rst-work)))
               ,@body)))))))

(test a-power-loss-is-restored-from
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (dolist (damage (list #'%rst-tear
                            ;; A file gone, and one put back as it was
                            ;; before the checkpoint would be torn too.
                            (lambda (copy)
                              (delete-file
                               (concatenate 'string copy "indexes.dat")))
                            ;; Files that happen to be whole: the open
                            ;; cannot know, and restores all the same.
                            #'identity))
        (with-rst-power-loss (copy root :damage damage)
          (multiple-value-bind (opened warnings) (%rst-open copy)
            (is (equal (list id above) (%rst-restored warnings)))
            (is (equal (%rst-held work) (%ck-things opened)))
            ;; It commits, and closes as any store.
            (let ((*graph* opened)) (%ck-commit "zz" 1))
            (close-graph opened :snapshot-p nil)
            (is (eq :clean (graph-db:store-stop-kind copy)))))))))

(test a-log-in-doubt-is-restored-after-a-restart
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (with-rst-copy (copy root)
        ;; The note, in the boot the flush failed in.
        (graph-db::%write-note (%rst-tx copy))
        ;; There the open refuses, as before.
        (signals graph-db:log-behind-data-error (%rst-open copy))
        (is-true (probe-file (merge-pathnames "log-in-doubt"
                                              (%rst-tx copy))))
        (with-cj-boot ("boot-b")
          (multiple-value-bind (opened warnings) (%rst-open copy)
            (is (equal (list id above) (%rst-restored warnings)))
            (is (equal (%rst-held work) (%ck-things opened)))
            (is-false (probe-file (merge-pathnames "log-in-doubt"
                                                   (%rst-tx copy))))))))))

(defun %rst-cut-restore (copy step keep)
  "Open COPY, cutting its restore after STEP with the directory copied
to KEEP first: what a power loss there leaves.  => true when cut."
  (let ((cut nil))
    (catch 'rst-cut
      (let ((graph-db::*restore-cut*
              (lambda (at)
                (when (eql at step)
                  (graph-db::%copy-directory-tree copy keep)
                  (setf cut t)
                  (throw 'rst-cut nil)))))
        (%rst-open copy)))
    (%ck-reset)
    cut))

(test restore-cut-at-each-step
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (dolist (step '(1 2 3 4))
        (with-rst-power-loss (copy root :damage #'%rst-tear)
          (with-temp-directory (keep)
            (is-true (%rst-cut-restore copy step keep))
            ;; What the power loss left, and what a kill left.
            (dolist (left (list (namestring keep) copy))
              (multiple-value-bind (opened warnings) (%rst-open left)
                (is (equal (%rst-held work) (%ck-things opened))
                    "after a cut at step ~D" step)
                ;; Through step 3 the note says to restore again.
                (when (< step 4)
                  (is (equal (list id above)
                             (%rst-restored warnings))))
                (close-graph opened :snapshot-p nil)
                (is-false (probe-file
                           (merge-pathnames "checkpoints/restoring"
                                            left)))))))))))

(test a-restore-that-was-cut-asks-for-recover
  (with-rst-store (g root work)
    (%rst-fill g work)
    (with-rst-power-loss (copy root :damage #'%rst-tear)
      (with-temp-directory (keep)
        (is-true (%rst-cut-restore copy 2 keep))
        (%ck-reset)
        (let ((c (handler-case
                     (open-graph :ck-graph copy :buffer-pool-size 1000)
                   (graph-db:store-not-closed-cleanly-error (c) c))))
          (is (typep c 'graph-db:store-not-closed-cleanly-error))
          (is (eq :restoring (graph-db:store-not-closed-found c))))))))

(test restore-again-after-more-commits
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (with-rst-power-loss (copy root :damage #'%rst-tear)
        (let ((opened (%rst-open copy)))
          ;; More commits on the restored store, and no new checkpoint.
          (let ((*graph* opened))
            (dotimes (i 7) (%rst-put work (format nil "v~3,'0D" i) i)))
          (is (equal id (graph-db:graph-checkpoint-id opened)))
          (with-rst-copy (again copy)
            (%rst-tear again)
            (with-cj-boot ("boot-c")
              (multiple-value-bind (second warnings) (%rst-open again)
                (is (equal (list id (+ above 7))
                           (%rst-restored warnings)))
                (is (equal (%rst-held work) (%ck-things second)))))))))))

(test a-restored-store-draws-ids-above-its-log
  (with-rst-store (g root work)
    (%rst-fill g work)
    (let ((highest (graph-db::commit-log-highest-id
                    (graph-db::commit-log g))))
      (with-rst-power-loss (copy root :damage #'%rst-tear)
        (let* ((opened (%rst-open copy))
               (*graph* opened)
               (tx (with-transaction ()
                     (make-ck-thing :label "new" :n 1)
                     graph-db::*transaction*)))
          (is (< highest (graph-db::transaction-id tx))))))))

(test a-restore-leaves-the-log-and-the-rest
  (with-rst-store (g root work)
    (let ((id (%rst-fill g work)))
      (graph-db::set-store-recovery-policy root :derivable)
      (with-rst-power-loss
          (copy root
           :damage (lambda (copy)
                     (%rst-tear copy)
                     ;; Files the checkpoint lacks: a sidecar written
                     ;; since would name places in files that are gone.
                     (%sfl-touch copy "stale-roots.dat")
                     (%sfl-touch copy "vertex/stale.dat")))
        (let ((log (%rst-log-print copy))
              (checkpoint (%ck-print (%ck-root copy id)))
              (policy (graph-db::%fingerprint-file
                       (concatenate 'string copy "policy.dat"))))
          ;; Cut at its last step: the open after would write the log.
          (with-temp-directory (keep)
            (is-true (%rst-cut-restore copy 4 keep))
            (is (equal log (%rst-log-print copy)))
            (is (equal checkpoint (%ck-print (%ck-root copy id))))
            (is (equal policy
                       (graph-db::%fingerprint-file
                        (concatenate 'string copy "policy.dat"))))
            ;; What it put in place is the checkpoint's.
            (is (equal checkpoint (%ck-print copy)))
            (is (= id (%ck-mark-of copy)))))))))

(test a-restore-without-room-touches-nothing
  (with-rst-store (g root work)
    (%rst-fill g work)
    ;; The torn files give back less than the checkpoint needs.
    (with-rst-power-loss
        (copy root
         :damage (lambda (copy)
                   (%rst-cut (concatenate 'string copy "heap.dat"))
                   (%rst-cut (concatenate 'string copy "indexes.dat"))
                   (%rst-cut (concatenate 'string copy
                                          "vertex/table.dat"))))
      (let ((before (%ck-print copy)))
        (signals graph-db:disk-room-low-error
          (%ck-call-with-room 1 (lambda () (%rst-open copy))))
        (is (equal before (%ck-print copy)))
        (is-false (probe-file (merge-pathnames "checkpoints/restoring"
                                               copy)))))))

(test without-recover-nothing-is-restored
  (with-rst-store (g root work)
    (%rst-fill g work)
    (with-rst-power-loss (copy root :damage #'%rst-tear)
      (let ((before (%ck-print copy)))
        (%ck-reset)
        (signals graph-db:store-not-closed-cleanly-error
          (open-graph :ck-graph copy :buffer-pool-size 1000))
        (is (equal before (%ck-print copy)))))))

(test a-killed-store-is-not-restored
  (with-rst-store (g root work)
    (let ((id (%rst-fill g work)))
      (with-rst-copy (copy root)
        ;; This boot's marker: the files are what the process wrote.
        (let ((checkpoint (%ck-print (%ck-root copy id))))
          (multiple-value-bind (opened warnings) (%rst-open copy)
            (is (null (%rst-restored warnings)))
            (is (equal (%rst-held work) (%ck-things opened)))
            (is (equal checkpoint (%ck-print (%ck-root copy id))))))))))

(test without-a-checkpoint-the-open-goes-on-as-today
  (with-rst-store (g root work)
    (dotimes (i 5) (%rst-put work (format nil "t~3,'0D" i) i))
    (with-rst-power-loss (copy root)
      (multiple-value-bind (opened warnings) (%rst-open copy)
        (is (null (%rst-restored warnings)))
        (is-true (find-if (lambda (w)
                            (typep w 'graph-db:files-not-trusted-warning))
                          warnings))
        (is (equal (%rst-held work) (%ck-things opened)))))
    ;; With the switch on it refuses, and touches nothing.
    (with-rst-power-loss (copy root)
      (let ((graph-db:*refuse-untrusted-files* t)
            (before (%ck-print copy)))
        (let ((c (handler-case (progn (%rst-open copy) nil)
                   (graph-db:no-whole-checkpoint-error (c) c))))
          (is-true c)
          (is (eq :none (graph-db:no-whole-checkpoint-why c))))
        (is (equal before (%ck-print copy)))
        ;; And goes on when told to trust the files.
        (let ((opened (handler-bind
                          ((graph-db:no-whole-checkpoint-error
                             (lambda (c)
                               (declare (ignore c))
                               (invoke-restart 'graph-db:trust-files))))
                        (%rst-open copy))))
          (is (equal (%rst-held work) (%ck-things opened))))))))

(test an-unlogged-change-refuses-the-restore
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (flet ((lost (copy)
               (%rst-tear copy)
               ;; As a kill leaves it after the first raise.
               (graph-db::%write-unlogged copy nil 1)))
        (with-rst-power-loss (copy root :damage #'lost)
          (let ((before (%ck-print copy)))
            (signals graph-db:unlogged-change-error (%rst-open copy))
            (is (equal before (%ck-print copy)))))
        (with-rst-power-loss (copy root :damage #'lost)
          (multiple-value-bind (opened warnings)
              (handler-bind
                  ((graph-db:unlogged-change-error
                     (lambda (c)
                       (declare (ignore c))
                       (invoke-restart 'graph-db:restore-anyway))))
                (%rst-open copy))
            (is (equal (list id above) (%rst-restored warnings)))
            (is (equal (%rst-held work) (%ck-things opened)))
            ;; The change is undone with the files it was made in.
            (is (equal '(0 0) (%rst-counts copy)))))))))

(test a-restored-stores-counts-are-a-scans
  (dolist (boot '("boot-b" nil))
    (with-cj-boot ("boot-a")
      (with-sg-graph (g :reopen t)
        (let ((*graph* g)
              (root (%rst-root g)))
          (declare (ignorable root))
          (with-transaction () (make-sg-thing :label "before"))
          (let ((id (graph-db:checkpoint-graph g)))
            (dotimes (i 9)
              (with-transaction ()
                (make-sg-thing :label (format nil "after~D" i))))
            (with-rst-copy (copy root)
              (%rst-zero (concatenate 'string copy "indexes.dat")
                         4096 65536)
              (close-graph g :snapshot-p nil)
              (with-cj-boot (boot)
                (let* ((warnings '())
                       (opened
                         (handler-bind
                             ((warning (lambda (w)
                                         (push w warnings)
                                         (muffle-warning w))))
                           (open-graph *sg-graph-name* copy
                                       :buffer-pool-size 1000
                                       :if-not-closed :recover))))
                  (unwind-protect
                       (let ((*graph* opened))
                         (is (equal id (first (%rst-restored
                                               warnings))))
                         (is (= 10 (length
                                    (map-vertices
                                     #'identity opened :collect-p t
                                     :vertex-type 'sg-thing))))
                         ;; The declared view answers as the scan.
                         (is (= 10 (length
                                    (graph-db:map-view
                                     (lambda (key id value)
                                       (declare (ignore id value))
                                       key)
                                     'sg-thing 'sg-by-label
                                     :collect-p t)))))
                    (ignore-errors
                     (close-graph opened :snapshot-p nil))))))))))))

(test a-migrating-open-does-not-restore-by-itself
  ;; OPEN-GRAPH recovers by itself over a migration that was under way;
  ;; a restore needs the caller's own word.
  (with-rst-store (g root work)
    (%rst-fill g work)
    (with-rst-power-loss (copy root)
      (graph-db::write-store-migration-record
       copy (list :done nil
                  :in-progress (list :step "a-step" :backup nil)))
      (%ck-reset)
      (let ((restored nil) (warned nil))
        (handler-bind ((graph-db:store-restored-warning
                         (lambda (w)
                           (declare (ignore w))
                           (setf restored t)))
                       (graph-db:files-not-trusted-warning
                         (lambda (w)
                           (declare (ignore w))
                           (setf warned t)))
                       (warning #'muffle-warning))
          (ignore-errors
           (open-graph :ck-graph copy :buffer-pool-size 1000
                       :if-migration-pending :migrate
                       :migration-backup nil)))
        (is-false restored)
        ;; It came as far as the files, and went on with them.
        (is-true warned)
        (is-false (probe-file (merge-pathnames "checkpoints/restoring"
                                               copy)))))))

#+sbcl
(test a-long-log-is-replayed-without-being-held
  ;; Each record is applied as it is read: a log above a checkpoint has
  ;; no bound (the plan's decision 13).
  (with-rst-store (g root work)
    (dotimes (i 3) (%rst-put work (format nil "t~3,'0D" i) i))
    (graph-db:checkpoint-graph g)
    (dotimes (i 300) (%rst-put work (format nil "u~3,'0D" i) i))
    (with-rst-power-loss (copy root :damage #'%rst-tear)
      (let ((original (fdefinition 'graph-db::%replay-record))
            (bodies '()) (alive nil) (seen 0))
        (unwind-protect
             (progn
               (setf (fdefinition 'graph-db::%replay-record)
                     (lambda (graph id kind body newest-p)
                       (incf seen)
                       (push (sb-ext:make-weak-pointer body) bodies)
                       (funcall original graph id kind body newest-p)
                       (when (= seen 250)
                         (sb-ext:gc :full t)
                         (setf alive
                               (count-if #'sb-ext:weak-pointer-value
                                         (nthcdr 50 bodies))))))
               (let ((opened (%rst-open copy)))
                 (is (= 300 seen))
                 (is-true alive)
                 (is (< alive 20)
                     "~D of 200 earlier records were still held" alive)
                 (is (equal (%rst-held work) (%ck-things opened)))))
          (setf (fdefinition 'graph-db::%replay-record) original))))))

;;; Vector segments, the indexes, and the roles, after a restore.

(defun %rst-open-sg (copy)
  "Open COPY, a store under *SG-GRAPH-NAME*, with :RECOVER and any
restart that restores.  => the graph, and its warnings."
  (let ((warnings '()))
    (values
     (handler-bind ((warning (lambda (w)
                               (push w warnings)
                               (muffle-warning w)))
                    (graph-db:unlogged-change-error
                      (lambda (c)
                        (declare (ignore c))
                        (invoke-restart 'graph-db:restore-anyway))))
       (open-graph *sg-graph-name* copy :buffer-pool-size 1000
                                        :if-not-closed :recover))
     (reverse warnings))))

(defmacro with-rst-sg-store ((g root) &body body)
  "BODY with G a fresh store under *SG-GRAPH-NAME* at ROOT, made and
opened again in the boot boot-a: the open installs its declared view."
  `(with-cj-boot ("boot-a")
     (with-sg-graph (,g :reopen t)
       (let ((,root (%rst-root ,g)))
         ,@body))))

(defmacro with-rst-sg-power-loss ((opened warnings copy g root
                                   &key damage)
                                  &body body)
  "Close G; BODY with OPENED the store that an open in another boot
makes of COPY, a copy of ROOT as it was, damaged by DAMAGE."
  `(with-rst-copy (,copy ,root)
     (funcall (or ,damage #'identity) ,copy)
     (close-graph ,g :snapshot-p nil)
     (with-cj-boot ("boot-b")
       (multiple-value-bind (,opened ,warnings) (%rst-open-sg ,copy)
         (declare (ignorable ,warnings))
         (unwind-protect (let ((*graph* ,opened)) ,@body)
           (ignore-errors (close-graph ,opened :snapshot-p nil)))))))

(defun %rst-doc (title vector)
  (id (with-transaction () (make-sg-doc :title title :embedding vector))))

(defun %rst-wide (base)
  "A vector of another width than %SG-EMBEDDING's."
  (let ((v (make-array 8 :element-type 'single-float)))
    (dotimes (i 8 v)
      (setf (aref v i) (coerce (+ base (* 0.1 i)) 'single-float)))))

(defun %rst-hits (g query)
  (length (graph-db::vector-search g 'sg-doc 'embedding query 10)))

(test a-restored-stores-segments-follow-its-nodes
  (with-rst-sg-store (g root)
    (%rst-doc "before" (%sg-embedding 1.0))
    (let ((id (graph-db:checkpoint-graph g))
          (segment (graph-db::%segment-file g 'sg-doc 'embedding)))
      (%rst-doc "after" (%sg-embedding 2.0))
      (with-rst-sg-power-loss
          (opened warnings copy g root
           :damage (lambda (copy)
                     (%rst-cut (concatenate 'string copy
                                            (file-namestring segment)))))
        (is (equal id (first (%rst-restored warnings))))
        (is (= 2 (%rst-hits opened (%sg-embedding 2.0))))))))

(test a-reset-takes-the-checkpoint-a-restore-needs
  ;; A reset, then vectors of another width, then the power goes: the
  ;; checkpoint the reset took has no segment of the old width.
  (with-rst-sg-store (g root)
    (let ((old (%rst-doc "old" (%sg-embedding 1.0))))
      (graph-db:checkpoint-graph g)
      (with-transaction () (graph-db:mark-deleted (lookup-vertex old)))
      (graph-db::reset-vector-segment g 'sg-doc 'embedding)
      (let ((id (graph-db:graph-checkpoint-id g)))
        (%rst-doc "wide" (%rst-wide 1.0))
        (with-rst-sg-power-loss (opened warnings copy g root)
          (is (equal (list id 1) (%rst-restored warnings)))
          (is (= 1 (%rst-hits opened (%rst-wide 1.0)))))))))

(test a-restore-across-a-reset-builds-the-segment-again
  ;; RESTORE-ANYWAY from a checkpoint older than a reset: the segment
  ;; comes back at the old width, and the log holds the new.
  (with-rst-sg-store (g root)
    (let* ((old (%rst-doc "old" (%sg-embedding 1.0)))
           (first (graph-db:checkpoint-graph g)))
      (with-temp-directory (kept)
        (graph-db::%copy-directory-tree (%ck-root root first) kept)
        (with-transaction ()
          (graph-db:mark-deleted (lookup-vertex old)))
        (graph-db::reset-vector-segment g 'sg-doc 'embedding)
        (let ((second (graph-db:graph-checkpoint-id g)))
          (is (< first second))
          (%rst-doc "wide" (%rst-wide 1.0))
          (with-rst-sg-power-loss
              (opened warnings copy g root
               :damage
               (lambda (copy)
                 ;; The checkpoint the reset took never became whole.
                 (%delete-temp-directory
                  (uiop:parse-native-namestring (%ck-root copy second)
                                                :ensure-directory t))
                 (graph-db::%copy-directory-tree
                  kept (uiop:parse-native-namestring
                        (%ck-root copy first) :ensure-directory t))))
            (is (equal first (first (%rst-restored warnings))))
            (is (= 1 (%rst-hits opened (%rst-wide 1.0))))
            (is (= 1 (length (map-vertices #'identity opened
                                           :collect-p t
                                           :vertex-type 'sg-doc))))))))))

(test a-store-with-every-kind-of-index-restores
  (with-rst-sg-store (g root)
    (with-transaction () (make-sg-item :tag "t" :key "k1"))
    (with-transaction () (make-sg-thing :label "one"))
    (let ((id (graph-db:checkpoint-graph g)))
      (with-transaction () (make-sg-item :tag "t" :key "k2"))
      (with-transaction () (make-sg-item :tag "u" :key "k3"))
      (with-transaction () (make-sg-thing :label "two"))
      (with-rst-sg-power-loss
          (opened warnings copy g root
           :damage (lambda (copy)
                     (%rst-zero (concatenate 'string copy "indexes.dat")
                                4096 (* 256 1024))))
        (is (equal (list id 3) (%rst-restored warnings)))
        ;; The ordered index, the unique one, and the view.
        (is (= 2 (length (graph-db::index-lookup opened 'sg-item 'tag
                                                "t"))))
        (is (= 1 (length (graph-db::index-lookup opened 'sg-item 'tag
                                                "u"))))
        (dolist (key '("k1" "k2" "k3"))
          (signals graph-db::unique-constraint-violation
            (with-transaction () (make-sg-item :tag "x" :key key))))
        (is (= 2 (length (graph-db:map-view
                          (lambda (key id value)
                            (declare (ignore id value))
                            key)
                          'sg-thing 'sg-by-label :collect-p t))))))))

;;; The roles.

(defun %rst-peer-things (g)
  (sort (map-vertices (lambda (v) (slot-value v 'title)) g
                      :collect-p t :vertex-type 'pv-doc)
        #'string<))

(defun %rst-open-hub (copy)
  (%rst-hub-reset)
  (let ((warnings '()))
    (values
     (handler-bind ((warning (lambda (w)
                               (push w warnings)
                               (muffle-warning w))))
       (apply #'open-graph *pv-graph-name* copy :if-not-closed :recover
              (%rst-hub-keys)))
     (reverse warnings))))

(test a-hub-is-restored-and-keeps-its-lists
  (with-cj-boot ("boot-a")
    (with-rst-hub (g root)
      (with-transaction ()
        (make-pv-doc :title "before" :embedding (pv-vec 0.1 0.2)))
      (%rst-conflict g 1)
      (let ((id (graph-db:checkpoint-graph g)))
        (with-transaction ()
          (make-pv-doc :title "after" :embedding (pv-vec 0.3 0.4)))
        ;; After the checkpoint: no restore may take them back.
        (%rst-conflict g 2)
        (%rst-rejection g 3)
        (with-rst-copy (copy root)
          (%rst-zero (concatenate 'string copy "heap.dat") 0 65536)
          (with-cj-boot ("boot-b")
            (multiple-value-bind (opened warnings) (%rst-open-hub copy)
              (is (equal id (first (%rst-restored warnings))))
              (is (equal '("after" "before") (%rst-peer-things opened)))
              (is (= 2 (graph-db::count-peer-conflicts
                        opened :include-resolved t)))
              (is (= 1 (length (graph-db::get-peer-rejections
                                opened)))))))))))

#-ecl
(test a-master-is-restored
  (with-cj-boot ("boot-a")
    (with-temp-directory (dir)
      (let* ((root (namestring dir))
             (g (apply #'make-graph :ck-graph root
                       :buffer-pool-size 1000 *rl-master*))
             (*graph* g)
             (opened nil))
        (unwind-protect
             (progn
               (%ck-commit "before" 1)
               (let ((id (graph-db:checkpoint-graph g)))
                 (%ck-commit "after" 2)
                 (with-rst-copy (copy root)
                   (%rst-tear copy)
                   (close-graph g :snapshot-p nil)
                   (with-cj-boot ("boot-b")
                     (multiple-value-bind (again warnings)
                         (apply #'%rst-open copy *rl-master*)
                       (setf opened again)
                       (is (equal (list id 1)
                                  (%rst-restored warnings)))
                       (is (equal '(("after" . 2) ("before" . 1))
                                  (%ck-things again)))
                       (close-graph again :snapshot-p nil))))))
          (%ck-reset))))))

#-ecl
(test a-device-without-a-checkpoint-opens-as-before
  ;; With one it is restored (GH #10121, the tests at the end).
  (with-cj-boot ("boot-a")
    (with-temp-directory (dir)
      (let* ((root (namestring dir))
             (g (%pf-make root :device))
             (opened nil))
        (unwind-protect
             (progn
               (with-rst-copy (copy root)
                 (close-graph g :snapshot-p nil)
                 (let ((checkpoint (%ck-names copy))
                       (warnings '()))
                   (with-cj-boot ("boot-b")
                     (setf opened
                           (handler-bind
                               ((warning (lambda (w)
                                           (push w warnings)
                                           (muffle-warning w))))
                             (%pf-open copy :device))))
                   (is (null (%rst-restored warnings)))
                   (is-true (find-if
                             (lambda (w)
                               (typep
                                w 'graph-db:files-not-trusted-warning))
                             warnings))
                   (is (equal '() (%rst-marks copy)))
                   (is (equal checkpoint (%ck-names copy))))))
          (when opened
            (ignore-errors (close-graph opened :snapshot-p nil)))
          (ignore-errors (close-graph g :snapshot-p nil)))))))

(test restore-at-open-puts-the-checkpoints-files-in-place
  ;; What any role's open does first.  A slave's open after it is its
  ;; open after a kill (tests/commit-feed-tests.lisp): not run here.
  (with-rst-store (g root work)
    (let ((id (%rst-fill g work)))
      (with-rst-power-loss (copy root :damage #'%rst-tear)
        ;; As its open does, before it reads a file.
        (is (eql id (graph-db::restore-at-open copy t)))
        (is (equal '(:killed nil)
                   (multiple-value-list
                    (graph-db::store-open-finding copy))))
        (is (equal (%ck-print (%ck-root copy id)) (%ck-print copy)))))))

;;; A peer's counter, and a class the replay adopts (the plan's task 6).

(test a-replay-raises-the-lamport-counter
  (with-cj-boot ("boot-a")
    (with-rst-hub (g root)
      (with-transaction ()
        (make-pv-doc :title "before" :embedding (pv-vec 0.1 0.2)))
      (graph-db:checkpoint-graph g)
      (let ((at-checkpoint (graph-db::lamport-counter g)))
        (dotimes (i 5)
          (with-transaction ()
            (make-pv-doc :title (format nil "after~D" i)
                         :embedding (pv-vec 0.3 0.4))))
        (let ((at-the-end (graph-db::lamport-counter g)))
          (is (< at-checkpoint at-the-end))
          (with-rst-copy (copy root)
            (%rst-zero (concatenate 'string copy "heap.dat") 0 65536)
            (with-cj-boot ("boot-b")
              (multiple-value-bind (opened warnings) (%rst-open-hub copy)
                (is-true (%rst-restored warnings))
                ;; Not the checkpoint's: the next op is stamped above
                ;; every one the log holds.
                (is (<= at-the-end (graph-db::lamport-counter opened)))
                (is (<= at-the-end (graph-db::load-lamport-counter
                                    opened)))))))))))

(test a-rejection-raises-the-lamport-counter-at-an-open
  ;; A hub raises its counter for an op it refuses, which has no
  ;; record: the rejection it kept says how far.
  (with-cj-boot ("boot-a")
    (with-rst-hub (g root)
      (with-transaction ()
        (make-pv-doc :title "before" :embedding (pv-vec 0.1 0.2)))
      (graph-db:checkpoint-graph g)
      (let ((far (+ 500 (graph-db::lamport-counter g))))
        (graph-db::peer-observe-lamport g far)
        (%rst-rejection g 9 far)
        (with-rst-copy (copy root)
          (%rst-zero (concatenate 'string copy "heap.dat") 0 65536)
          (with-cj-boot ("boot-b")
            (multiple-value-bind (opened warnings) (%rst-open-hub copy)
              (is-true (%rst-restored warnings))
              (is (<= far (graph-db::lamport-counter opened))))))))))

(test a-replay-adopts-a-class-of-another-store
  ;; SG-COUNTED is declared for another store: this one adopted it at
  ;; the first write of such a node, after its checkpoint.
  (with-rst-store (g root work)
    (%rst-fill g work)
    (with-transaction () (make-sg-counted :kind "adopted" :graph g))
    (with-rst-power-loss (copy root :damage #'%rst-tear)
      (multiple-value-bind (opened warnings) (%rst-open copy)
        (is-true (%rst-restored warnings))
        (is (equal (%rst-held work) (%ck-things opened)))
        (is (equal '("adopted")
                   (map-vertices (lambda (v) (slot-value v 'kind))
                                 opened :collect-p t
                                 :vertex-type 'sg-counted)))
        ;; And the schema it wrote holds the class: the next open
        ;; reads the node with no replay.
        (close-graph opened :snapshot-p nil)
        (let ((again (%rst-open copy)))
          (is (equal '("adopted")
                     (map-vertices (lambda (v) (slot-value v 'kind))
                                   again :collect-p t
                                   :vertex-type 'sg-counted))))))))

;;; A memory graph (the plan's task 7): its image is written whole and
;;; is trusted; the files beside it are restored from checkpoints/.

(defun %rst-open-mem (copy)
  "Open the memory graph at COPY.  => the graph, and its warnings."
  (%ck-mem-reset)
  (let ((warnings '()))
    (values
     (handler-bind ((warning (lambda (w)
                               (push w warnings)
                               (muffle-warning w))))
       (graph-db::open-memory-graph :ck-mem-graph copy
                                    :durability :relaxed))
     (reverse warnings))))

(defun %rst-mem-titles (g)
  (sort (map-vertices (lambda (v) (slot-value v 'title)) g
                      :collect-p t :vertex-type 'ck-mem-doc)
        #'string<))

(defun %rst-mem-hits (g)
  (length (graph-db::vector-search g 'ck-mem-doc 'embedding
                                   (%sg-embedding 1.0) 10)))

(defun %rst-mem-tear (g)
  "=> a function that damages the files beside the image in a copy of
G's directory."
  (let ((segment (file-namestring
                  (graph-db::%segment-file g 'ck-mem-doc 'embedding))))
    (lambda (copy)
      (%rst-cut (concatenate 'string copy "schema.dat"))
      (%rst-cut (concatenate 'string copy segment)))))

(test a-memory-graphs-other-files-are-restored
  (with-cj-boot ("boot-a")
    (with-ck-memory-graph (g root)
      (%ck-mem-doc "before")
      (let ((id (graph-db:checkpoint-graph g))
            (tear (%rst-mem-tear g)))
        (%ck-mem-doc "after")
        (with-rst-copy (copy root)
          (funcall tear copy)
          (with-cj-boot ("boot-b")
            (multiple-value-bind (opened warnings) (%rst-open-mem copy)
              (is (equal (list id 1) (%rst-restored warnings)))
              (is (equal '("after" "before") (%rst-mem-titles opened)))
              (is (= 2 (%rst-mem-hits opened)))
              ;; It closes, with an image and a checkpoint of its own.
              (close-graph opened)
              (is (eq :clean (graph-db:store-stop-kind copy)))))))
      ;; A kill's files are not restored: they are what was written.
      (%ck-mem-reset))))

(test a-killed-memory-graph-is-not-restored
  (with-cj-boot ("boot-a")
    (with-ck-memory-graph (g root)
      (%ck-mem-doc "before")
      (graph-db:checkpoint-graph g)
      (%ck-mem-doc "after")
      (with-rst-copy (copy root)
        (multiple-value-bind (opened warnings) (%rst-open-mem copy)
          (is (null (%rst-restored warnings)))
          (is (equal '("after" "before") (%rst-mem-titles opened))))))))

(test a-memory-checkpoint-cut-between-its-two
  ;; The files beside the image are copied first: a cut before the
  ;; image leaves them ahead of it, as a kill leaves them at any time.
  (with-cj-boot ("boot-a")
    (with-ck-memory-graph (g root)
      (%ck-mem-doc "a")
      (let ((first (graph-db:checkpoint-graph g))
            (tear (%rst-mem-tear g)))
        (%ck-mem-doc "b")
        (with-temp-directory (left)
          (catch 'rst-cut
            (let ((graph-db::*checkpoint-cut*
                    (lambda (step)
                      (when (eq step :memory-image)
                        (graph-db::%copy-directory-tree root left)
                        (throw 'rst-cut nil)))))
              (graph-db:checkpoint-graph g)))
          (let* ((copy (namestring left))
                 (second (graph-db::%checkpoint-id-of
                          (first (%ck-names copy)))))
            ;; The copy's checkpoint is the second's, its image the
            ;; first's.
            (is (= 1 (length (%ck-names copy))))
            (is (< first second))
            (funcall tear copy)
            (with-cj-boot ("boot-b")
              (multiple-value-bind (opened warnings)
                  (%rst-open-mem copy)
                (is (equal (list second 1)
                           (%rst-restored warnings)))
                (is (= first (graph-db::image-position opened))
                    "the image was the older one")
                (is (equal '("a" "b") (%rst-mem-titles opened)))
                (is (= 2 (%rst-mem-hits opened)))))))))))

(test a-memory-restore-cut-at-each-step
  (with-cj-boot ("boot-a")
    (with-ck-memory-graph (g root)
      (%ck-mem-doc "before")
      (let ((id (graph-db:checkpoint-graph g))
            (tear (%rst-mem-tear g)))
        (%ck-mem-doc "after")
        (with-rst-copy (left root)
          (dolist (step '(1 2 3 4))
            (with-rst-copy (copy left)
              (funcall tear copy)
              (with-temp-directory (keep)
                (with-cj-boot ("boot-b")
                  (let ((cut nil))
                    (catch 'rst-cut
                      (let ((graph-db::*restore-cut*
                              (lambda (at)
                                (when (eql at step)
                                  (graph-db::%copy-directory-tree
                                   copy keep)
                                  (setf cut t)
                                  (throw 'rst-cut nil)))))
                        (%rst-open-mem copy)))
                    (is-true cut))
                  (dolist (left-as (list (namestring keep) copy))
                    (multiple-value-bind (opened warnings)
                        (%rst-open-mem left-as)
                      (is (equal '("after" "before")
                                 (%rst-mem-titles opened))
                          "after a cut at step ~D" step)
                      (when (< step 4)
                        (is (equal id (first (%rst-restored
                                              warnings)))))
                      (is (= 2 (%rst-mem-hits opened)))
                      (close-graph opened :snapshot-p nil))))))))))))

#-ecl
(test a-memory-hub-restores
  (with-cj-boot ("boot-a")
    (with-temp-directory (dir)
      (let* ((root (namestring dir))
             (g (%ml-make-peer root :hub :durability :relaxed))
             (opened nil))
        (unwind-protect
             (let ((*graph* g))
               (%pk-commit "before")
               (let ((id (graph-db:checkpoint-graph g)))
                 (%pk-commit "after")
                 (let ((counter (graph-db::lamport-counter g)))
                   (with-rst-copy (copy root)
                     (%rst-cut (concatenate 'string copy "schema.dat"))
                     (close-graph g :snapshot-p nil)
                     (with-cj-boot ("boot-b")
                       (let ((warnings '()))
                         (setf opened
                               (handler-bind
                                   ((warning (lambda (w)
                                               (push w warnings)
                                               (muffle-warning w))))
                                 (%ml-open-peer copy :hub)))
                         (is (equal id (first (%rst-restored
                                               warnings))))
                         (is (equal '("after" "before")
                                    (%pk-codes opened)))
                         ;; The counter is not the checkpoint's.
                         (is (<= counter (graph-db::lamport-counter
                                          opened)))))))))
          (when opened
            (ignore-errors (close-graph opened :snapshot-p nil)))
          (ignore-errors (close-graph g :snapshot-p nil)))))))


;;; Found by tests/restore-model-tests.lisp: a boot identity that is a
;;; base string was printed as an array, which the marker's reader
;;; takes for no identity, and a power loss then read as a kill.

(test a-marker-holds-its-boot-whatever-kind-of-string-names-it
  (with-temp-directory (dir)
    (let ((root (namestring dir))
          (boot (coerce "boot-x" 'simple-base-string)))
      (with-cj-boot (boot)
        (graph-db::%write-marker root)
        (is (equal '(t "boot-x" t)
                   (multiple-value-list (graph-db::%read-marker root))))
        (is (eq :killed (graph-db::%marker-stop-kind root)))
        ;; Replaced, by a rename, it is the same.
        (graph-db::%write-marker root)
        (is (eq :killed (graph-db::%marker-stop-kind root))))
      (with-cj-boot ("boot-y")
        (is (eq :power-loss (graph-db::%marker-stop-kind root)))))))

(test a-restore-flushes-what-it-copied
  ;; Before its note goes, each file it put in place is on the disk,
  ;; and the store's directory.
  (with-rst-store (g root work)
    (let ((id (%rst-fill g work)))
      (with-rst-power-loss (copy root :damage #'%rst-tear)
        (let ((events '()))
          (with-flushes-recorded (events)
            (graph-db::restore-from-checkpoint copy id))
          (flet ((flushed-p (kind name)
                   (member (list kind (concatenate 'string copy name))
                           events :test #'equal)))
            (is-true (flushed-p :file "heap.dat"))
            (is-true (flushed-p :file "vertex/table.dat"))
            (is-true (flushed-p :file "schema.dat"))
            (is-true (flushed-p :directory "vertex/"))
            (is-true (flushed-p :directory ""))
            ;; The marker that was there is replaced by a rename.
            (is-true (or (flushed-p :file ".dirty")
                         (flushed-p :file ".dirty.tmp")))))))))

(test a-cut-restore-goes-on-without-asking-again
  ;; RESTORE-ANYWAY was the caller's word for this restore: cut, it is
  ;; made again by the note alone, and the files it had deleted are
  ;; not asked about.
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (with-rst-power-loss
          (copy root :damage (lambda (copy)
                               (%rst-tear copy)
                               (graph-db::%write-unlogged copy nil 1)))
        (let ((cut nil))
          (catch 'rst-cut
            (let ((graph-db::*restore-cut*
                    (lambda (at)
                      (when (eql at 2)
                        (setf cut t)
                        (throw 'rst-cut nil)))))
              (handler-bind
                  ((graph-db:unlogged-change-error
                     (lambda (c)
                       (declare (ignore c))
                       (invoke-restart 'graph-db:restore-anyway))))
                (%rst-open copy))))
          (is-true cut)
          (is (equal (list :restoring id)
                     (multiple-value-list
                      (graph-db:store-open-finding copy))))
          (multiple-value-bind (opened warnings) (%rst-open copy)
            (is (equal (list id above) (%rst-restored warnings)))
            (is (equal (%rst-held work) (%ck-things opened)))))))))

;;; What the coverage of this unit's lines found unrun.

(test the-refusals-say-what-they-found
  (flet ((says (condition &rest words)
           (let ((text (princ-to-string condition)))
             (every (lambda (word) (search word text)) words))))
    (dolist (why '(:none :damaged :log-starts-above :unlogged-change))
      (is-true (says (make-condition
                      'graph-db:no-whole-checkpoint-error
                      :location "/a/" :found :restoring :why why)
                     "/a/" "restore" "was cut" "backup"))
      (is-true (says (make-condition
                      'graph-db:no-whole-checkpoint-error
                      :location "/a/" :found :log-in-doubt :why why)
                     "/a/" "flush of the commit log" "backup")))
    (is-true (says (make-condition
                    'graph-db:no-whole-checkpoint-error
                    :location "/a/" :found :power-loss :why :damaged)
                   "damaged"))
    (is-true (says (make-condition
                    'graph-db:no-whole-checkpoint-error
                    :location "/a/" :found :power-loss
                    :why :log-damaged)
                   "cannot be read through"))
    (is-true (says (make-condition
                    'graph-db:no-whole-checkpoint-error
                    :location "/a/" :found :power-loss
                    :why :older-than-image)
                   "older than its image"))
    (is-true (says (make-condition 'graph-db::vector-dimension-mismatch
                                   :length 8 :dimension 4)
                   "8" "4" "dimension"))))

(test a-counted-change-is-held-by-the-tripwire
  ;; The held count is a held file: written outside the gate while a
  ;; checkpoint copies, it signals.
  (with-ck-graph (g root)
    (let ((graph-db::*tripwire-roots* (list (graph-db::%store-root root))))
      (is-true (%sg-passed-error
                (lambda () (graph-db::%write-unlogged root t 1))))
      ;; The one in tx/ is no checkpoint's.
      (is-false (%sg-passed-error
                 (lambda () (graph-db::%write-unlogged root nil 1)))))))

(test a-shadow-counts-nothing
  (with-ck-graph (g root)
    (let ((ran nil))
      (setf (graph-db::graph-shadow-p g) t)
      (unwind-protect
           (graph-db::with-unlogged-change (g) (setf ran t))
        (setf (graph-db::graph-shadow-p g) nil))
      (is-true ran)
      (is (equal '(0 0) (%rst-counts root))))))

(test a-log-whose-only-segment-has-no-header-starts-nowhere
  (with-temp-directory (dir)
    (let ((tx (merge-pathnames "tx/" dir)))
      (ensure-directories-exist tx)
      (with-open-file (out (merge-pathnames "log-0000000000000005.vgl"
                                            tx)
                           :direction :output)
        out)
      (is (null (graph-db::log-starts-above-at tx))))))

(defun %rst-cut-at-two (copy)
  "Open COPY, leaving its restore after step 2.  => true when cut."
  (let ((cut nil))
    (catch 'rst-cut
      (let ((graph-db::*restore-cut*
              (lambda (at)
                (when (eql at 2)
                  (setf cut t)
                  (throw 'rst-cut nil)))))
        (%rst-open copy)))
    (%ck-reset)
    cut))

(test a-note-that-cannot-be-read-still-restores
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (with-rst-power-loss (copy root :damage #'%rst-tear)
        (is-true (%rst-cut-at-two copy))
        ;; The power went while the note was written.
        (%rst-cut (concatenate 'string copy "checkpoints/restoring"))
        (is (equal '(:restoring nil)
                   (multiple-value-list
                    (graph-db:store-open-finding copy))))
        (multiple-value-bind (opened warnings) (%rst-open copy)
          (is (equal (list id above) (%rst-restored warnings)))
          (is (equal (%rst-held work) (%ck-things opened))))))))

(test a-cut-restore-whose-checkpoint-is-gone-says-so
  ;; Nothing here can mend it: the files are part deleted.
  (with-rst-store (g root work)
    (let ((id (%rst-fill g work)))
      (with-rst-power-loss (copy root :damage #'%rst-tear)
        (is-true (%rst-cut-at-two copy))
        (%delete-temp-directory
         (uiop:parse-native-namestring (%ck-root copy id)
                                       :ensure-directory t))
        (let* ((offered :not-asked)
               (c (handler-case
                      (handler-bind
                          ((graph-db:no-whole-checkpoint-error
                             (lambda (c)
                               (setf offered
                                     (and (find-restart
                                           'graph-db:trust-files c)
                                          t)))))
                        (%rst-open copy)
                        nil)
                    (graph-db:no-whole-checkpoint-error (c) c))))
          (is-true c)
          (when c
            (is (eq :restoring (graph-db:no-whole-checkpoint-found c)))
            (is (eq :none (graph-db:no-whole-checkpoint-why c))))
          ;; And offers no way on.
          (is (eq nil offered)))))))

(test a-log-in-doubt-without-a-checkpoint-has-no-way-on
  ;; Under the switch: the files are not known to go with the log, and
  ;; TRUST-FILES is not offered.  Without it, the open refuses as it
  ;; did before this unit.
  (with-rst-store (g root work)
    (dotimes (i 3) (%rst-put work (format nil "t~3,'0D" i) i))
    ;; Closed: a marker of another boot would read as a power loss.
    (close-graph g :snapshot-p nil)
    (with-rst-copy (copy root)
      (graph-db::%write-note (%rst-tx copy))
      (with-cj-boot ("boot-b")
        (signals graph-db:log-behind-data-error (%rst-open copy))
        (let ((graph-db:*refuse-untrusted-files* t)
              (offered :not-asked))
          (let ((c (handler-case
                       (handler-bind
                           ((graph-db:no-whole-checkpoint-error
                              (lambda (c)
                                (setf offered
                                      (and (find-restart
                                            'graph-db:trust-files c)
                                           t)))))
                         (%rst-open copy)
                         nil)
                     (graph-db:no-whole-checkpoint-error (c) c))))
            (is-true c)
            (when c
              (is (eq :log-in-doubt
                      (graph-db:no-whole-checkpoint-found c))))
            (is (eq nil offered))))))))

(def-edge rst-other-link ()
  ()
  :sg-count-graph)

(test a-replay-adopts-an-edge-class-of-another-store
  ;; The twin of the vertex's: an edge's head is decoded by its own
  ;; function.
  (with-rst-store (g root work)
    (%rst-fill g work)
    (let ((from (gethash "t001" (%rw-ids work)))
          (to (gethash "t002" (%rw-ids work))))
      (with-transaction ()
        (make-rst-other-link :from (lookup-vertex from)
                             :to (lookup-vertex to) :graph g)))
    (with-rst-power-loss (copy root :damage #'%rst-tear)
      (multiple-value-bind (opened warnings) (%rst-open copy)
        (is-true (%rst-restored warnings))
        (is (= 1 (length (map-edges #'identity opened :collect-p t
                                    :edge-type 'rst-other-link))))))))

;;; What the review of the whole branch found (the plan's "Built").

(test a-log-with-a-fault-is-found-before-the-restore
  ;; C1: the restore must not put the checkpoint's files in place and
  ;; then find that the log above it cannot be read: the files it
  ;; replaced held those commits.
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-rst-store (g root work)
      (dotimes (i 5) (%rst-put work (format nil "t~3,'0D" i) i))
      (graph-db:checkpoint-graph g)
      (dotimes (i 200) (%rst-put work (format nil "u~3,'0D" i) i))
      (with-rst-power-loss (copy root)
        (let ((segments (graph-db::%segment-files (%rst-tx copy))))
          (is (< 3 (length segments)))
          ;; A fault in a segment that is not the last.
          (%rst-zero (cdr (second segments)) 200 64)
          (is (equal '(nil :log-damaged) (%rst-usable copy)))
          (signals graph-db::commit-log-damaged-error
            (%rst-open copy))
          ;; The files are the store's own still, which may hold the
          ;; commits: not the checkpoint's, and the next open is told
          ;; of the power loss again.
          (is (< (graph-db:graph-checkpoint-id g) (%ck-mark-of copy)))
          (is-false (probe-file (merge-pathnames "checkpoints/restored"
                                                 copy)))
          (is (equal '(:power-loss nil)
                     (multiple-value-list
                      (graph-db:store-open-finding copy)))))))))

(test the-log-is-checked-without-being-written
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-ck-graph (g root)
      ;; A checkpoint first: the log is kept above it.
      (%ck-commit "a" 1)
      (graph-db:checkpoint-graph g)
      (dotimes (i 200) (%ck-commit (format nil "b~D" i) i))
      (with-rst-copy (copy root)
        (let ((before (%rst-log-print copy)))
          (is (integerp (graph-db::check-commit-log-readable
                         (%rst-tx copy))))
          (is (equal before (%rst-log-print copy))))
        (let ((segments (graph-db::%segment-files (%rst-tx copy))))
          (is (< 3 (length segments)))
          ;; A segment in the middle with no header.
          (%rst-cut (cdr (third segments)))
          (signals graph-db::commit-log-damaged-error
            (graph-db::check-commit-log-readable (%rst-tx copy)))
          ;; And one that is gone.
          (delete-file (cdr (third segments)))
          (signals graph-db::commit-log-damaged-error
            (graph-db::check-commit-log-readable (%rst-tx copy))))))))

(test a-memory-images-position-is-read-from-either-format
  (with-ck-memory-graph (g root)
    (%ck-mem-doc "a")
    (let ((position (graph-db:checkpoint-graph g)))
      ;; The cl-store image, which is read whole for it.
      (is (eql position (graph-db::%memory-image-position-at root)))
      ;; A native one has it in its head.
      (with-temp-directory (dir)
        (graph-db::write-memory-image-native
         g (merge-pathnames "graph.img" dir))
        (is (eql position
                 (graph-db::%memory-image-position-at
                  (namestring dir)))))
      ;; None, or one that cannot be read.
      (with-temp-directory (dir)
        (is (null (graph-db::%memory-image-position-at
                   (namestring dir))))))))

(def-vertex rst-counted ()
  ((kind :type string))
  :rst-count-graph)

(def-count-index rst-counted (kind) :rst-count-graph :name rst-count-kind)

(defun %rst-count (g kind)
  (graph-db:count-index-lookup g 'rst-counted '(kind) kind))

(defun %rst-count-open (root)
  "Open the store of RST-COUNTEDs at ROOT, recovering.  => the graph,
and its warnings."
  (let ((left (graph-db:lookup-graph :rst-count-graph))
        (warnings '()))
    (when left (ignore-errors (close-graph left :snapshot-p nil)))
    (values
     (handler-bind ((warning (lambda (w)
                               (push w warnings)
                               (muffle-warning w))))
       (open-graph :rst-count-graph root :buffer-pool-size 1000
                   :durability :relaxed :if-not-closed :recover))
     (reverse warnings))))

(test a-restore-in-the-journals-own-boot-scans-the-counts
  ;; I1: a volume opened on another machine and brought back: the
  ;; marker is of another boot, the checkpoint's count journal of this
  ;; one, and the replay must not go by it.
  (with-cj-boot ("boot-a")
    (with-temp-directory (dir)
      (let ((root (namestring dir)))
        (close-graph (make-graph :rst-count-graph root
                                 :buffer-pool-size 1000))
        (let* ((g (%rst-count-open root)) (*graph* g))
          (unwind-protect
               (progn
                 (dotimes (i 3)
                   (with-transaction () (make-rst-counted :kind "a")))
                 (graph-db:checkpoint-graph g)
                 (dotimes (i 4)
                   (with-transaction () (make-rst-counted :kind "a")))
                 (dotimes (i 2)
                   (with-transaction () (make-rst-counted :kind "b")))
                 (is (eql 7 (%rst-count g "a")))
                 (with-rst-copy (copy root)
                   ;; The marker another machine's boot left.
                   (with-cj-boot ("boot-elsewhere")
                     (graph-db::%write-marker copy))
                   (multiple-value-bind (opened warnings)
                       (%rst-count-open copy)
                     (is-true (%rst-restored warnings))
                     (is (eql 7 (%rst-count opened "a")))
                     (is (eql 2 (%rst-count opened "b"))))))
            (let ((left (graph-db:lookup-graph :rst-count-graph)))
              (when left
                (ignore-errors
                 (close-graph left :snapshot-p nil))))))))))

#-ecl
(test a-devices-store-is-not-restored-in-another-role
  ;; I2: by the store's files, not by the role the caller names.
  (with-cj-boot ("boot-a")
    (with-temp-directory (dir)
      (let* ((root (namestring dir))
             (g (%pf-make root :device)))
        (unwind-protect
             (progn
               (let ((*graph* g)) (%pk-commit "own"))
               ;; It has pulled: what it pulled is in no log.
               (graph-db::persist-peer-pull-cursor 5 g)
               (graph-db:checkpoint-graph g)
               (with-rst-copy (copy root)
                 (close-graph g :snapshot-p nil)
                 (with-cj-boot ("boot-b")
                   (is (null (graph-db::restore-at-open copy t)))
                   (is (equal '(:power-loss nil)
                              (multiple-value-list
                               (graph-db:store-open-finding copy)))))))
          (ignore-errors (close-graph g :snapshot-p nil)))))))

(test a-restore-whose-open-fails-is-told-by-the-next
  ;; I3: the files were replaced; an open that fails after that must
  ;; not leave the next one silent about it.
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (with-rst-power-loss (copy root :damage #'%rst-tear)
        (%oh-with-injected-failure 'graph-db::install-views
          (signals error (%rst-open copy)))
        (%ck-reset)
        (is (equal '(:killed nil)
                   (multiple-value-list
                    (graph-db:store-open-finding copy))))
        (multiple-value-bind (opened warnings) (%rst-open copy)
          (is (equal id (first (%rst-restored warnings))))
          (is (equal (%rst-held work) (%ck-things opened)))
          (close-graph opened :snapshot-p nil))
        ;; Told once.
        (multiple-value-bind (opened warnings) (%rst-open copy)
          (declare (ignore opened))
          (is (null (%rst-restored warnings))))
        above))))

(test a-change-that-is-refused-counts-nothing
  ;; I4: a reset of a segment in use, and a delete of a view that is
  ;; not there, change nothing: a later power loss must not be told
  ;; of a change without a record.
  (with-rst-sg-store (g root)
    (%rst-doc "kept" (%sg-embedding 1.0))
    (graph-db:checkpoint-graph g)
    (signals graph-db::vector-segment-in-use
      (graph-db::reset-vector-segment g 'sg-doc 'embedding))
    (signals error
      (graph-db:delete-view g 'sg-thing 'no-such-view))
    (is (equal '(0 0) (%rst-counts root)))
    (is (integerp (graph-db::usable-checkpoint root)))))

(test an-unlogged-change-can-trust-the-files
  ;; I4: the open before this unit went on with the files; that way is
  ;; still offered, and a restore all the same clears the refusal.
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (declare (ignorable above))
      (flet ((lost (copy) (graph-db::%write-unlogged copy nil 1)))
        (with-rst-power-loss (copy root :damage #'lost)
          (multiple-value-bind (opened warnings)
              (handler-bind
                  ((graph-db:unlogged-change-error
                     (lambda (c)
                       (declare (ignore c))
                       (invoke-restart 'graph-db:trust-files))))
                (%rst-open copy))
            (is (null (%rst-restored warnings)))
            (is (equal (%rst-held work) (%ck-things opened)))))
        (with-rst-power-loss (copy root :damage (lambda (copy)
                                                   (%rst-tear copy)
                                                   (lost copy)))
          (let ((opened (handler-bind
                            ((graph-db:unlogged-change-error
                               (lambda (c)
                                 (declare (ignore c))
                                 (invoke-restart
                                  'graph-db:restore-anyway))))
                          (%rst-open copy))))
            (is (equal (%rst-held work) (%ck-things opened)))
            ;; The change is undone: the checkpoint is not behind it.
            (is (equal (list id) (%rst-usable copy)))))))))

(test a-memory-checkpoint-older-than-its-image-is-not-used
  ;; I5: an engine that wrote the image first could leave it so.
  (with-cj-boot ("boot-a")
    (with-ck-memory-graph (g root)
      (%ck-mem-doc "a")
      (let ((first (graph-db:checkpoint-graph g)))
        (with-temp-directory (kept)
          (graph-db::%copy-directory-tree (%ck-root root first) kept)
          (%ck-mem-doc "b")
          (let ((log (graph-db::%segment-files (%rst-tx root)))
                (second nil))
            (with-temp-directory (segments)
              ;; The log as it reached back to the first checkpoint:
              ;; the second lets it go.
              (dolist (segment log)
                (uiop:copy-file (cdr segment)
                                (merge-pathnames
                                 (file-namestring (cdr segment))
                                 segments)))
              (setf second (graph-db:checkpoint-graph g))
              (is (< first second))
              (with-rst-copy (copy root)
                (%delete-temp-directory
                 (uiop:parse-native-namestring (%ck-root copy second)
                                               :ensure-directory t))
                (graph-db::%copy-directory-tree
                 kept (uiop:parse-native-namestring
                       (%ck-root copy first) :ensure-directory t))
                (dolist (segment log)
                  (let ((name (file-namestring (cdr segment))))
                    (unless (probe-file
                             (merge-pathnames name (%rst-tx copy)))
                      (uiop:copy-file
                       (merge-pathnames name segments)
                       (merge-pathnames name (%rst-tx copy))))))
                (is (< first
                       (graph-db::%memory-image-position-at copy)))
                (is (equal '(nil :older-than-image)
                           (%rst-usable copy)))
                (with-cj-boot ("boot-b")
                  (multiple-value-bind (opened warnings)
                      (%rst-open-mem copy)
                    (is (null (%rst-restored warnings)))
                    (is (equal '("a" "b")
                               (%rst-mem-titles opened)))))))))))))

(test a-log-in-doubt-with-no-marker-is-restored-by-an-open
  ;; I7: the :LOG-IN-DOUBT branch through a whole open.  The flush
  ;; failed after the store's files were last whole on the disk: here,
  ;; a store closed cleanly with the note left.
  (with-rst-store (g root work)
    (multiple-value-bind (id above) (%rst-fill g work)
      (close-graph g :snapshot-p nil)
      (with-rst-copy (copy root)
        (graph-db::%write-note (%rst-tx copy))
        (with-cj-boot ("boot-b")
          (is (equal '(:log-in-doubt nil)
                     (multiple-value-list
                      (graph-db:store-open-finding copy))))
          (%ck-reset)
          ;; Without the word to recover it refuses, as before.
          (signals graph-db:log-behind-data-error
            (open-graph :ck-graph copy :buffer-pool-size 1000))
          (multiple-value-bind (opened warnings) (%rst-open copy)
            (is (equal (list id above) (%rst-restored warnings)))
            (is (equal (%rst-held work) (%ck-things opened)))))))))

(test the-open-says-why-a-checkpoint-is-not-used
  ;; Review Focus 3, through an open: under the switch the refusal
  ;; carries the reason.
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-rst-store (g root work)
      (dotimes (i 3) (%rst-put work (format nil "t~3,'0D" i) i))
      (graph-db:checkpoint-graph g)
      (dotimes (i 200) (%rst-put work (format nil "u~3,'0D" i) i))
      (with-rst-power-loss (copy root)
        (let ((segments (graph-db::%segment-files (%rst-tx copy))))
          (delete-file (cdr (first segments)))
          (delete-file (cdr (second segments))))
        (let* ((graph-db:*refuse-untrusted-files* t)
               (c (handler-case (progn (%rst-open copy) nil)
                    (graph-db:no-whole-checkpoint-error (c) c))))
          (is-true c)
          (when c
            (is (eq :log-starts-above
                    (graph-db:no-whole-checkpoint-why c)))))))))

(test a-restores-flushes-come-before-its-note-goes
  (with-rst-store (g root work)
    (let ((id (%rst-fill g work)))
      (with-rst-power-loss (copy root :damage #'%rst-tear)
        (let ((note (merge-pathnames "checkpoints/restoring" copy))
              (with-note 0) (without 0))
          (%sfl-call-with-flushes
           (lambda (kind path)
             (when (and (eq kind :file)
                        (search "heap.dat" (namestring path))
                        (not (search "checkpoints" (namestring path))))
               (if (probe-file note) (incf with-note) (incf without))))
           (lambda () (graph-db::restore-from-checkpoint copy id)))
          (is (= 1 with-note))
          (is (= 0 without)))))))

(test a-restore-counts-on-no-room-from-files-that-may-be-clones
  "A checkpoint's files share their blocks with the store's where the
system has clones, so deleting the store's frees nothing (GH #10128)."
  (with-rst-store (g root work)
    (let ((id (%rst-fill g work)))
      (flet ((needed (copy)
               (ceiling (* 11 (graph-db::%held-octets
                               (graph-db::%checkpoint-root copy id)))
                        10)))
        ;; Room for the checkpoint only with what its store's files
        ;; would give back: refused where they may be clones.
        (with-rst-power-loss (copy root :damage #'%rst-tear)
          (let ((can (fdefinition 'graph-db::%posix-clones-files-p))
                (before (%ck-print copy)))
            (unwind-protect
                 (progn
                   (setf (fdefinition 'graph-db::%posix-clones-files-p)
                         (constantly t))
                   (signals graph-db:disk-room-low-error
                     (%ck-call-with-room (1- (needed copy))
                                         (lambda () (%rst-open copy)))))
              (setf (fdefinition 'graph-db::%posix-clones-files-p) can))
            (is (equal before (%ck-print copy)))))
        ;; And enough where they are not.
        (unless (graph-db::%posix-clones-files-p)
          (with-rst-power-loss (copy root :damage #'%rst-tear)
            (multiple-value-bind (opened warnings)
                (%ck-call-with-room (1- (needed copy))
                                    (lambda () (%rst-open copy)))
              (declare (ignore opened))
              (is-true (%rst-restored warnings)))))))))

;;; A device's restore (GH #10121).

(test a-hub-s-replay-does-not-make-up-a-node
  "Only a device's replay reconciles: nothing takes a node out of a
hub's files without a record, and a record of one that is gone is
damage."
  (with-temp-directory (dir)
    (%rst-hub-reset)
    (let* ((root (namestring dir))
           (g (apply #'make-graph *pv-graph-name* root (%rst-hub-keys)))
           (made nil))
      (unwind-protect
           (let ((*graph* g))
             (setf made (id (with-transaction ()
                              (make-pv-doc :title "t"
                                           :embedding (pv-vec 1 0)))))
             (with-transaction ()
               (let ((copy (copy (lookup-vertex made))))
                 (setf (slot-value copy 'title) "u")
                 (save copy)))
             (graph-db::with-pull-lock (g)
               (graph-db::peer-purge-node g (lookup-vertex made)))
             (is (null (lookup-vertex made))))
        (close-graph g :snapshot-p nil))
      (leave-last-commit-to-replay g)
      (unwind-protect
           (signals graph-db::nonexistent-key-error
             (apply #'open-graph *pv-graph-name* root (%rst-hub-keys)))
        (%rst-hub-reset)))))

(defun %rst-device-keys ()
  (list :peer-role :device :origin-id (id16 3) :peer-host "localhost"
        :replication-port 0 :buffer-pool-size 1000))

(defun %rst-close-named (name)
  "Close the store of the name NAME that is open, if one is."
  (let ((left (graph-db:lookup-graph name)))
    (when left
      (ignore-errors
       (graph-db::open-store-gate (graph-db::graph-gate left)))
      (ignore-errors (close-graph left :snapshot-p nil)))))

(defmacro with-rst-device ((g root &key (name '*pv-graph-name*))
                           &body body)
  "BODY with G and *GRAPH* a fresh device's store on disk at ROOT, of
the schema NAME, made in the boot boot-a, and *RST-LEFT* bound for
WITH-RST-POWER-LOSS."
  (let ((dir (gensym "DIR")) (left (gensym "LEFT")))
    `(with-cj-boot ("boot-a")
       (with-temp-directory (,left)
         (let ((*rst-left* (cons nil ,left)))
           (with-temp-directory (,dir)
             (%rst-close-named ,name)
             (let* ((,root (namestring ,dir))
                    (,g (apply #'make-graph ,name ,root
                               (%rst-device-keys))))
               (declare (ignorable ,root))
               (unwind-protect (let ((*graph* ,g)) ,@body)
                 (%rst-close-named ,name)
                 (collect-garbage)))))))))

(defun %rst-open-device (copy &optional (name *pv-graph-name*))
  "=> the device's store at COPY, opened to recover, and the warnings
of that open.  The store of that name that is open is closed first."
  (%rst-close-named name)
  (let ((warnings '()))
    (values
     (handler-bind ((warning (lambda (w)
                               (push w warnings)
                               (muffle-warning w))))
       (apply #'open-graph name copy :if-not-closed :recover
              (%rst-device-keys)))
     (reverse warnings))))

(defun %rst-retitle (id title)
  (with-transaction ()
    (let ((copy (copy (lookup-vertex id))))
      (setf (slot-value copy 'title) title)
      (save copy))))

(defun %rst-marks (copy)
  "Which of a restored device's two marks are in the directory COPY."
  (remove-if-not (lambda (name)
                   (probe-file (concatenate 'string copy name)))
                 '("pull-pending.dat" "resync-needed.dat")))

(defun %rst-zero-heap (copy)
  (%rst-zero (concatenate 'string copy "heap.dat") 0 (* 1024 1024)))

(test a-device-is-restored-and-keeps-its-own-ops
  (with-rst-device (g root)
    (let ((a (pv-ship g (gen-id) (pv-data "a" 1 0)))
          (b nil))
      (graph-db:checkpoint-graph g)
      ;; Two pulls that the restore loses, then two ops of its own.
      (setf b (pv-ship g (gen-id) (pv-data "b" 0 1)))
      (pv-edit g a (pv-data "a" 1 0) (pv-data "a2" 1 0))
      (with-transaction ()
        (make-pv-doc :title "mine" :embedding (pv-vec 1 1)))
      (%rst-retitle b "b-mine")
      (is (equal '("a2" "b-mine" "mine") (pv-titles g)))
      (with-rst-power-loss (copy root :damage #'%rst-zero-heap)
        (multiple-value-bind (again warnings) (%rst-open-device copy)
          (let ((*graph* again))
            (is-true (%rst-restored warnings))
            (is (equal '("a" "b-mine" "mine") (pv-titles again)))
            (is (= 2 (pv-unpushed again)))
            (is-true (member "resync-needed.dat" (%rst-marks copy)
                             :test #'string=))
            ;; The full sync's part, by hand.
            (pv-ship again a (pv-data "a2" 1 0))
            (is (equal '("a2" "b-mine" "mine") (pv-titles again)))))))))

(defun %rst-open-memory-device (copy)
  "=> the memory device at COPY, opened in the boot boot-b, and the
warnings of that open."
  (let ((warnings '()))
    (values
     (with-cj-boot ("boot-b")
       (handler-bind ((warning (lambda (w)
                                 (push w warnings)
                                 (muffle-warning w))))
         (pcd-memory-device #'graph-db::open-memory-graph copy)))
     (reverse warnings))))

(defmacro with-rst-memory-device ((g root) &body body)
  "BODY with G and *GRAPH* a fresh memory device at ROOT, made in the
boot boot-a.  BODY closes what it opens."
  (let ((dir (gensym "DIR")))
    `(with-cj-boot ("boot-a")
       (with-temp-directory (,dir)
         (let* ((,root (namestring ,dir))
                (,g (pcd-memory-device #'graph-db::make-memory-graph
                                       ,root)))
           (unwind-protect (let ((*graph* ,g)) ,@body)
             (ignore-errors (close-graph ,g :snapshot-p nil))))))))

(defun %rst-memory-device-tear (g)
  "=> a function that damages the files beside the image in a copy of
the memory device G's directory."
  (let ((segment (file-namestring
                  (graph-db::%segment-file g 'pv-doc 'embedding))))
    (lambda (copy)
      (%rst-cut (concatenate 'string copy "schema.dat"))
      (%rst-cut (concatenate 'string copy segment)))))

(test a-memory-device-s-files-beside-its-image-are-restored
  (with-rst-memory-device (g root)
    (let ((a (pv-ship g (gen-id) (pv-data "a" 1 0)))
          (b nil))
      (graph-db::checkpoint-memory-graph g)
      (with-transaction ()
        (make-pv-doc :title "mine" :embedding (pv-vec 1 1)))
      ;; This checkpoint's copy has no pull-pending.dat: the first
      ;; took the marker up.
      (graph-db::checkpoint-memory-graph g)
      (%rst-retitle a "a-mine")
      (setf b (pv-ship g (gen-id) (pv-data "b" 0 1)))
      (with-rst-copy (copy root)
        (funcall (%rst-memory-device-tear g) copy)
        (close-graph g :snapshot-p nil)
        (multiple-value-bind (again warnings)
            (%rst-open-memory-device copy)
          (unwind-protect
               (let ((*graph* again))
                 (is-true (%rst-restored warnings))
                 (is (equal '("a-mine" "mine") (pv-titles again)))
                 (is (null (lookup-vertex b)))
                 (is (equal '("pull-pending.dat" "resync-needed.dat")
                            (%rst-marks copy)))
                 (is (= 2 (pv-unpushed again))))
            (close-graph again :snapshot-p nil)))))))

;;; The marks survive a kill, and a cut restore.

(defun %rst-cut-device-restore (copy step &optional (name *pv-graph-name*))
  "Open the device's store at COPY, leaving its restore after STEP.
=> true when cut."
  (let ((cut nil))
    (catch 'rst-cut
      (let ((graph-db::*restore-cut*
              (lambda (at)
                (when (eql at step)
                  (setf cut t)
                  (throw 'rst-cut nil)))))
        (%rst-open-device copy name)))
    (%rst-close-named name)
    cut))

(defparameter *rst-both-marks* '("pull-pending.dat" "resync-needed.dat"))

(test a-restored-device-is-marked-by-the-open-after-a-kill
  (with-rst-device (g root)
    ;; Nodes of its own only before the checkpoint: its copy has no
    ;; pull-pending.dat, so the marks are this unit's or nobody's.
    (with-transaction ()
      (make-pv-doc :title "mine" :embedding (pv-vec 1 1)))
    (graph-db:checkpoint-graph g)
    (pv-ship g (gen-id) (pv-data "pulled" 0 1))
    ;; A kill after the restore's last step: whole, and not marked.
    (with-rst-power-loss (copy root :damage #'%rst-zero-heap)
      (is-true (%rst-cut-device-restore copy 4))
      (is (equal '() (%rst-marks copy)))
      (multiple-value-bind (again warnings) (%rst-open-device copy)
        (is-true (%rst-restored warnings))
        (is (equal *rst-both-marks* (%rst-marks copy)))
        (is (equal '("mine") (pv-titles again)))))
    ;; A power loss after its second step: restored again, and marked.
    (with-rst-power-loss (copy root :damage #'%rst-zero-heap)
      (is-true (%rst-cut-device-restore copy 2))
      (multiple-value-bind (again warnings) (%rst-open-device copy)
        (is-true (%rst-restored warnings))
        (is (equal *rst-both-marks* (%rst-marks copy)))
        (is (equal '("mine") (pv-titles again)))))))

(test a-restored-memory-device-is-marked-by-the-open-after-a-kill
  (with-rst-memory-device (g root)
    (with-transaction ()
      (make-pv-doc :title "mine" :embedding (pv-vec 1 1)))
    (graph-db::checkpoint-memory-graph g)
    (pv-ship g (gen-id) (pv-data "pulled" 0 1))
    (with-rst-copy (copy root)
      (funcall (%rst-memory-device-tear g) copy)
      (close-graph g :snapshot-p nil)
      (is-true (catch 'rst-cut
                 (let ((graph-db::*restore-cut*
                         (lambda (at)
                           (when (eql at 4)
                             (throw 'rst-cut t)))))
                   (%rst-open-memory-device copy)
                   nil)))
      (is (equal '() (%rst-marks copy)))
      (multiple-value-bind (again warnings)
          (%rst-open-memory-device copy)
        (unwind-protect
             (progn
               (is-true (%rst-restored warnings))
               (is (equal *rst-both-marks* (%rst-marks copy)))
               (is (equal '("mine") (pv-titles again))))
          (close-graph again :snapshot-p nil))))))

(test a-device-s-cut-restore-finished-in-another-role-is-marked
  "A restore that was cut has deleted the store's files: whoever opens
it next finishes it, and marks what is a device's."
  (with-rst-device (g root)
    ;; It pulled before its checkpoint and has no op of its own: an
    ;; open in another role refuses a peer's op to finish (GH #10115).
    (pv-ship g (gen-id) (pv-data "pulled" 0 1))
    (graph-db:checkpoint-graph g)
    (with-rst-power-loss (copy root :damage #'%rst-zero-heap)
      (is-true (%rst-cut-device-restore copy 2))
      (let ((plain (handler-bind ((warning #'muffle-warning))
                     (open-graph *pv-graph-name* copy
                                 :buffer-pool-size 1000
                                 :if-not-closed :recover))))
        (close-graph plain :snapshot-p nil))
      (is (equal *rst-both-marks* (%rst-marks copy))))))

(test a-restored-device-stays-marked-across-a-clean-close
  (with-rst-device (g root)
    (with-transaction ()
      (make-pv-doc :title "mine" :embedding (pv-vec 1 1)))
    (graph-db:checkpoint-graph g)
    (pv-ship g (gen-id) (pv-data "pulled" 0 1))
    (with-rst-power-loss (copy root :damage #'%rst-zero-heap)
      (close-graph (%rst-open-device copy) :snapshot-p nil)
      ;; The close took the pull's marker up, and not the sync's.
      (is (equal '("resync-needed.dat") (%rst-marks copy)))
      (let ((third (apply #'open-graph *pv-graph-name* copy
                          (%rst-device-keys))))
        (unwind-protect
             (is-true (probe-file
                       (graph-db::peer-resync-needed-file third)))
          (close-graph third :snapshot-p nil))))))

;;; A node that was there at the checkpoint, changed by a lost pull,
;;; then edited by the device: its indexes are built again.

(defun %rst-ship-as-hub (g class id data)
  "Apply the vertex ID of CLASS with DATA, an alist, as the hub ships
it."
  (let ((n (graph-db::%make-vertex
            :class class :id id :revision 0
            :type-id (graph-db::node-type-id
                      (graph-db::lookup-node-type-by-name
                       class :vertex :graph g)))))
    (setf (graph-db::data n) data)
    (graph-db::apply-peer-create-writes
     g 7777 (list (make-instance 'graph-db::tx-create :node n))
     *pu-hub-origin*)
    id))

(test a-restored-device-s-indexes-are-built-again
  (with-rst-device (g root :name *pu-graph-name*)
    (let ((mine (id (with-transaction ()
                      (make-pu-user :code "c1" :email "v1")))))
      ;; No pull before it: its copy has no pull-pending.dat.
      (graph-db:checkpoint-graph g)
      ;; The hub's edit of the node, which the restore loses.
      (%rst-ship-as-hub g 'pu-user mine
                        (list (cons :code "c1") (cons :email "v2")))
      (with-transaction ()
        (let ((copy (copy (lookup-vertex mine))))
          (setf (pu-email copy) "v3")
          (save copy)))
      (with-rst-power-loss (copy root :damage #'%rst-zero-heap)
        (multiple-value-bind (again warnings)
            (%rst-open-device copy *pu-graph-name*)
          (let ((*graph* again))
            (is-true (%rst-restored warnings))
            (is (equal "v3" (pu-email (lookup-vertex mine))))
            ;; The checkpoint's value is free, the replayed one held.
            (finishes (with-transaction ()
                        (make-pu-user :code "c2" :email "v1")))
            (signals graph-db:unique-constraint-violation
              (with-transaction ()
                (make-pu-user :code "c3" :email "v3")))))))))

;;; The push after a restore: the push-ack goes back, and the log may
;;; begin above it.

(test a-restored-device-pushes-from-where-its-log-begins
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-rst-device (g root)
      (flet ((own (n)
               (dotimes (i n)
                 (with-transaction ()
                   (make-pv-doc :title (format nil "t~D" i)
                                :embedding (pv-vec 1 0))))))
        (own 40)
        (let ((acked (graph-db::commit-log-highest-id
                      (graph-db::commit-log g))))
          ;; Its copy holds the push-ack of before any ack.
          (graph-db:checkpoint-graph g)
          (graph-db::persist-peer-push-ack acked g)
          (own 3)
          (graph-db::retire-log g)
          (is (plusp (graph-db::commit-log-starts-above
                      (graph-db::commit-log g)))
              "no segment went")
          (with-rst-power-loss (copy root :damage #'%rst-zero-heap)
            (multiple-value-bind (again warnings)
                (%rst-open-device copy)
              (is-true (%rst-restored warnings))
              (is (= 0 (graph-db::load-peer-push-ack again)))
              (is (plusp (graph-db::commit-log-starts-above
                          (graph-db::commit-log again))))
              (let ((n (pv-unpushed again)))
                (is (= n (count-if #'third (%pf-ops again))))
                (is (<= 3 n 42))))))))))

;;; An edge whose end a lost pull brought, under a view that reads the
;;; end: the engine stands the dangling edge, and so must the view.

(defparameter *rst-view-graph-name* :graph-db-rst-view-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *rst-view-graph-name* graph-db::*schema-node-metadata*)
        nil))

(def-vertex rv-doc ()
  ((title))
  :graph-db-rst-view-test)

(def-edge rv-cites ()
  ((note))
  :graph-db-rst-view-test)

;; What the view's function yielded, newest first.
(defvar *rst-rv-yielded* '())

;; True to have the view's function signal.
(defvar *rst-rv-fail* nil)

(defun %rst-rv-keys (g &rest keys)
  (apply #'map-view
         (lambda (key id value)
           (declare (ignore id value))
           key)
         'rv-cites 'rv-end-title :graph g :collect-p t keys))

(test a-view-over-an-edge-whose-end-is-gone-is-built
  "A reader leaves out an edge whose end is not there, and the view's
function is called on it all the same: it must stand the missing end."
  (with-rst-device (g root :name *rst-view-graph-name*)
    ;; In the store once it is made (GH #10126).
    (def-view rv-end-title :lessp (rv-cites :graph-db-rst-view-test)
      (:map
       (lambda (edge)
         (when *rst-rv-fail*
           (error "the view's function fails"))
         (let* ((end (lookup-vertex (to edge)))
                (key (if end (slot-value end 'title) "gone")))
           (push key *rst-rv-yielded*)
           (yield key nil)))))
    (let ((mine (with-transaction () (make-rv-doc :title "mine"))))
      (graph-db:checkpoint-graph g)
      (let ((pulled (%rst-ship-as-hub g 'rv-doc (gen-id)
                                      (list (cons :title "pulled")))))
        (with-transaction ()
          (make-rv-cites :from mine :to (lookup-vertex pulled)
                         :note "n"))
        (is (equal '("pulled") (%rst-rv-keys g)))
        (with-rst-power-loss (copy root :damage #'%rst-zero-heap)
          (setf *rst-rv-yielded* '())
          (multiple-value-bind (again warnings)
              (%rst-open-device copy *rst-view-graph-name*)
            (let ((*graph* again))
              (is-true (%rst-restored warnings))
              (is (null (lookup-vertex pulled)))
              (is-true (member "gone" *rst-rv-yielded* :test #'string=))
              (is (equal '() (%rst-rv-keys again)))
              ;; The full sync ships the end again, and at its end the
              ;; view is built once more: it had left the edge out.
              (%rst-ship-as-hub again 'rv-doc pulled
                                (list (cons :title "pulled")))
              ;; A view's function that signals does not fail the
              ;; sync: the mark stays, for a full sync to come again.
              (let ((*rst-rv-fail* t))
                (is (null (graph-db::finish-lost-pull-resync again))))
              (is-true (member "resync-needed.dat" (%rst-marks copy)
                               :test #'string=))
              (is-true (graph-db::finish-lost-pull-resync again))
              (is (equal '("pulled") (%rst-rv-keys again)))
              (is (equal '("pull-pending.dat")
                         (%rst-marks copy))))))))))

(test an-edge-to-a-lost-pull-s-node-is-found-by-its-vector-after-the-sync
  (with-rst-device (g root)
    (let ((mine (with-transaction ()
                  (make-pv-doc :title "mine" :embedding (pv-vec 1 0))))
          (edge nil))
      (graph-db:checkpoint-graph g)
      (let ((pulled (pv-ship g (gen-id) (pv-data "pulled" 0 1))))
        (setf edge (id (with-transaction ()
                         (make-pv-cites :from mine
                                        :to (lookup-vertex pulled)
                                        :embedding (pv-vec 0.5 0.5)))))
        (with-rst-power-loss (copy root :damage #'%rst-zero-heap)
          (multiple-value-bind (again warnings) (%rst-open-device copy)
            (let ((*graph* again))
              (is-true (%rst-restored warnings))
              (pv-ship again pulled (pv-data "pulled" 0 1))
              (graph-db::finish-lost-pull-resync again)
              (is (equalp (list edge)
                          (pv-hits again (pv-vec 0.5 0.5)
                                   'pv-cites))))))))))

(test a-store-marked-for-a-full-sync-reads-as-a-device-s
  "Restored from a checkpoint older than its first pull and closed
cleanly, a device's store has no other file that says so."
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (is-false (graph-db::%device-store-p root))
      (graph-db::%touch-file
       (concatenate 'string root "resync-needed.dat"))
      (is-true (graph-db::%device-store-p root)))))
