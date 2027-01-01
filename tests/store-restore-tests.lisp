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
    (signals simple-error
      (graph-db::with-unlogged-change (g) (error "no")))
    (is (equal '(1 1) (%rst-counts root)))
    ;; And takes no checkpoint: the next one holds what it left.
    (is (null (%ck-names root)))))

(test a-counted-change-refuses-from-inside-a-write
  (with-ck-graph (g root)
    (signals graph-db:checkpoint-inside-write-error
      (graph-db::with-store-gate (g)
        (graph-db::with-unlogged-change (g) nil)))
    (is (equal '(0 0) (%rst-counts root)))))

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
          (is (equal '(3 3) (%rst-counts copy)))
          (is (equal '(("a" . 1)) (%ck-things *graph*))))))))

(test gate-holds-a-counted-change
  (dolist (memory '(nil t))
    (with-sg-graph (g :memory memory)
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
is now: what a kill, or a power loss, would leave."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (graph-db::%copy-directory-tree ,root ,dir)
       (let ((,copy (namestring ,dir)))
         ,@body))))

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
