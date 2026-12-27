;;;; tests/count-journal-tests.lisp -- the count journal (GH #521).
;;;; Design: docs/superpowers/specs/2026-12-03-count-replay-design.md.

(in-package #:graph-db/test)

(def-suite count-journal-suite
  :description "Count indexes after a replayed transaction."
  :in graph-db-suite)

(in-suite count-journal-suite)

;;; The schema is count-index-tests': IX-CLAIM with count declarations
;;; on (ns key), with a CURRENT-P, on (rel) and on (ns).

(defun %cj-call-with-boot (identity thunk)
  "Run THUNK with BOOT-IDENTITY answering IDENTITY."
  (let ((orig (fdefinition 'graph-db::boot-identity)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::boot-identity)
                 (lambda () identity))
           (funcall thunk))
      (setf (fdefinition 'graph-db::boot-identity) orig))))

(defmacro with-cj-boot ((identity) &body body)
  "BODY on a machine whose boot identity is IDENTITY, so a test does
not depend on the host having one."
  `(%cj-call-with-boot ,identity (lambda () ,@body)))

(defparameter *cj-master*
  '(:master-p t :replication-port 0 :replication-key "k")
  "For a store that keeps a log file for each commit, as an engine
before the commit log made a master (GH #10077, #10078): made and opened
under GRAPH-DB::*COMMITS-TO-FILES-P*.")

(defun %cj-open (path &rest args)
  "Open the store at PATH, recovering if it was not closed."
  (apply #'open-graph *ix-graph-name* path :buffer-pool-size 1000
                                           :if-not-closed :recover
                                           args))

(defun %cj-open-master (path)
  (let ((graph-db::*commits-to-files-p* t))
    (apply #'%cj-open path *cj-master*)))

(defun %cj-seed ()
  "Three claims in one committed transaction.  => the ids of the two
the transaction in doubt deletes and updates."
  (let (gone changed)
    (with-transaction ()
      (setf gone (id (make-ix-claim :ns "ops" :key "e1" :rel "at"))
            changed (id (make-ix-claim :ns "ops" :key "e2" :rel "at")))
      (make-ix-claim :ns "dev" :key "e1" :rel "dead"))
    (list gone changed)))

(defun %cj-doubtful-writes (ids)
  "The transaction in doubt: three creates, an update that flips
CURRENT-P and moves a claim between two (rel) keys, and a delete.  Its
writes share keys, so a key's plan is the sum of several."
  (destructuring-bind (gone changed) ids
    (make-ix-claim :ns "ops" :key "e3" :rel "at")
    (make-ix-claim :ns "ops" :key "e4" :rel "dead")
    (let ((copy (copy (lookup-vertex changed))))
      (setf (ix-rel copy) "dead")
      (save copy))
    (mark-deleted (lookup-vertex gone))
    (make-ix-claim :ns "new" :key "e1" :rel "at")))

(defun %cj-stop-at (point thunk)
  "Run THUNK, left by a THROW when an apply's count work reaches POINT
(*COUNT-PASS-HOOK*'s points; :HEAP is after the heap apply, before any
index).  A throw, not an error: no handler may absorb it.  A POINT of
NIL just runs THUNK.  => true when THUNK was stopped."
  (let ((stopped t))
    (catch 'cj-stop
      (case point
        ((nil) (funcall thunk))
        (:heap
         (unwind-protect
              (progn
                (setf graph-db::*after-apply-tx-writes-hook*
                      (lambda () (throw 'cj-stop nil)))
                (funcall thunk))
           (setf graph-db::*after-apply-tx-writes-hook* nil)))
        (t
         (let ((graph-db::*count-pass-hook*
                 (lambda (reached)
                   (when (equal reached point)
                     (throw 'cj-stop nil)))))
           (funcall thunk))))
      (setf stopped nil))
    stopped))

(defun %cj-log-files (g type)
  (directory (make-pathname
              :name :wild :type type
              :defaults (graph-db::persistent-transaction-directory g))))

(defun %cj-stopped-store (path point &key older-file
                                       (name *ix-graph-name*)
                                       make-args after-stop)
  "A closed store at PATH whose last transaction, %CJ-DOUBTFUL-WRITES,
was stopped at POINT with its log file, or its record in the commit
log, left for the next open; NIL as POINT commits it.  With OLDER-FILE
the store is a master, and a finished transaction's file is left beside
the other.  AFTER-STOP is called with the graph before it is closed.
=> true when the transaction was stopped."
  (let ((g (let ((graph-db::*commits-to-files-p* (and older-file t)))
             (apply #'make-graph name path :buffer-pool-size 1000
                    (append make-args (and older-file *cj-master*)))))
        stopped)
    (unwind-protect
         (let ((*graph* g))
           (let ((ids (%cj-seed)))
             (when older-file
               (let ((graph-db::*delete-committed-transaction-files*
                       nil))
                 (with-transaction ()
                   (make-ix-claim :ns "old" :key "e9" :rel "at"))))
             (setf stopped
                   (%cj-stop-at point
                                (lambda ()
                                  (with-transaction ()
                                    (%cj-doubtful-writes ids)))))
             (when after-stop
               (funcall after-stop g))))
      (close-graph g :snapshot-p nil))
    (when older-file
      (let ((files (%cj-log-files g "committed")))
        (assert (= 1 (length files)))
        (rename-file (first files)
                     (make-pathname :type "txn"
                                    :defaults (first files)))))
    stopped))

(defun %cj-points ()
  "Every point the count work of %CJ-DOUBTFUL-WRITES' commit passes,
in order."
  (let ((points '()))
    (with-temp-directory (dir)
      (let ((graph-db::*count-pass-hook*
              (lambda (point) (push point points))))
        (%cj-stopped-store (namestring dir) nil))
      (collect-garbage))
    ;; The seed's commit passes them too: keep the last run.
    (let ((all (nreverse points)))
      (subseq all (position :before-journal all :from-end t)))))

(defun %cj-dump (g)
  "Every entry of G's three count maps, at every depth."
  (loop for (slots . depths) in '(((ns key) 1 2) ((rel) 1) ((ns) 1))
        append (loop for depth in depths
                     collect (list slots depth
                                   (%entries g slots :depth depth)))))

(defun %cj-recover (path &key (open #'%cj-open))
  "Open the store at PATH with OPEN.  => what its count maps hold, what
a scan of its nodes then builds, how many maps the open built by scan,
and whether it left the maps marked stale."
  (let (g dump truth stale builds)
    (setf builds (%count-builds (lambda () (setf g (funcall open path)))))
    (unwind-protect
         (let ((*graph* g))
           (setf stale (graph-db::count-indexes-stale-p g)
                 dump (%cj-dump g))
           (graph-db::rebuild-count-indexes g)
           (setf truth (%cj-dump g)))
      (close-graph g :snapshot-p nil)
      (collect-garbage))
    (values dump truth builds stale)))

(defun %cj-committed-dump (&key older-file)
  "What a scan builds on a store where the transaction in doubt simply
committed: the answer every recovery below must reach."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%cj-stopped-store path nil :older-file older-file)
      (when older-file
        ;; Its file was a finished transaction's all along.
        (let ((g (%cj-open-master path)))
          (close-graph g :snapshot-p nil)))
      (nth-value 1 (%cj-recover path
                                :open (if older-file
                                          #'%cj-open-master
                                          #'%cj-open))))))

(defun %cj-is-settled (path expected what &key (scans 0)
                                              (open #'%cj-open))
  "The checks every recovery ends in: the maps hold EXPECTED, which is
what a scan builds, and the open, by OPEN, built SCANS maps by scan
(:SOME for one or more)."
  (multiple-value-bind (dump truth builds stale)
      (%cj-recover path :open open)
    (is (equal truth dump) "~A: the maps are what a scan builds" what)
    (is (equal expected dump) "~A: every write is counted once" what)
    (is-false stale "~A: the maps are not left stale" what)
    (if (eq scans :some)
        (is (plusp builds) "~A: the open rebuilt by scan" what)
        (is (= scans builds) "~A: ~D maps built by scan" what builds))))

(test the-doubtful-transaction-plans-several-keys
  "Sanity for the tests below: the commit records its plan before it
sets a key, and sets several."
  (with-cj-boot ("boot-a")
    (let ((points (%cj-points)))
      (is (equal '(:before-journal :journal-cleared
                   :journal-half-written :journal-written)
                 (subseq points 0 4)))
      (is (eq :after-sets (car (last points))))
      (is (>= (count-if #'integerp points) 8)
          "~D keys set" (count-if #'integerp points)))))

(test a-commit-stopped-at-any-point-is-finished-by-the-replay
  "Design section 5, every stopping point: before the journal, inside
it, after the heap apply, after each key set and after the last.  The
replay leaves the maps as a scan builds them, without a scan."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump)))
      (dolist (point (cons :heap (%cj-points)))
        (with-temp-directory (dir)
          (let ((path (namestring dir)))
            (is-true (%cj-stopped-store path point)
                     "the commit was stopped at ~S" point)
            (%cj-is-settled path expected
                            (format nil "stopped at ~S" point))))))))

(test a-recovery-stopped-at-any-point-is-finished-by-the-next
  "Design section 5, a second crash: the recovery's own count work
stopped at each point, where the first stop left a plan to set again
(1) and where it left none (:BEFORE-JOURNAL)."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump))
          (points (%cj-points))
          (stops 0))
      (dolist (first '(1 :before-journal))
        (dolist (second points)
          (with-temp-directory (dir)
            (let ((path (namestring dir)))
              (%cj-stopped-store path first)
              (when (%cj-stop-at
                     second
                     (lambda ()
                       (close-graph (%cj-open path) :snapshot-p nil)))
                (incf stops))
              (collect-garbage)
              (%cj-is-settled path expected
                              (format nil "~S, then the recovery at ~S"
                                      first second))))))
      (is (> stops (length points))
          "recoveries were stopped in both cases: ~D" stops))))

(test an-older-finished-file-is-not-counted-again
  "Design section 5, two files: a finished transaction's log file
beside the one in doubt.  Only the newest can be in doubt."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump :older-file t)))
      (dolist (point '(:before-journal :journal-cleared
                       :journal-half-written 1 :after-sets))
        (with-temp-directory (dir)
          (let ((path (namestring dir)))
            (%cj-stopped-store path point :older-file t)
            (%cj-is-settled path expected
                            (format nil "two files, ~S" point)
                            :open #'%cj-open-master)))))))

(test a-finished-file-older-than-the-record-is-not-counted-again
  "Design C3: the only log file is a finished transaction's, and the
journal records a later one, whose own file is gone."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump :older-file t)))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (%cj-stopped-store path nil :older-file t)
          (%cj-is-settled path expected "an older file alone"
                          :open #'%cj-open-master))))))

(defun %cj-journal-file (path)
  (merge-pathnames "count-journal.dat" (pathname path)))

(test a-store-with-no-journal-is-rebuilt-by-scan
  "Design C4: a store last written by an engine that kept no journal."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump)))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (%cj-stopped-store path 1)
          (delete-file (%cj-journal-file path))
          (%cj-is-settled path expected "no journal" :scans :some))))))

(test a-plan-too-large-to-record-is-rebuilt-by-scan
  "Design C2 and C4: the record says only that the plan did not fit."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump)))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (let ((graph-db::*count-journal-capacity* 8))
            (%cj-stopped-store path 1))
          (%cj-is-settled path expected "too large" :scans :some))))))

(test a-journal-from-another-boot-is-not-believed
  "Design C7: after the machine has booted again, or where it has no
boot identity, the counts are rebuilt by scan."
  (let ((expected (with-cj-boot ("boot-a") (%cj-committed-dump))))
    (dolist (now '("boot-b" nil))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (with-cj-boot ("boot-a") (%cj-stopped-store path 1))
          (with-cj-boot (now)
            (%cj-is-settled path expected
                            (format nil "booted as ~S" now)
                            :scans :some)))))
    ;; No identity when the journal was written, the same none after.
    (with-temp-directory (dir)
      (let ((path (namestring dir)))
        (with-cj-boot (nil)
          (%cj-stopped-store path 1)
          (%cj-is-settled path expected "never an identity"
                          :scans :some))))))

(defun %cj-header-boot-identity (path)
  "The boot identity in the journal file's header at PATH, or NIL."
  (with-open-file (in (%cj-journal-file path)
                      :element-type '(unsigned-byte 8))
    (let ((header (make-array 96 :element-type '(unsigned-byte 8))))
      (read-sequence header in)
      (let ((n (aref header 3)))
        (and (plusp n)
             (map 'string #'code-char (subseq header 32 (+ 32 n))))))))

(test an-interrupted-scan-is-still-owed
  "Design C8 and C7: a recovery that scans is stopped after the replay
has consumed the log file and before the scan completes.  The next
open has no log file, scans all the same, and until an open completes
the header keeps the boot identity it had."
  (let ((expected (with-cj-boot ("boot-a") (%cj-committed-dump)))
        (orig (fdefinition 'graph-db::%begin-count-build)))
    (with-temp-directory (dir)
      (let ((path (namestring dir)))
        (with-cj-boot ("boot-a") (%cj-stopped-store path 1))
        (with-cj-boot ("boot-b")
          (unwind-protect
               (progn
                 (setf (fdefinition
                        'graph-db::%begin-count-build)
                       (lambda (g spec)
                         (declare (ignore g spec))
                         (throw 'cj-stop nil)))
                 (catch 'cj-stop
                   (close-graph (%cj-open path) :snapshot-p nil)
                   (fail "the scan was not reached")))
            (setf (fdefinition 'graph-db::%begin-count-build)
                  orig))
          (collect-garbage)
          (is (equal "boot-a" (%cj-header-boot-identity path))
              "an open that did not complete left the header alone")
          (is (null (directory
                     (merge-pathnames "tx/*.txn" (pathname path))))
              "sanity: the replay consumed the log file")
          (%cj-is-settled path expected "after an interrupted scan"
                          :scans :some)
          (is (equal "boot-b" (%cj-header-boot-identity path))
              "an open that completed wrote its boot identity")
          (%cj-is-settled path expected "the scan is owed no more"))))))

(test an-open-and-a-stopped-open-leave-no-journal-fd
  "The journal is a mapping and an fd: a close gives it back, and so
does an open that is abandoned part-way."
  ;; %OH-FD-COUNT reads /proc/self/fd (open-hygiene-tests).
  #-linux (skip "fd counting is Linux-only")
  #+linux
  (with-cj-boot ("boot-a")
    (with-temp-directory (dir)
      (let ((path (namestring dir)))
        (%cj-stopped-store path 1)
        (collect-garbage)
        (let ((before (%oh-fd-count)))
          (is-true (%cj-stop-at
                    1 (lambda ()
                        (close-graph (%cj-open path)
                                     :snapshot-p nil)))
                   "the recovery was stopped")
          (collect-garbage)
          (is (= before (%oh-fd-count)) "after a stopped open")
          (close-graph (%cj-open path) :snapshot-p nil)
          (collect-garbage)
          (is (= before (%oh-fd-count)) "after a close"))))))

(defun %cj-poke-journal (path offset bytes)
  "Overwrite the journal file at PATH from OFFSET with BYTES."
  (with-open-file (out (%cj-journal-file path)
                       :direction :output :if-exists :overwrite
                       :element-type '(unsigned-byte 8))
    (file-position out offset)
    (write-sequence bytes out)))

(test a-journal-that-cannot-be-used-is-rebuilt-by-scan
  "Design C4: a header of another format, a record that does not read
back, and a recorded pair that cannot be set again.  Each ends in a
scan, never in a refused open or a guess."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump)))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (%cj-stopped-store path 1)
          (%cj-poke-journal path 0 #(2))
          (%cj-is-settled path expected "another format"
                          :scans :some)))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (%cj-stopped-store path 1)
          (%cj-poke-journal path 96 (make-array 64 :initial-element 255))
          (%cj-is-settled path expected "an unreadable record"
                          :scans :some)))
      (with-temp-directory (dir)
        (let ((path (namestring dir))
              (orig (fdefinition 'graph-db::%count-set-again)))
          (%cj-stopped-store path 1)
          (unwind-protect
               (progn
                 (setf (fdefinition 'graph-db::%count-set-again)
                       (lambda (&rest args)
                         (declare (ignore args))
                         (error "a pair that cannot be set")))
                 (%cj-is-settled path expected "a failed set"
                                 :scans :some))
            (setf (fdefinition 'graph-db::%count-set-again) orig)))))))

(test a-planned-key-whose-map-is-gone-is-left-to-the-scan
  "Design section 3: a declaration withdrawn between the crash and the
open.  Its planned keys are skipped and the other maps set again; the
map is built by scan once it is declared again."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump)))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (%cj-stopped-store path 1)
          (undef-count-index ix-claim :graph-db-index-test
                             :name ix-count-rel)
          (unwind-protect
               (let (g)
                 (is (zerop (%count-builds
                             (lambda () (setf g (%cj-open path)))))
                     "the other maps were set again, not scanned")
                 (unwind-protect
                      (let ((*graph* g))
                        (is (equal (second expected)
                                   (list '(ns key) 2
                                         (%entries g '(ns key)
                                                   :depth 2)))))
                   (close-graph g :snapshot-p nil)))
            (def-count-index ix-claim (rel) :graph-db-index-test
              :name ix-count-rel))
          (collect-garbage)
          (multiple-value-bind (dump truth) (%cj-recover path)
            (is (equal truth dump))
            (is (equal expected dump))))))))

(test a-peer-graph-keeps-the-scan
  "Design C4: a graph with a peer role records no plan, and a replay
on it rebuilds the counts by scan as before."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump))
          (peer (list :peer-role :device
                      :origin-id (id16 3)
                      :peer-host "localhost" :replication-port 0)))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (is-true (%cj-stopped-store path :heap :make-args peer))
          (multiple-value-bind (dump truth builds)
              (%cj-recover
               path
               :open (lambda (path)
                       (apply #'open-graph *ix-graph-name* path
                              :buffer-pool-size 1000
                              :if-not-closed :recover peer)))
            (is (equal truth dump))
            (is (equal expected dump))
            (is (plusp builds) "the open rebuilt by scan")))))))

(test this-machine-has-a-boot-identity
  "Design C7: on Linux and macOS BOOT-IDENTITY reads one, the same
each time; anywhere it answers a string or NIL and never signals."
  (let ((identity (graph-db::boot-identity)))
    (is (or (null identity) (stringp identity)))
    (is (equal identity (graph-db::boot-identity)))
    #+(or linux darwin)
    (is (and (stringp identity) (<= 16 (length identity) 63))
        "~S" identity)))


(test a-root-file-that-fails-part-way-is-rebuilt-whole
  "Spec section 2.4 of the count index, kept: a root file whose
records cannot all be reopened is not half believed.  Every map is
rebuilt by scan, the reopened ones too."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump)))
      (with-temp-directory (dir)
        (let* ((path (namestring dir))
               (file (merge-pathnames "count-indexes.dat"
                                      (pathname path))))
          (%cj-stopped-store path nil)
          ;; The last record names a backend there is none of: it
          ;; reads as declared, and fails when its turn to reopen
          ;; comes, after the other two.
          (let* ((records (cl-store:restore file))
                 (last-one (copy-list (car (last records)))))
            (is (= 3 (length records)) "sanity: three maps")
            (setf (fourth last-one) :no-such-backend)
            (cl-store:store (append (butlast records) (list last-one))
                            file))
          (multiple-value-bind (dump truth builds) (%cj-recover path)
            (is (equal truth dump))
            (is (equal expected dump))
            (is (= 3 builds) "all three maps, ~D built" builds)))))))

(test a-declaration-with-no-map-costs-its-own-scan-only
  "A count index declared between the crash and the open has no map.
The replay plans for it, finds none and marks the maps stale; the
open builds that one map from the replayed nodes, leaves the others
as the journal set them, and clears the mark."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump)))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (%cj-stopped-store path :before-journal)
          (def-count-index ix-claim (key) :graph-db-index-test
            :name ix-count-cj-key)
          (unwind-protect
               (let (g)
                 (is (= 1 (%count-builds
                           (lambda () (setf g (%cj-open path)))))
                     "only the new map is built")
                 (unwind-protect
                      (let ((*graph* g))
                        (is-false (graph-db::count-indexes-stale-p g))
                        (is (equal expected (%cj-dump g)))
                        (let ((held (%entries g '(key))))
                          (is (= 5 (reduce #'+ held :key #'second))
                              "the new map counts the replayed claims")
                          (graph-db::rebuild-count-indexes g)
                          (is (equal held (%entries g '(key))))))
                   (close-graph g :snapshot-p nil)))
            (undef-count-index ix-claim :graph-db-index-test
                               :name ix-count-cj-key))
          (collect-garbage))))))

;;; A kill inside a skip-list splice.

#+sbcl
(defmacro with-cj-timeout ((seconds) &body body)
  "BODY, failing the test when it has not returned in SECONDS: what
these tests guard against is an endless wait."
  `(handler-case (sb-ext:with-timeout ,seconds ,@body)
     (sb-ext:timeout ()
       (fail "did not return within ~D s" ,seconds)
       nil)))
#-sbcl
(defmacro with-cj-timeout ((seconds) &body body)
  (declare (ignore seconds))
  `(progn ,@body))

(defun %cj-count-map (g slots)
  (graph-db::count-index-skip-list
   (graph-db::%require-count-index g 'ix-claim slots)))

(defun %cj-half-add (sl key value)
  "Leave KEY in the skip list SL as a killed ADD-TO-SKIP-LIST leaves
it: linked at the base level and never marked whole."
  (let* ((levels (graph-db::%sl-max-level sl))
         (preds (make-array levels))
         (succs (make-array levels)))
    (graph-db::%find-in-skip-list sl key preds succs)
    (let ((node (graph-db::make-skip-node sl key value 1)))
      (graph-db::set-node-pointer
       sl node 0 (graph-db::%sn-addr (aref succs 0)))
      (graph-db::set-node-pointer
       sl (aref preds 0) 0 (graph-db::%sn-addr node)))))

(defun %cj-half-remove (sl key)
  "Leave KEY in SL as a killed REMOVE-FROM-SKIP-LIST leaves it:
marked, and still linked."
  (graph-db::mark-node sl (graph-db::find-in-skip-list sl key)))

(test a-key-left-half-spliced-is-finished-by-the-replay
  "The kill landed inside a skip-list splice of a count key: an add
that linked the key and never marked it whole, or a remove that
marked it and never unlinked it.  The replay is the list's sole
writer, so the node is unlinked as a dead writer's and the key set
again (GH #527); no scan."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump)))
      (dolist (tear (list (lambda (g)
                            ;; A key the plan adds.
                            (%cj-half-add (%cj-count-map g '(ns key))
                                          '(2 "ops" "e3") '(1 . 1)))
                          (lambda (g)
                            ;; A key the plan changes.
                            (%cj-half-remove (%cj-count-map g '(ns key))
                                             '(1 "ops")))))
        (with-temp-directory (dir)
          (let ((path (namestring dir)))
            (is-true (%cj-stopped-store path :journal-written
                                        :after-stop tear))
            (with-cj-timeout (60)
              (%cj-is-settled path expected
                              "a half-spliced key"))))))))

(test a-b-plus-tree-count-map-keeps-the-scan
  "The journal is believed only for skip-list maps.  A store on the
B+ tree backend records its plan all the same and is rebuilt by scan
after a replay, as before."
  (with-cj-boot ("boot-a")
    (let ((expected (%cj-committed-dump)))
      (with-temp-directory (dir)
        (let ((path (namestring dir)))
          (is-true (%cj-stopped-store
                    path 1 :make-args '(:index-backend :bplus-tree)))
          (%cj-is-settled path expected "a B+ tree store"
                          :scans :some))))))
