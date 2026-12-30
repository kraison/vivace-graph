;;;; Store migration tests (#636, Task 1).

(in-package #:graph-db/test)

(def-suite store-migration-suite
  :description "Store migration step list, record, and migrate-store."
  :in graph-db-suite)

(in-suite store-migration-suite)

(defmacro with-sm-steps (names &body body)
  "BODY with an empty *STORE-MIGRATIONS* of its own, so steps declared
elsewhere in the image cannot change what it sees.  NAMES documents
the steps BODY declares."
  (declare (ignore names))
  `(let ((graph-db:*store-migrations* (make-hash-table :test 'equal)))
     ,@body))

(test sm-order-by-after-and-before
  "Three steps with AFTER and BEFORE order as declared; ties by name."
  (with-sm-steps '("sm-a" "sm-b" "sm-c" "sm-d")
    (def-store-migration "sm-c" :phase :before-serving
      :after '("sm-a") :pending-p (constantly nil) :run (constantly t))
    (def-store-migration "sm-b" :phase :before-serving
      :after '("sm-a") :before '("sm-c")
      :pending-p (constantly nil) :run (constantly t))
    (def-store-migration "sm-a" :phase :before-serving
      :pending-p (constantly nil) :run (constantly t))
    (def-store-migration "sm-d" :phase :before-serving
      :pending-p (constantly nil) :run (constantly t))
    (let ((names (mapcar #'graph-db::store-migration-name
                         (store-migration-order))))
      (is (equal '("sm-a" "sm-b" "sm-c" "sm-d") names)))))

(test sm-order-refuses-a-cycle
  "A cycle in AFTER/BEFORE signals STORE-MIGRATION-ORDER-ERROR :CYCLE."
  (with-sm-steps '("sm-c1" "sm-c2")
    (def-store-migration "sm-c1" :phase :before-serving
      :after '("sm-c2") :pending-p (constantly nil) :run (constantly t))
    (def-store-migration "sm-c2" :phase :before-serving
      :after '("sm-c1") :pending-p (constantly nil) :run (constantly t))
    (handler-case (progn (store-migration-order) (fail "Expected error"))
      (store-migration-order-error (e)
        (is (eq :cycle (store-migration-order-error-reason e)))))))

(test sm-order-refuses-a-missing-step
  "A missing dependency signals STORE-MIGRATION-ORDER-ERROR :MISSING-STEP."
  (with-sm-steps '("sm-m1")
    (def-store-migration "sm-m1" :phase :before-serving
      :after '("sm-nonexistent")
      :pending-p (constantly nil) :run (constantly t))
    (handler-case (progn (store-migration-order) (fail "Expected error"))
      (store-migration-order-error (e)
        (is (eq :missing-step (store-migration-order-error-reason e)))
        (is (equal "sm-nonexistent"
                   (store-migration-order-error-other e)))))))

(test sm-order-refuses-phase-order
  "A :before-serving step after :after-serving signals :PHASE."
  (with-sm-steps '("sm-p1" "sm-p2")
    (def-store-migration "sm-p1" :phase :after-serving
      :pending-p (constantly nil) :run (constantly t))
    (def-store-migration "sm-p2" :phase :before-serving
      :after '("sm-p1") :pending-p (constantly nil) :run (constantly t))
    (handler-case (progn (store-migration-order) (fail "Expected error"))
      (store-migration-order-error (e)
        (is (eq :phase (store-migration-order-error-reason e)))))))

(test sm-record-round-trip
  "Record write/read round-trips; missing reads empty; *PRINT-LENGTH* safe."
  (with-temp-directory (dir)
    (let ((empty (read-store-migration-record dir)))
      (is (equal '(:done () :in-progress nil) empty)))
    (let ((rec '(:done (("sm-1" :fingerprint (1 2 3 4)
                          :finished 3900000000 :epoch 5
                          :counts (:moved 10 :skipped 2))
                         ("sm-2" :fingerprint "v1"
                          :finished 3900000001 :epoch 6
                          :counts ()))
                 :in-progress nil)))
      (let ((*print-length* 2))
        (write-store-migration-record dir rec))
      (is (equal rec (read-store-migration-record dir))))))

(test sm-candidates-by-fingerprint
  "A done step is not a candidate; a changed fingerprint makes it one."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-fp")
      (let ((fp "v1"))
        (def-store-migration "sm-fp" :phase :before-serving
          :fingerprint (lambda () fp)
          :pending-p (constantly t) :run (constantly t))
        (is (= 1 (length (store-migration-candidates dir))))
        (write-store-migration-record
         dir '(:done (("sm-fp" :fingerprint "v1" :finished 1 :epoch 0
                       :counts ()))
               :in-progress nil))
        (is (null (store-migration-candidates dir)))
        (setf fp "v2")
        (is (= 1 (length (store-migration-candidates dir))))))))

(test sm-migrate-runs-in-order-and-records
  "Two steps run in order, record counts, and a second call runs none."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-r1" "sm-r2")
      (let ((ran nil))
        (def-store-migration "sm-r1" :phase :before-serving
          :pending-p (constantly t)
          :run (lambda (g &key limit)
                 (declare (ignore g limit))
                 (push "sm-r1" ran)
                 (values t '(:items 3))))
        (def-store-migration "sm-r2" :phase :before-serving
          :after '("sm-r1")
          :pending-p (constantly t)
          :run (lambda (g &key limit)
                 (declare (ignore g limit))
                 (push "sm-r2" ran)
                 (values t '(:items 5))))
        (let ((g (make-graph :sm-test-g1 (namestring dir))))
          (delete-file (merge-pathnames "migrations.sexp" dir))
          (unwind-protect
               (progn
                 (migrate-store g)
                 (is (equal '("sm-r1" "sm-r2") (nreverse ran)))
                 (let* ((rec (read-store-migration-record dir))
                        (done (getf rec :done)))
                   (is (= 2 (length done)))
                   (is (equal '(:items 3)
                              (getf (cdr (assoc "sm-r1" done :test #'equal))
                                    :counts)))
                   (is (equal '(:items 5)
                              (getf (cdr (assoc "sm-r2" done :test #'equal))
                                    :counts))))
                 (setf ran nil)
                 (migrate-store g)
                 (is (null ran)))
            (close-graph g)))))))

(test sm-step-with-no-work-is-recorded-not-run
  "A step whose PENDING-P is nil is recorded done without calling RUN."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-nw")
      (let ((ran nil))
        (def-store-migration "sm-nw" :phase :before-serving
          :pending-p (constantly nil)
          :run (lambda (g &key limit)
                 (declare (ignore g limit))
                 (setf ran t)
                 t))
        (let ((g (make-graph :sm-test-g2 (namestring dir))))
          (unwind-protect
               (progn
                 (migrate-store g)
                 (is (null ran))
                 (let ((done (getf (read-store-migration-record dir) :done)))
                   (is (assoc "sm-nw" done :test #'equal))))
            (close-graph g)))))))

(test sm-run-called-until-done
  "RUN returning nil twice then t is called three times with :LIMIT."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-loop")
      (let ((calls nil))
        (def-store-migration "sm-loop" :phase :before-serving
          :pending-p (constantly t)
          :run (lambda (g &key limit)
                 (declare (ignore g))
                 (push limit calls)
                 (>= (length calls) 3)))
        (let ((g (make-graph :sm-test-g3 (namestring dir))))
          (delete-file (merge-pathnames "migrations.sexp" dir))
          (unwind-protect
               (progn
                 (migrate-store g :limit 42)
                 (is (equal '(42 42 42) calls)))
            (close-graph g)))))))

(test sm-phase-before-serving-stops
  ":PHASE :BEFORE-SERVING leaves :AFTER-SERVING steps unrun."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-bs" "sm-as")
      (let ((ran nil))
        (def-store-migration "sm-bs" :phase :before-serving
          :pending-p (constantly t)
          :run (lambda (g &key limit)
                 (declare (ignore g limit))
                 (push "sm-bs" ran) t))
        (def-store-migration "sm-as" :phase :after-serving
          :pending-p (constantly t)
          :run (lambda (g &key limit)
                 (declare (ignore g limit))
                 (push "sm-as" ran) t))
        (let ((g (make-graph :sm-test-g4 (namestring dir))))
          (delete-file (merge-pathnames "migrations.sexp" dir))
          (unwind-protect
               (progn
                 (migrate-store g :phase :before-serving)
                 (is (equal '("sm-bs") ran))
                 (let ((done (getf (read-store-migration-record dir) :done)))
                   (is (assoc "sm-bs" done :test #'equal))
                   (is (null (assoc "sm-as" done :test #'equal)))))
            (close-graph g)))))))

(test sm-preflight-refuses
  "A preflight check that signals stops every step."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-pf")
      (let ((ran nil))
        (def-store-migration "sm-pf" :phase :before-serving
          :pending-p (constantly t)
          :run (lambda (g &key limit)
                 (declare (ignore g limit))
                 (setf ran t) t))
        (let* ((g (make-graph :sm-test-g5 (namestring dir)))
               (*store-migration-preflight-checks*
                 (list (lambda (graph)
                         (declare (ignore graph))
                         (error "preflight refused")))))
          (unwind-protect
               (progn
                 (signals error (migrate-store g))
                 (is (null ran)))
            (close-graph g)))))))

(test sm-step-error-names-the-step
  "A step error signals STORE-MIGRATION-FAILED and keeps earlier steps."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-ok" "sm-bad")
      (def-store-migration "sm-ok" :phase :before-serving
        :pending-p (constantly t)
        :run (lambda (g &key limit) (declare (ignore g limit)) t))
      (def-store-migration "sm-bad" :phase :before-serving
        :after '("sm-ok")
        :pending-p (constantly t)
        :run (lambda (g &key limit)
               (declare (ignore g limit))
               (error "boom")))
      (let ((g (make-graph :sm-test-g6 (namestring dir))))
        (delete-file (merge-pathnames "migrations.sexp" dir))
        (unwind-protect
             (progn
               (handler-case (progn (migrate-store g) (fail "Expected error"))
                 (store-migration-failed (e)
                   (is (equal "sm-bad" (store-migration-failed-step e)))
                   (is (typep (store-migration-failed-cause e) 'error))))
               (let ((done (getf (read-store-migration-record dir) :done)))
                 (is (assoc "sm-ok" done :test #'equal))
                 (is (null (assoc "sm-bad" done :test #'equal)))))
          (close-graph g))))))

(test sm-inside-a-transaction-refused
  "MIGRATE-STORE inside a transaction signals an error."
  (with-temp-directory (dir)
    (let ((g (make-graph :sm-test-g7 (namestring dir))))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction ()
               (signals error (migrate-store g))))
        (close-graph g)))))

(test sm-memory-graph-runs-nothing
  "MIGRATE-STORE on a memory graph returns empty record and runs nothing."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-mem")
      (let ((ran nil))
        (def-store-migration "sm-mem" :phase :before-serving
          :pending-p (constantly t)
          :run (lambda (g &key limit)
                 (declare (ignore g limit))
                 (setf ran t) t))
        (let ((g (graph-db::make-memory-graph :sm-test-g8 (namestring dir))))
          (unwind-protect
               (let ((rec (migrate-store g)))
                 (is (null ran))
                 (is (equal '(:done () :in-progress nil) rec)))
            (close-graph g)))))))

(test sm-counts-sum-across-calls
  "A RUN called twice records the sum of its two calls' counts."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-sum")
      (let ((calls 0))
        (def-store-migration "sm-sum" :phase :before-serving
          :pending-p (constantly t)
          :run (lambda (g &key limit)
                 (declare (ignore g limit))
                 (incf calls)
                 (values (= calls 2) (list :items (if (= calls 1) 2 3)
                                           :note "x"))))
        (let ((g (make-graph :sm-test-sum (namestring dir))))
          (delete-file (merge-pathnames "migrations.sexp" dir))
          (unwind-protect
               (progn
                 (migrate-store g)
                 (let ((done (getf (read-store-migration-record dir)
                                   :done)))
                   (is (= 5 (getf (getf (cdr (assoc "sm-sum" done
                                                    :test #'equal))
                                        :counts)
                                  :items)))))
            (close-graph g)))))))

(test sm-run-keeps-its-default-limit
  "Without :LIMIT, MIGRATE-STORE passes none and a RUN keeps its own."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-default")
      (let ((seen :unset))
        (def-store-migration "sm-default" :phase :before-serving
          :pending-p (constantly t)
          :run (lambda (g &key (limit 7))
                 (declare (ignore g))
                 (setf seen limit)
                 t))
        (let ((g (make-graph :sm-test-default (namestring dir))))
          (delete-file (merge-pathnames "migrations.sexp" dir))
          (unwind-protect
               (progn
                 (migrate-store g)
                 (is (eql 7 seen)))
            (close-graph g)))))))

(test sm-pending-store-migrations-filters
  "PENDING-STORE-MIGRATIONS: candidates whose PENDING-P is true, in
order, restricted by :PHASE."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-pa" "sm-pb" "sm-pc")
      (def-store-migration "sm-pa" :phase :before-serving
        :pending-p (constantly t) :run (constantly t))
      (def-store-migration "sm-pb" :phase :before-serving
        :pending-p (constantly nil) :run (constantly t))
      (def-store-migration "sm-pc" :phase :after-serving
        :pending-p (constantly t) :run (constantly t))
      (let ((g (make-graph :sm-test-pending (namestring dir))))
        (delete-file (merge-pathnames "migrations.sexp" dir))
        (unwind-protect
             (flet ((names (steps)
                      (mapcar #'graph-db::store-migration-name steps)))
               (is (equal '("sm-pa" "sm-pc")
                          (names (pending-store-migrations g))))
               (is (equal '("sm-pa")
                          (names (pending-store-migrations
                                  g :phase :before-serving))))
               (is (equal '("sm-pc")
                          (names (pending-store-migrations
                                  g :phase :after-serving)))))
          (close-graph g))))))

(def-vertex sm-item ()
  ((label :type string :initarg :label))
  nil)

(defun %sm-item-count (g)
  (let ((n 0))
    (map-vertices (lambda (v) (declare (ignore v)) (incf n))
                  g :vertex-type 'sm-item)
    n))

(defun %sm-add-item (g label)
  (with-transaction (:graph g)
    (make-sm-item :graph g :label label)))

(defun %sm-define-item-step (name &key run)
  (def-store-migration name :phase :before-serving
    :pending-p (lambda (g) (plusp (%sm-item-count g)))
    :run (or run (lambda (g &key limit)
                   (declare (ignore g limit))
                   (values t '(:items 1))))))

(defun %sm-file-bytes (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length in)
                           :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(test sm-open-with-no-work-writes-nothing
  "Plain OPEN-GRAPH with no pending work leaves migrations.sexp untouched."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-nw-open")
      (let ((g (make-graph :sm-nw-g (namestring dir))))
        (close-graph g))
      (let ((rec-path (merge-pathnames "migrations.sexp" dir)))
        (when (probe-file rec-path) (delete-file rec-path))
        (%sm-define-item-step "sm-nw-open")
        (let ((g (open-graph :sm-nw-g (namestring dir))))
          (close-graph g))
        (is (null (probe-file rec-path)))
        (write-store-migration-record
         dir '(:done (("other" :fingerprint nil :finished 1 :epoch 0
                       :counts nil))
               :in-progress nil))
        (let ((bytes (%sm-file-bytes rec-path))
              (mtime (file-write-date rec-path)))
          (let ((g (open-graph :sm-nw-g (namestring dir))))
            (close-graph g))
          (is (equalp bytes (%sm-file-bytes rec-path)))
          (is (eql mtime (file-write-date rec-path))))))))

(test sm-open-refuses-pending-by-default
  "Default OPEN-GRAPH signals STORE-MIGRATION-PENDING and closes cleanly."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-refuse")
      (let ((g (make-graph :sm-refuse-g (namestring dir))))
        (%sm-add-item g "a")
        (close-graph g))
      (%sm-define-item-step "sm-refuse")
      (handler-case
          (progn
            (open-graph :sm-refuse-g (namestring dir))
            (fail "Expected STORE-MIGRATION-PENDING"))
        (store-migration-pending (e)
          (is (member "sm-refuse" (store-migration-pending-steps e)
                      :test #'equal))))
      (is (null (probe-file (merge-pathnames ".dirty" dir)))))))

(test sm-open-migrate-copies-then-runs
  ":IF-MIGRATION-PENDING :MIGRATE copies the store, runs, and clears."
  (with-temp-directory (dir)
    (with-temp-directory (bak)
      (graph-db-test-scratch:delete-scratch-tree bak)
      (with-sm-steps '("sm-mig")
        (let ((g (make-graph :sm-mig-g (namestring dir))))
          (%sm-add-item g "a")
          (close-graph g))
        (let ((ran nil))
          (%sm-define-item-step "sm-mig"
                                :run (lambda (g &key limit)
                                       (declare (ignore g limit))
                                       (setf ran t)
                                       (values t '(:items 1))))
          (let ((g (open-graph :sm-mig-g (namestring dir)
                               :if-migration-pending :migrate
                               :migration-backup (namestring bak))))
            (unwind-protect
                 (progn
                   (is-true ran)
                   (is-true (probe-file (merge-pathnames "schema.dat" bak)))
                   (is (null (probe-file (merge-pathnames ".dirty" bak))))
                   (let ((rec (read-store-migration-record dir)))
                     (is (null (getf rec :in-progress)))
                     (is-true (assoc "sm-mig" (getf rec :done)
                                     :test #'equal))))
              (close-graph g))))))))

(test sm-open-migrate-needs-a-backup-argument
  ":MIGRATE without :MIGRATION-BACKUP signals an error."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-nobak")
      (let ((g (make-graph :sm-nobak-g (namestring dir))))
        (%sm-add-item g "a")
        (close-graph g))
      (%sm-define-item-step "sm-nobak")
      (signals error
        (open-graph :sm-nobak-g (namestring dir)
                    :if-migration-pending :migrate))
      (is (null (probe-file (merge-pathnames ".dirty" dir)))))))

(test sm-open-migrate-refuses-a-non-empty-backup
  ":MIGRATE refuses a non-empty :MIGRATION-BACKUP directory."
  (with-temp-directory (dir)
    (with-temp-directory (bak)
      (with-open-file (out (merge-pathnames "keep.txt" bak)
                           :direction :output :if-exists :supersede)
        (write-string "x" out))
      (with-sm-steps '("sm-nonempty")
        (let ((g (make-graph :sm-nonempty-g (namestring dir))))
          (%sm-add-item g "a")
          (close-graph g))
        (%sm-define-item-step "sm-nonempty")
        (signals error
          (open-graph :sm-nonempty-g (namestring dir)
                      :if-migration-pending :migrate
                      :migration-backup (namestring bak)))))))

(test sm-open-migrate-with-backup-nil-copies-nothing
  ":MIGRATE with :MIGRATION-BACKUP NIL runs without copying."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-baknil")
      (let ((g (make-graph :sm-baknil-g (namestring dir))))
        (%sm-add-item g "a")
        (close-graph g))
      (%sm-define-item-step "sm-baknil")
      (let ((g (open-graph :sm-baknil-g (namestring dir)
                           :if-migration-pending :migrate
                           :migration-backup nil)))
        (unwind-protect
             (let ((rec (read-store-migration-record dir)))
               (is (null (getf rec :in-progress)))
               (is-true (assoc "sm-baknil" (getf rec :done) :test #'equal)))
          (close-graph g))))))

(test sm-open-migrate-error-keeps-in-progress
  "An error during :MIGRATE keeps :IN-PROGRESS; rerun takes no second copy."
  (with-temp-directory (dir)
    (with-temp-directory (bak)
      (graph-db-test-scratch:delete-scratch-tree bak)
      (with-sm-steps '("sm-err")
        (let ((g (make-graph :sm-err-g (namestring dir))))
          (%sm-add-item g "a")
          (close-graph g))
        (let ((fail-p t))
          (%sm-define-item-step
           "sm-err"
           :run (lambda (g &key limit)
                  (declare (ignore g limit))
                  (when fail-p
                    (setf fail-p nil)
                    (error "boom"))
                  (values t '(:items 1))))
          (signals error
            (open-graph :sm-err-g (namestring dir)
                        :if-migration-pending :migrate
                        :migration-backup (namestring bak)))
          (is (null (probe-file (merge-pathnames ".dirty" dir))))
          (is-true (getf (read-store-migration-record dir) :in-progress))
          (let ((schema-bak (merge-pathnames "schema.dat" bak))
                (patched-byte nil))
            (with-open-file (s schema-bak :direction :io
                                          :if-exists :overwrite
                                          :element-type '(unsigned-byte 8))
              (setf patched-byte (logxor (read-byte s) #xff))
              (file-position s 0)
              (write-byte patched-byte s))
            (let ((g (open-graph :sm-err-g (namestring dir)
                                 :if-migration-pending :migrate
                                 :migration-backup (namestring bak))))
              (unwind-protect
                   (progn
                     (with-open-file (s schema-bak
                                        :element-type '(unsigned-byte 8))
                       (is (eql patched-byte (read-byte s))))
                     (is (null (getf (read-store-migration-record dir)
                                     :in-progress))))
                (close-graph g)))))))))

(test sm-open-migrate-after-a-crash
  ":MIGRATE recovers .dirty when :IN-PROGRESS is present, refuses otherwise."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-crash")
      (let ((g (make-graph :sm-crash-g (namestring dir))))
        (%sm-add-item g "a")
        (close-graph g))
      (%sm-define-item-step "sm-crash")
      (with-open-file (out (merge-pathnames ".dirty" dir)
                           :direction :output :if-exists :supersede)
        (write-string "dirty" out))
      (signals store-not-closed-cleanly-error
        (open-graph :sm-crash-g (namestring dir)
                    :if-migration-pending :migrate
                    :migration-backup nil))
      (write-store-migration-record
       dir '(:done nil :in-progress (:step "sm-crash" :backup nil)))
      (let ((g (open-graph :sm-crash-g (namestring dir)
                           :if-migration-pending :migrate
                           :migration-backup nil)))
        (unwind-protect
             (is (null (getf (read-store-migration-record dir) :in-progress)))
          (close-graph g))))))

(test sm-open-option-open
  ":IF-MIGRATION-PENDING :OPEN opens without running pending steps."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-opt-open")
      (let ((g (make-graph :sm-opt-open-g (namestring dir))))
        (%sm-add-item g "a")
        (close-graph g))
      (let ((ran nil))
        (%sm-define-item-step "sm-opt-open"
                              :run (lambda (g &key limit)
                                     (declare (ignore g limit))
                                     (setf ran t)
                                     t))
        (let ((g (open-graph :sm-opt-open-g (namestring dir)
                             :if-migration-pending :open)))
          (unwind-protect
               (is (null ran))
            (close-graph g)))))))

(test sm-slave-open-skips-the-check
  ":SLAVE-P T skips the migration check at OPEN-GRAPH."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-slave")
      (let ((g (make-graph :sm-slave-g (namestring dir))))
        (%sm-add-item g "a")
        (close-graph g))
      (%sm-define-item-step "sm-slave")
      (let ((g (open-graph :sm-slave-g (namestring dir)
                           :slave-p t :master-host "127.0.0.1"
                           :replication-port 0)))
        (unwind-protect
             (is-true (graph-db::graph-open-p g))
          (close-graph g))))))

(test sm-make-graph-stamps-the-record
  "MAKE-GRAPH stamps every declared step done at its current fingerprint."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-mk")
      (%sm-define-item-step "sm-mk")
      (let ((g (make-graph :sm-mk-g (namestring dir))))
        (unwind-protect
             (let* ((rec (read-store-migration-record dir))
                    (entry (assoc "sm-mk" (getf rec :done) :test #'equal)))
               (is-true entry)
               (is (null (getf (cdr entry) :counts)))
               (is (null (pending-store-migrations g))))
          (close-graph g))))))

(test sm-migrate-graph-carries-the-record
  "MIGRATE-GRAPH copies source migrations.sexp, or deletes when absent."
  (with-temp-directory (src)
    (with-temp-directory (dst1)
      (with-temp-directory (dst2)
        (with-sm-steps '("sm-mg")
          (%sm-define-item-step "sm-mg")
          (let ((g (make-graph :sm-mg-src (namestring src))))
            (close-graph g))
          (let ((g1 (graph-db::migrate-graph :sm-mg-dst1 (namestring src)
                                   (namestring dst1))))
            (close-graph g1))
          (is-true (probe-file (merge-pathnames "migrations.sexp" dst1)))
          (delete-file (merge-pathnames "migrations.sexp" src))
          (let ((g2 (graph-db::migrate-graph :sm-mg-dst2 (namestring src)
                                   (namestring dst2))))
            (close-graph g2))
          (is (null (probe-file (merge-pathnames "migrations.sexp" dst2)))))))))

(test sm-replay-drops-the-stamp
  "REPLAY into a graph deletes its migrations.sexp before writing."
  (with-temp-directory (src)
    (with-temp-directory (dst)
      (with-temp-directory (snap-dir)
        (with-sm-steps '("sm-rep")
          (%sm-define-item-step "sm-rep")
          (let ((g (make-graph :sm-rep-src (namestring src))))
            (%sm-add-item g "x")
            (graph-db::snapshot g :directory (namestring snap-dir))
            (close-graph g))
          (let ((g2 (make-graph :sm-rep-dst (namestring dst))))
            (unwind-protect
                 (progn
                   (is-true (probe-file
                             (merge-pathnames "migrations.sexp" dst)))
                   (graph-db::replay g2 (namestring snap-dir) :graph-db/test)
                   (is (null (probe-file
                              (merge-pathnames "migrations.sexp" dst)))))
              (close-graph g2))))))))

(test sm-migrate-graph-copies-a-pending-source
  "MIGRATE-GRAPH copies a source that has pending :before-serving work."
  (with-temp-directory (src)
    (with-temp-directory (dst)
      (with-sm-steps '("sm-mg-pend")
        (let ((g (make-graph :sm-mg-pend-src (namestring src))))
          (%sm-add-item g "x")
          (close-graph g))
        (delete-file (merge-pathnames "migrations.sexp" src))
        (%sm-define-item-step "sm-mg-pend")
        (let ((g2 (graph-db::migrate-graph :sm-mg-pend-dst
                                            (namestring src)
                                            (namestring dst)
                                            :package :graph-db/test)))
          (unwind-protect
               (progn
                 (is-true (graph-db::graph-open-p g2))
                 (is (null (probe-file
                            (merge-pathnames "migrations.sexp" dst)))))
            (close-graph g2)))))))

(test sm-open-closes-on-a-check-error
  "OPEN-GRAPH closes the graph if a migration check signals."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-chk-err")
      (let ((g (make-graph :sm-chk-err-g (namestring dir))))
        (close-graph g))
      (def-store-migration "sm-chk-err"
        :phase :before-serving
        :pending-p (lambda (g)
                     (declare (ignore g))
                     (error "check boom"))
        :run (lambda (g &key limit)
               (declare (ignore g limit))
               (values t nil)))
      (signals error
        (open-graph :sm-chk-err-g (namestring dir)))
      (is (null (probe-file (merge-pathnames ".dirty" dir))))
      (is (null (gethash :sm-chk-err-g graph-db::*graphs*))))
    (let ((g (open-graph :sm-chk-err-g (namestring dir))))
      (unwind-protect
           (is-true (graph-db::graph-open-p g))
        (close-graph g)))))

(test sm-open-migrate-refuses-a-file-as-backup
  ":MIGRATE refuses an existing regular file as :MIGRATION-BACKUP."
  (with-temp-directory (dir)
    (with-temp-directory (bak-dir)
      (let ((bak-file (merge-pathnames "not-a-dir" bak-dir)))
        (with-open-file (out bak-file :direction :output :if-exists :supersede)
          (write-string "x" out))
        (with-sm-steps '("sm-bak-file")
          (let ((g (make-graph :sm-bak-file-g (namestring dir))))
            (%sm-add-item g "a")
            (close-graph g))
          (%sm-define-item-step "sm-bak-file")
          (signals error
            (open-graph :sm-bak-file-g (namestring dir)
                        :if-migration-pending :migrate
                        :migration-backup (namestring bak-file)))
          (is (null (probe-file (merge-pathnames ".dirty" dir)))))))))

(test sm-open-migrate-rerun-warns-on-another-backup
  "Rerun with a different :MIGRATION-BACKUP warns, skips copy, and finishes."
  (with-temp-directory (dir)
    (with-temp-directory (bak1)
      (with-temp-directory (bak2)
        (graph-db-test-scratch:delete-scratch-tree bak1)
        (with-sm-steps '("sm-rerun-warn")
          (let ((g (make-graph :sm-rerun-warn-g (namestring dir))))
            (%sm-add-item g "a")
            (close-graph g))
          (let ((fail-p t))
            (%sm-define-item-step
             "sm-rerun-warn"
             :run (lambda (g &key limit)
                    (declare (ignore g limit))
                    (when fail-p
                      (setf fail-p nil)
                      (error "boom"))
                    (values t '(:items 1))))
            (signals error
              (open-graph :sm-rerun-warn-g (namestring dir)
                          :if-migration-pending :migrate
                          :migration-backup (namestring bak1)))
            (let ((warnings nil))
              (let ((g (handler-bind
                           ((warning (lambda (w)
                                       (push (princ-to-string w) warnings)
                                       (muffle-warning w))))
                         (open-graph :sm-rerun-warn-g (namestring dir)
                                     :if-migration-pending :migrate
                                     :migration-backup (namestring bak2)))))
                (unwind-protect
                     (progn
                       (is-true warnings)
                       (is-true
                        (some (lambda (msg)
                                (search (namestring
                                         (uiop:ensure-directory-pathname bak1))
                                        msg))
                              warnings))
                       (is-true (graph-db::%directory-empty-p bak2))
                       (is (null (getf (read-store-migration-record dir)
                                       :in-progress))))
                  (close-graph g))))))))))

(test sm-open-in-progress-with-nothing-left
  ":IN-PROGRESS with no pending step: :ERROR names it, :MIGRATE clears it."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-inprog-none")
      (let ((g (make-graph :sm-inprog-none-g (namestring dir))))
        (close-graph g))
      (%sm-define-item-step "sm-inprog-none")
      (write-store-migration-record
       dir '(:done nil :in-progress (:step "sm-inprog-none" :backup nil)))
      (handler-case
          (progn
            (open-graph :sm-inprog-none-g (namestring dir)
                        :if-migration-pending :error)
            (fail "Expected STORE-MIGRATION-PENDING"))
        (store-migration-pending (c)
          (is (equal '("sm-inprog-none")
                     (graph-db::store-migration-pending-steps c)))))
      (let ((g (open-graph :sm-inprog-none-g (namestring dir)
                           :if-migration-pending :migrate
                           :migration-backup nil)))
        (unwind-protect
             (is (null (getf (read-store-migration-record dir) :in-progress)))
          (close-graph g))))))

(test sm-drop-stored-slots
  "drop-stored-slots removes dropped slot entries from stored node data."
  (with-temp-directory (dir)
    (let* ((g (make-graph :sm-drop-slots-g (namestring dir)))
           (id nil))
      (unwind-protect
           (progn
             (let ((*graph* g))
               (graph-db::create-vertex-type
                'sm-drop-v '((a :type string)
                             (b :type string)))
               (with-transaction ()
                 (let ((v (funcall (fdefinition 'make-sm-drop-v)
                                   :graph g :a "keep" :b "drop")))
                   (setf id (id v))))
               ;; Redefine without slot B.
               (graph-db::create-vertex-type
                'sm-drop-v '((a :type string)))
               (let ((v (lookup-vertex id)))
                 (is (assoc 'b (graph-db::data v)
                            :key #'symbol-name :test #'string=))
                 (with-transaction ()
                   (graph-db:drop-stored-slots v '(:b)))))
             (close-graph g)
             (let ((graph-db::*cache-enabled* nil)
                   (g2 (open-graph :sm-drop-slots-g (namestring dir))))
               (unwind-protect
                    (let* ((*graph* g2)
                           (v2 (lookup-vertex id)))
                      (is (string= "keep" (slot-value v2 'a)))
                      (is (null (assoc 'b (graph-db::data v2)
                                       :key #'symbol-name :test #'string=))))
                 (close-graph g2))))
        (ignore-errors (close-graph g))))))

(test sm-drop-stored-slots-refuses-a-declared-slot
  "drop-stored-slots signals an error if a slot is still declared."
  (with-temp-directory (dir)
    (let ((g (make-graph :sm-drop-declared-g (namestring dir))))
      (unwind-protect
           (let ((*graph* g))
             (graph-db::create-vertex-type
              'sm-drop-decl-v '((a :type string)))
             (let ((v (with-transaction ()
                        (funcall (fdefinition 'make-sm-drop-decl-v)
                                 :graph g :a "val"))))
               (with-transaction ()
                 (signals error (graph-db:drop-stored-slots v '(a))))))
        (close-graph g)))))

(test sm-drop-stored-slots-outside-a-transaction
  "drop-stored-slots signals NO-TRANSACTION-IN-PROGRESS outside a tx."
  (with-temp-directory (dir)
    (let ((g (make-graph :sm-drop-notx-g (namestring dir))))
      (unwind-protect
           (let ((*graph* g))
             (graph-db::create-vertex-type
              'sm-drop-notx-v '((a :type string)))
             (let ((v (with-transaction ()
                        (funcall (fdefinition 'make-sm-drop-notx-v)
                                 :graph g :a "val"))))
               (signals graph-db:no-transaction-in-progress
                 (graph-db:drop-stored-slots v '(:b)))))
        (close-graph g)))))

(test sm-resolve-moved-node-default-nil
  "resolve-moved-node defaults to NIL."
  (with-temp-directory (dir)
    (let ((g (make-graph :sm-resolve-nil-g (namestring dir))))
      (unwind-protect
           (is (null (graph-db:resolve-moved-node g (graph-db::gen-id))))
        (close-graph g)))))

(test sm-migrate-store-clears-a-run
  "MIGRATE-STORE ends a run under way when every before-serving step is
done, so a store finished after an :OPEN open serves again."
  (with-temp-directory (dir)
    (with-sm-steps '("sm-clear")
      (let ((g (make-graph :sm-clear-g (namestring dir))))
        (unwind-protect
             (progn
               (def-store-migration "sm-clear" :phase :before-serving
                 :pending-p (constantly t) :run (constantly t))
               (graph-db::%set-store-migration-in-progress
                dir "sm-clear" nil)
               (migrate-store g)
               (is (null (getf (read-store-migration-record dir)
                               :in-progress))))
          (close-graph g))))))

(test sm-conditions-report-what-they-carry
  "Each condition's report names what it carries."
  (is (search "sm-a"
              (princ-to-string
               (make-condition 'graph-db:store-migration-pending
                               :location "/x/" :steps '("sm-a" "sm-b")))))
  (is (search "MISSING-STEP"
              (princ-to-string
               (make-condition 'graph-db:store-migration-order-error
                               :reason :missing-step :step "sm-a"
                               :other "sm-b"))))
  (let ((cause (make-condition 'simple-error :format-control "boom")))
    (is (search "sm-a"
                (princ-to-string
                 (make-condition 'graph-db:store-migration-failed
                                 :step "sm-a" :cause cause))))))

(test sm-declare-refuses-an-unknown-phase
  "A phase other than :BEFORE-SERVING or :AFTER-SERVING is refused at
declaration."
  (with-sm-steps '("sm-phase")
    (signals simple-error
      (def-store-migration "sm-phase" :phase :sometime
        :pending-p (constantly nil) :run (constantly t)))))

(test sm-order-refuses-a-missing-before-step
  ":BEFORE naming a step the image lacks is refused when ordered."
  (with-sm-steps '("sm-b1")
    (def-store-migration "sm-b1" :phase :before-serving
      :before '("sm-nowhere")
      :pending-p (constantly nil) :run (constantly t))
    (handler-case (progn (store-migration-order) (fail "Expected error"))
      (store-migration-order-error (e)
        (is (eq :missing-step (store-migration-order-error-reason e)))
        (is (equal "sm-nowhere" (store-migration-order-error-other e)))))))

(test sm-order-refuses-an-after-serving-step-before-one
  "An after-serving step declared :BEFORE a before-serving one is
refused: no before-serving step follows an after-serving one."
  (with-sm-steps '("sm-late" "sm-early")
    (def-store-migration "sm-early" :phase :before-serving
      :pending-p (constantly nil) :run (constantly t))
    (def-store-migration "sm-late" :phase :after-serving
      :before '("sm-early")
      :pending-p (constantly nil) :run (constantly t))
    (handler-case (progn (store-migration-order) (fail "Expected error"))
      (store-migration-order-error (e)
        (is (eq :phase (store-migration-order-error-reason e)))))))
