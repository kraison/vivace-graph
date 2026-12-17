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
