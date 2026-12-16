;;;; Claim-to-producer edges at write time (GH #646, spec 4.1-4.4).

(in-package #:graph-db/spacetime-test)

(in-suite spacetime-suite)

(defparameter *pe-graph-name* :graph-db-producer-edge-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *pe-graph-name* graph-db::*schema-node-metadata*) nil))

(def-source pe-maker :graph-db-producer-edge-test
    ((maker-id :initarg :maker-id :accessor pe-maker-id))
  :identity     (:namespace :pe-makers :key-slot maker-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "PE fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(def-source pe-thing :graph-db-producer-edge-test
    ((thing-id :initarg :thing-id :accessor pe-thing-id))
  :identity     (:namespace :pe-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "PE fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(def-claim-classes pe-claim :graph-db-producer-edge-test)
(def-claim-classes pe-fact :graph-db-producer-edge-test :links t)
(def-claim-link pe-fact pe-knows :graph-db-producer-edge-test)
(def-claim-classes pe-quiet :graph-db-producer-edge-test :producer-links nil)
(def-producer-namespace "pe-maker" :pe-makers)

(defmacro pe-with-graph ((g &key memory directory) &body body)
  (let ((dir (or directory (gensym "DIR"))))
    (flet ((fixture ()
             `(let* ((graph-db::*cache-enabled* nil)
                     (,g ,(if memory
                              `(graph-db::make-memory-graph
                                *pe-graph-name* (namestring ,dir))
                              `(make-graph *pe-graph-name* (namestring ,dir)
                                           :buffer-pool-size 1000)))
                     (graph-db:*graph* ,g))
                (unwind-protect (progn ,@body)
                  (ignore-errors (close-graph ,g :snapshot-p nil))
                  (collect-garbage)))))
      (if directory
          (fixture)
          `(with-temp-directory (,dir) ,(fixture))))))

(defun pe-records ()
  (make-pe-thing :thing-id "t-1")
  (make-pe-thing :thing-id "t-2")
  (make-pe-maker :maker-id "m-1"))

(defun pe-write (form &key (producer "pe-maker/m-1")
                           (relation "exists") producer-node)
  (let ((args (list :subject-namespace :pe-things :subject-key "t-1"
                    :producer producer :producer-node producer-node
                    :standing :inferred)))
    (ecase form
      (:unary (apply #'make-pe-claim-unary :relation relation args))
      (:binary (apply #'make-pe-claim-binary :relation relation
                       :object-namespace :pe-things :object-key "t-2" args))
      (:link (apply #'make-pe-knows :object-namespace :pe-things
                     :object-key "t-2" args))
      (:quiet (apply #'make-pe-quiet-unary :relation relation args)))))

(defun pe-edges (claim &key include-deleted-p)
  (graph-db:outgoing-edges claim :edge-type 'producer-of
                                :include-deleted-p include-deleted-p))

(defun pe-check-edge (claim maker-id)
  (let ((edges (pe-edges claim)))
    (is (= 1 (length edges)))
    (when edges
      (is (equalp maker-id (graph-db:to (first edges)))))))

(test pe-producer-edge-on-a-unary-claim
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (claim (with-transaction () (pe-write :unary))))
      (pe-check-edge claim (id maker)))))

(test pe-producer-edge-on-a-binary-claim
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (claim (with-transaction () (pe-write :binary))))
      (pe-check-edge claim (id maker)))))

(test pe-producer-edge-on-a-link-claim
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (claim (with-transaction () (pe-write :link))))
      (pe-check-edge claim (id maker)))))

(test pe-producer-node-given-is-used
  (pe-with-graph (g)
    (let ((maker (with-transaction () (pe-records))))
      (dolist (form '(:unary :link))
        (let ((claim (with-transaction ()
                       (pe-write form :producer-node maker))))
          (pe-check-edge claim (id maker)))))))

(test pe-producer-node-given-wrong-signals
  (pe-with-graph (g)
    (let (wrong thing)
      (with-transaction ()
        (pe-records)
        (setf wrong (make-pe-maker :maker-id "m-2")
              thing (make-pe-thing :thing-id "t-3")))
      (dolist (form '(:unary :link))
        (dolist (node (list wrong thing))
          (signals endpoint-mismatch
            (with-transaction () (pe-write form :producer-node node))))))
    (is (null (map-claims #'identity g 'pe-claim :collect-p t)))
    (is (null (map-claims #'identity g 'pe-fact :collect-p t)))))

(test pe-producer-node-given-with-linking-off
  (pe-with-graph (g)
    (let ((maker (with-transaction () (pe-records)))
          (wrong (with-transaction () (make-pe-maker :maker-id "m-2")))
          (*link-claims-at-write* nil))
      (dolist (form '(:unary :link))
        (signals endpoint-mismatch
          (with-transaction () (pe-write form :producer-node wrong)))
        (let ((claim (with-transaction ()
                       (pe-write form :producer-node maker))))
          (is (null (pe-edges claim))))))))

(test pe-producer-record-made-in-the-same-transaction
  (pe-with-graph (g)
    (let (maker unary link)
      (with-transaction ()
        (setf maker (pe-records)
              unary (pe-write :unary)
              link (pe-write :link)))
      (pe-check-edge unary (id maker))
      (pe-check-edge link (id maker)))))

(test pe-no-edge-without-a-record
  (pe-with-graph (g)
    (with-transaction () (pe-records))
    (dolist (producer '("pe-maker/m-9" "pe-maker/a/b" "other/m-1" "manual"))
      (dolist (form '(:unary :link))
        (let ((claim (with-transaction () (pe-write form :producer producer))))
          (is (null (pe-edges claim))))))))

(test pe-no-edge-to-a-deleted-record
  (pe-with-graph (g)
    (let ((maker (with-transaction () (pe-records))))
      (with-transaction () (graph-db:mark-deleted maker))
      (dolist (form '(:unary :link))
        (let ((claim (with-transaction () (pe-write form))))
          (is (null (pe-edges claim :include-deleted-p t))))))))

(test pe-no-edge-to-another-store
  (pe-with-graph (g)
    (with-temp-directory (dir)
      (let ((foreign (make-graph :graph-db-pe-foreign (namestring dir)
                                 :buffer-pool-size 1000)))
        (unwind-protect
             (let* ((maker (with-transaction (:graph foreign)
                             (make-pe-maker :graph foreign :maker-id "m-1")))
                    (claim (with-transaction ()
                             (pe-write :unary :producer-node maker))))
               (is (null (pe-edges claim :include-deleted-p t))))
          (close-graph foreign :snapshot-p nil))))))

(test pe-producer-write-survives-a-link-error
  (pe-with-graph (g)
    (with-transaction () (make-pe-maker :maker-id "m-1"))
    ;; Lazy edge type adoption requires a system directory (#646).
    (let ((claim (let ((graph-db::*system-directory* nil))
                   (with-transaction () (pe-write :unary)))))
      (is (= 1 (length (claims-by-producer g 'pe-claim "pe-maker/m-1"))))
      (is (null (pe-edges claim))))))

(test pe-a-family-that-opts-out
  (pe-with-graph (g)
    (with-transaction () (pe-records))
    (let ((claim (with-transaction () (pe-write :quiet))))
      (is (null (pe-edges claim))))))

(test pe-producer-edges-under-concurrent-writers
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (system-directory graph-db::*system-directory*)
           (type-registry graph-db::*type-registry*)
           (lock (bt:make-lock))
           (errors nil)
           (threads
             (loop for writer below 2
                   collect
                   (let ((writer writer))
                     (bt:make-thread
                      (lambda ()
                        (let ((graph-db:*graph* g)
                              (graph-db::*system-directory* system-directory)
                              (graph-db::*type-registry* type-registry)
                              (graph-db::*cache-enabled* nil))
                          (handler-case
                              (dotimes (batch 10)
                                (with-transaction ()
                                  (dotimes (i 5)
                                    (pe-write :unary :relation
                                              (format nil "r-~D-~D-~D"
                                                      writer batch i)))))
                            (error (c)
                              (bt:with-lock-held (lock)
                                (push c errors)))))))))))
      (mapc #'bt:join-thread threads)
      (is (null errors) "Writer errors: ~S" errors)
      (let ((claims (claims-by-producer g 'pe-claim "pe-maker/m-1")))
        (is (= 100 (length claims)))
        (is (= 100 (loop for claim in claims sum (length (pe-edges claim)))))
        (dolist (claim claims)
          (pe-check-edge claim (id maker)))))))

(test pe-producer-edge-on-the-memory-backend
  (pe-with-graph (g :memory t)
    (let (maker unary link)
      (with-transaction ()
        (setf maker (pe-records)
              unary (pe-write :unary)
              link (pe-write :link)))
      (pe-check-edge unary (id maker))
      (pe-check-edge link (id maker)))))

(test pe-producer-edge-survives-snapshot-and-replay
  (with-temp-directory (source)
    (let (maker-id unary-id link-id edge-types)
      (pe-with-graph (g :directory source)
        (with-transaction ()
          (setf maker-id (id (pe-records))
                unary-id (id (pe-write :unary))
                link-id (id (pe-write :link))))
        (setf edge-types
              (mapcar (lambda (type)
                        (graph-db:lookup-node-type-by-name type :edge :graph g))
                      '(subject-of producer-of)))
        (graph-db:snapshot g))
      (pe-with-graph (g)
        ;; Replay requires the destination's schema, including adopted types.
        (dolist (type edge-types)
          (graph-db:instantiate-node-type type g))
        (graph-db:replay g (merge-pathnames "txn-log/" source)
                         :graph-db/spacetime-test)
        (pe-check-edge (lookup-vertex unary-id :graph g) maker-id)
        (pe-check-edge (graph-db:lookup-edge link-id :graph g) maker-id)))))

(test pe-def-producer-namespace-again
  (def-producer-namespace "pe-maker" :pe-makers)
  (signals error (def-producer-namespace "pe-maker" :pe-things))
  (multiple-value-bind (namespace name)
      (graph-db.spacetime::%producer-record-designator "pe-maker/a/b")
    (is (eq :pe-makers namespace))
    (is (string= "a/b" name))))
