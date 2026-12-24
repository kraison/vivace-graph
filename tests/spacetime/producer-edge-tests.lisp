;;;; Claim-to-producer edges at write time and in the sweep (GH #646).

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
(def-claim-classes pe-hushed :graph-db-producer-edge-test
  :links t :producer-links nil)
(def-claim-link pe-hushed pe-hears :graph-db-producer-edge-test)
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
                           (relation "exists") producer-node
                           (object-key "t-2") object-node)
  (let ((args (list :subject-namespace :pe-things :subject-key "t-1"
                    :producer producer :producer-node producer-node
                    :standing :inferred)))
    (ecase form
      (:unary (apply #'make-pe-claim-unary :relation relation args))
      (:binary (apply #'make-pe-claim-binary :relation relation
                       :object-namespace :pe-things :object-key "t-2" args))
      (:link (apply #'make-pe-knows :object-namespace :pe-things
                     :object-key object-key :object-node object-node args))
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

(test pe-no-edge-to-a-deleted-given-record
  (pe-with-graph (g)
    (let ((maker (with-transaction () (pe-records))))
      (with-transaction () (graph-db:mark-deleted maker))
      (dolist (form '(:unary :link))
        (let* ((claim (with-transaction ()
                        (pe-write form :producer-node maker)))
               (written (graph-db:lookup-edge-end (id claim) :graph g)))
          (is (string= "pe-maker/m-1" (claim-producer written)))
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

(test pe-a-link-family-that-opts-out
  "A link claim of a family declared :PRODUCER-LINKS NIL gets no
producer edge, at write or from the sweep (spec 4.4)."
  (pe-with-graph (g)
    (with-transaction () (pe-records))
    (let ((claim (with-transaction ()
                   (make-pe-hears :subject-namespace :pe-things
                                  :subject-key "t-1"
                                  :object-namespace :pe-things
                                  :object-key "t-2"
                                  :producer "pe-maker/m-1"
                                  :standing :inferred))))
      (is (null (pe-edges claim)))
      (link-claim-endpoints g)
      (is (null (pe-edges claim))))))

(test pe-node-claims-skips-a-deleted-claim
  "NODE-CLAIMS :ROLE :PRODUCER leaves out a claim deleted since, whose
PRODUCER-OF edge is still indexed (spec 4.6)."
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (kept (with-transaction () (pe-write :unary)))
           (gone (with-transaction () (pe-write :binary))))
      (with-transaction () (graph-db:mark-deleted gone))
      (is (equal (pe-sorted-ids (list kept))
                 (pe-sorted-ids (node-claims maker :role :producer)))))))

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

(test pe-a-claim-written-during-a-schema-save-keeps-its-edge
  "A store's first claim adopts its types, and each needs the schema's
lock.  Written while another thread has schema.dat half saved, it waits
for that save; it is not stored without its producer edge (GH #10049)."
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (system-directory graph-db::*system-directory*)
           (type-registry graph-db::*type-registry*)
           (rename (fdefinition 'graph-db::%posix-rename))
           (find (fdefinition 'graph-db::%find-registered-node-type))
           (saver nil)
           (in-save (bt:make-semaphore))
           (adopting (bt:make-semaphore))
           (go-on (bt:make-semaphore))
           (claim nil)
           (failure nil)
           (writer nil)
           (save nil))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::%posix-rename)
                   (lambda (&rest args)
                     (when (eq (bt:current-thread) saver)
                       (bt:signal-semaphore in-save)
                       (bt:wait-on-semaphore go-on :timeout 30))
                     (apply rename args)))
             ;; The last call a writer makes before it takes the lock.
             (setf (fdefinition 'graph-db::%find-registered-node-type)
                   (lambda (&rest args)
                     (unless (eq (bt:current-thread) saver)
                       (bt:signal-semaphore adopting))
                     (apply find args)))
             (setf save
                   (bt:make-thread
                    (lambda ()
                      (setf saver (bt:current-thread))
                      (graph-db::save-schema (graph-db::schema g) g))))
             (is-true (bt:wait-on-semaphore in-save :timeout 30))
             (setf writer
                   (bt:make-thread
                    (lambda ()
                      (let ((graph-db:*graph* g)
                            (graph-db::*system-directory* system-directory)
                            (graph-db::*type-registry* type-registry)
                            (graph-db::*cache-enabled* nil))
                        (handler-case
                            (setf claim (with-transaction ()
                                          (pe-write :unary)))
                          (error (c) (setf failure c)))))))
             (is-true (bt:wait-on-semaphore adopting :timeout 30))
             ;; A few instructions to the lock; the writer then waits.
             (sleep 0.2)
             (bt:signal-semaphore go-on)
             (bt:join-thread save)
             (bt:join-thread writer))
        (bt:signal-semaphore go-on)
        (setf (fdefinition 'graph-db::%posix-rename) rename
              (fdefinition 'graph-db::%find-registered-node-type) find))
      (is (null failure) "~A" failure)
      (when claim
        (pe-check-edge claim (id maker))))))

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

(test sweep-links-a-producer-edge
  (pe-with-graph (g)
    (let ((maker (with-transaction () (pe-records)))
          (*link-claims-at-write* nil))
      (let ((vertex (with-transaction () (pe-write :unary)))
            (link (with-transaction () (pe-write :link))))
        (is (null (pe-edges vertex)))
        (is (null (pe-edges link)))
        ;; The vertex subject and both producers.
        (is (= 3 (link-claim-endpoints g)))
        (pe-check-edge vertex (id maker))
        (pe-check-edge link (id maker))))))

(defmacro pe-with-foreign-object ((object) &body body)
  `(with-temp-directory (dir)
     (let ((foreign (make-graph :graph-db-pe-foreign (namestring dir)
                                :buffer-pool-size 1000)))
       (unwind-protect
            (let ((,object (with-transaction (:graph foreign)
                             (make-pe-thing :graph foreign :thing-id "far"))))
              ,@body)
         (close-graph foreign :snapshot-p nil)))))

(test pe-sweep-links-a-link-claim-with-a-foreign-end
  (pe-with-graph (g)
    (pe-with-foreign-object (object)
      (let* ((maker (with-transaction () (pe-records)))
             (*link-claims-at-write* nil)
             (foreign (with-transaction ()
                        (pe-write :link :object-key "far" :object-node object)))
             (local (with-transaction () (pe-write :link))))
        (is (equalp (id object) (graph-db:to foreign)))
        (is (= 2 (link-claim-endpoints g)))
        (is (zerop (link-claim-endpoints g)))
        (pe-check-edge foreign (id maker))
        (pe-check-edge local (id maker))))))

(test pe-write-links-a-link-claim-with-a-foreign-end
  (pe-with-graph (g)
    (pe-with-foreign-object (object)
      (let* ((maker (with-transaction () (pe-records)))
             (*link-claims-at-write* t)
             (claim (with-transaction ()
                      (pe-write :link :object-key "far" :object-node object))))
        (is (equalp (id object) (graph-db:to claim)))
        (pe-check-edge claim (id maker))))))

(test sweep-links-a-claim-written-before-its-record
  (pe-with-graph (g)
    (with-transaction () (make-pe-thing :thing-id "t-1"))
    (let* ((claim (with-transaction () (pe-write :unary)))
           (maker (with-transaction () (make-pe-maker :maker-id "m-1"))))
      (is (= 1 (link-claim-endpoints g :family 'pe-claim)))
      (pe-check-edge claim (id maker)))))

(test sweep-again-links-nothing
  (pe-with-graph (g)
    (with-transaction () (pe-records))
    (let* ((*link-claims-at-write* nil)
           (link (with-transaction () (pe-write :link))))
      (is (= 1 (link-claim-endpoints g :family 'pe-fact)))
      (is (= 0 (link-claim-endpoints g :family 'pe-fact)))
      (is (= 1 (length (pe-edges link)))))))

(test sweep-skips-an-opted-out-family
  (pe-with-graph (g)
    (with-transaction () (pe-records))
    (let ((claim (with-transaction () (pe-write :quiet))))
      (is (= 0 (link-claim-endpoints g)))
      (is (null (pe-edges claim))))))

(test sweep-ignores-a-producer-without-a-record
  (pe-with-graph (g)
    (with-transaction () (pe-records))
    (let ((claim (with-transaction ()
                   (pe-write :unary :producer "pe-maker/missing"))))
      (is (equal '(0 0 0 nil nil)
                 (multiple-value-list (link-claim-endpoints g :limit 0))))
      (is (equal '(0 0 0 nil nil)
                 (multiple-value-list (link-claim-endpoints g))))
      (is (null (pe-edges claim))))))

(test sweep-does-not-stall-on-producers-without-records
  (pe-with-graph (g)
    (with-transaction () (make-pe-thing :thing-id "t-1"))
    (with-transaction ()
      (dotimes (i 30)
        (pe-write :unary :relation (format nil "r-~D" i))))
    (let* ((*link-claims-at-write* nil)
           (claim (with-transaction () (pe-write :unary))))
      (loop
        (multiple-value-bind (linked u a s more)
            (link-claim-endpoints g :limit 10)
          (declare (ignore u a s))
          (unless (and more (plusp linked)) (return))))
      (is (claim-endpoint claim :subject)))))

(test sweep-relinks-to-a-record-made-again
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (claim (with-transaction () (pe-write :unary))))
      (pe-check-edge claim (id maker))
      (with-transaction () (graph-db:mark-deleted maker))
      (is (null (pe-edges claim)))
      (let ((new (with-transaction () (make-pe-maker :maker-id "m-1"))))
        (is (= 1 (link-claim-endpoints g)))
        (pe-check-edge claim (id new))))))

(def-source pe-second-maker :graph-db-producer-edge-test
    ((maker-id :initarg :maker-id))
  :identity     (:namespace :pe-makers :key-slot maker-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "PE fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(test sweep-ambiguous-producer
  (pe-with-graph (g)
    (with-transaction () (pe-records))
    (let ((*link-claims-at-write* nil))
      (let ((claim (with-transaction () (pe-write :link))))
        (with-transaction () (make-pe-second-maker :maker-id "m-1"))
        (is (equal '(0 0 0 nil nil)
                   (multiple-value-list (link-claim-endpoints g))))
        (is (null (pe-edges claim)))))))

(test sweep-producer-deleted-before-write
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (*link-claims-at-write* nil)
           (claim (with-transaction () (pe-write :link)))
           (work (graph-db:with-read-snapshot (g)
                   (graph-db.spacetime::%sweep-collect
                    g (list (claim-family 'pe-fact)) nil nil)))
           (plan (graph-db.spacetime::%sweep-resolve work)))
      (is (= 1 (length plan)))
      (with-transaction () (graph-db:mark-deleted maker))
      (is (zerop (graph-db.spacetime::%sweep-write g plan)))
      (is (null (pe-edges claim :include-deleted-p t))))))

;;; Reading the producer record, and the device walk (#646, spec 4.6-4.7).

(defun pe-sorted-ids (nodes-or-ids)
  "NODES-OR-IDS, a hash table's keys or a list of nodes, as sorted ids."
  (sort (mapcar #'graph-db::string-id
                (if (hash-table-p nodes-or-ids)
                    (loop for id being the hash-keys of nodes-or-ids
                          collect id)
                    (mapcar #'id nodes-or-ids)))
        #'string<))

(defun pe-producer-id (claim)
  (let ((record (claim-endpoint claim :producer)))
    (and record (id record))))

(test claim-endpoint-producer
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (unary (with-transaction () (pe-write :unary)))
           (link (with-transaction () (pe-write :link)))
           (none (with-transaction ()
                   (pe-write :unary :producer "pe-maker/m-9"))))
      (is (equalp (id maker) (pe-producer-id unary)))
      (is (equalp (id maker) (pe-producer-id link)))
      (is (null (claim-endpoint none :producer)))
      (multiple-value-bind (subject object) (claim-endpoints unary)
        (is (not (null subject)))
        (is (null object)))
      (with-transaction () (graph-db:mark-deleted maker))
      (is (null (claim-endpoint unary :producer)))
      (is (null (claim-endpoint link :producer))))))

(test claim-endpoint-producer-of-a-link-claim-with-a-foreign-end
  (pe-with-graph (g)
    (pe-with-foreign-object (object)
      (let* ((maker (with-transaction () (pe-records)))
             (claim (with-transaction ()
                      (pe-write :link :object-key "far"
                                      :object-node object))))
        (is (equalp (id maker) (pe-producer-id claim)))
        (is (equalp (id maker)
                    (with-transaction () (pe-producer-id claim))))
        (is (equal (pe-sorted-ids (list claim))
                   (pe-sorted-ids (node-claims maker :role :producer))))
        (is (equal (pe-sorted-ids (list claim))
                   (with-transaction ()
                     (pe-sorted-ids
                      (node-claims maker :role :producer)))))))))

(test node-claims-by-producer
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (unary (with-transaction () (pe-write :unary)))
           (binary (with-transaction () (pe-write :binary)))
           (link (with-transaction () (pe-write :link)))
           (other (with-transaction ()
                    (pe-write :unary :producer "pe-maker/m-9"
                                     :relation "other"))))
      (declare (ignore other))
      (is (equal (pe-sorted-ids (list unary binary link))
                 (pe-sorted-ids (node-claims maker :role :producer))))
      (is (equal (pe-sorted-ids (list unary binary))
                 (pe-sorted-ids (node-claims maker :role :producer
                                                   :family 'pe-claim))))
      (is (equal (pe-sorted-ids (list link))
                 (pe-sorted-ids (node-claims maker :role :producer
                                                   :family 'pe-fact))))
      (is (= 1 (length (node-claims maker :role :producer :limit 1))))
      (retract-claim unary)
      (is (equal (pe-sorted-ids (list binary link))
                 (pe-sorted-ids (node-claims maker :role :producer
                                                   :current t))))
      ;; :EITHER is the subject or the object, never the producer.
      (is (null (node-claims maker)))
      (let ((subject (with-transaction ()
                       (make-pe-claim-unary
                        :subject-namespace :pe-makers :subject-key "m-1"
                        :relation "made" :producer "pe-maker/m-1"
                        :standing :inferred)))
            (object (with-transaction ()
                      (make-pe-claim-binary
                       :subject-namespace :pe-things :subject-key "t-1"
                       :object-namespace :pe-makers :object-key "m-1"
                       :relation "uses" :producer "manual"
                       :standing :inferred))))
        (is (equal (pe-sorted-ids (list subject object))
                   (pe-sorted-ids (node-claims maker :role :either))))
        (is (equal (pe-sorted-ids (list unary binary link subject))
                   (pe-sorted-ids (node-claims maker :role :producer))))))))

(test pe-node-claims-of-a-deleted-record
  (pe-with-graph (g)
    (let* ((maker (with-transaction () (pe-records)))
           (claim (with-transaction () (pe-write :link))))
      (is (equal (pe-sorted-ids (list claim))
                 (pe-sorted-ids
                  (node-claims maker :role :producer :current t))))
      (with-transaction () (graph-db:mark-deleted maker))
      (let ((deleted (lookup-vertex (id maker) :graph g)))
        (is (graph-db:deleted-p deleted))
        (is (null (claim-endpoint claim :producer)))
        (is (null (node-claims maker :role :producer :current t)))
        (is (null (node-claims deleted :role :producer :current t)))))))

(defun pe-walk-fixture ()
  "A claim on t-1 and another on t-2, both by m-1.  Returns (VALUES
CLAIM THING MAKER OTHER)."
  (let* ((maker (with-transaction () (pe-records)))
         (claim (with-transaction () (pe-write :unary)))
         (other (with-transaction ()
                  (make-pe-claim-unary
                   :subject-namespace :pe-things :subject-key "t-2"
                   :relation "exists" :producer "pe-maker/m-1"
                   :standing :inferred))))
    (values claim (claim-endpoint claim :subject) maker other)))

(test device-walk-skips-producer-edges-by-default
  (pe-with-graph (g)
    (multiple-value-bind (claim thing maker other) (pe-walk-fixture)
      (is (member 'producer-of graph-db::*scope-walk-excluded-edge-types*))
      (multiple-value-bind (vset eset)
          (graph-db::scope-node-set g (list claim) '("any"))
        (is (equal (pe-sorted-ids (list claim thing)) (pe-sorted-ids vset)))
        (is (equal (pe-sorted-ids
                    (graph-db:outgoing-edges claim :edge-type 'subject-of))
                   (pe-sorted-ids eset)))
        (is (not (gethash (id (first (pe-edges claim))) eset)))
        (is (not (gethash (id maker) vset)))
        (is (not (gethash (id other) vset)))))))

(test device-walk-follows-producer-edges-when-named
  (pe-with-graph (g)
    (multiple-value-bind (claim thing maker) (pe-walk-fixture)
      (multiple-value-bind (vset eset)
          (graph-db::scope-node-set g (list claim) '("any")
                                    :edge-types '(subject-of producer-of))
        (is (gethash (id thing) vset))
        (is (gethash (id maker) vset))
        (is (gethash (id (first (pe-edges claim))) eset))))))
