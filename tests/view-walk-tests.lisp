;;;; A walk of a view calls its function with no lock of the view (GH #568).
;;;;
;;;; A commit holds the transaction manager's lock while it updates the views.
;;;; A function that opened a snapshot or a transaction under the view's lock
;;;; waited for that commit, which waited for the walk.  Everything here that
;;;; could hang runs under a time limit.

(in-package #:graph-db/test)

(def-suite view-walk-suite
  :description "What the function of a view walk may do."
  :in graph-db-suite)

(in-suite view-walk-suite)

(defparameter *vwalk-limit* 20 "Seconds until a walk counts as hung.")

(defun vwalk-view ()
  (def-view vwalk-by-name :lessp (g-person :graph-db-integration-test)
    (:map (lambda (p) (yield (slot-value p 'name) nil))))
  (def-view vwalk-ages :lessp (g-person :graph-db-integration-test)
    (:map (lambda (p) (yield (slot-value p 'age) 1)))
    (:reduce (lambda (keys vals)
               (declare (ignore keys))
               (apply #'+ vals)))))

(defmacro with-vwalk-graph ((g &rest make-args) &body body)
  "BODY in a new graph with the views.  Their definitions go with it: the
registry is the image's, and later graphs have this name."
  (let ((dir (gensym "DIR")) (specs (gensym "SPECS")))
    `(let ((,specs (gethash *integration-graph-name*
                            graph-db::*schema-view-metadata*)))
       (unwind-protect
            (with-temp-directory (,dir)
              (let ((,g (make-graph *integration-graph-name* (namestring ,dir)
                                    :buffer-pool-size 1000 ,@make-args)))
                (unwind-protect
                     (let ((*graph* ,g))
                       (vwalk-view)
                       ,@body)
                  (ignore-errors (close-graph ,g :snapshot-p nil))
                  (collect-garbage))))
         (setf (gethash *integration-graph-name*
                        graph-db::*schema-view-metadata*)
               ,specs)))))

(defun vwalk-people (n)
  "N people named p0, p1 and so on, each of an age of their own."
  (with-transaction ()
    (dotimes (i n)
      (make-g-person :name (format nil "p~D" i) :age i))))

(defun vwalk-names ()
  (map-view (lambda (key id value) (declare (ignore id value)) key)
            'g-person 'vwalk-by-name :collect-p t))

(defun vwalk-finishes-p (graph thunk)
  "Run THUNK on GRAPH in a thread.  => its value, and whether it finished."
  (%sl-finishes-within *vwalk-limit*
                       (lambda () (let ((*graph* graph)) (funcall thunk)))))

(defun vwalk-commit-in-thread (graph commit done)
  "Call COMMIT on GRAPH in a thread, and then signal the semaphore DONE.  An
error leaves DONE alone: the graph is closed under a commit that hung."
  (bt:make-thread (lambda ()
                    (ignore-errors
                     (let ((*graph* graph)) (funcall commit))
                     (bt:signal-semaphore done)))
                  :name "vwalk-commit"))

(defun vwalk-add (name age)
  (with-transaction () (make-g-person :name name :age age)))

(defun vwalk-against-a-commit (graph walk act)
  "Call WALK with a function for a view walk.  On its first call that starts
a commit of a new person, gives it time to reach the views, and then calls
ACT.  => what ACT returned, whether the walk finished, whether the commit
did."
  (let ((committed (bt:make-semaphore))
        (started-p nil)
        (acted nil)
        (committed-p nil))
    (multiple-value-bind (value walked-p)
        (vwalk-finishes-p
         graph
         (lambda ()
           (funcall walk
                    (lambda (&rest entry)
                      (declare (ignore entry))
                      (unless started-p
                        (setf started-p t)
                        (vwalk-commit-in-thread
                         graph (lambda () (vwalk-add "late" 1000)) committed)
                        ;; Over at once, unless the commit hangs.
                        (setf committed-p
                              (bt:wait-on-semaphore committed :timeout 5))
                        (setf acted (funcall act)))))))
      (declare (ignore value))
      (values acted walked-p
              (or committed-p
                  (bt:wait-on-semaphore committed :timeout *vwalk-limit*))))))

(defmacro vwalk-check ((walk act) expected what)
  "Both the walk and the commit finish, and ACT had EXPECTED."
  `(with-vwalk-graph (g)
     (vwalk-people 3)
     (multiple-value-bind (acted walked-p committed-p)
         (vwalk-against-a-commit g ,walk ,act)
       (is-true walked-p "~A: the walk hung" ,what)
       (is-true committed-p "~A: the commit hung" ,what)
       (is (equal ,expected acted) "~A: had ~S" ,what acted))))

(defun vwalk-query ()
  "A query under a snapshot: a plain SELECT opens none."
  (find "p1" (select (:flat t :snapshot t) (?n)
               (is-a ?p g-person)
               (node-slot-value ?p name ?n))
        :test #'equal))

(test a-view-walk-may-query
  "GH #568: the query opens a snapshot."
  (vwalk-check ((lambda (fn) (map-view fn 'g-person 'vwalk-by-name))
                #'vwalk-query)
               "p1" "map-view"))

(test a-reduced-view-walk-may-query
  "GH #568, through MAP-REDUCED-VIEW."
  (vwalk-check ((lambda (fn) (map-reduced-view fn 'g-person 'vwalk-ages))
                #'vwalk-query)
               "p1" "map-reduced-view"))

(test a-view-walk-may-commit
  "The function opens a transaction while another thread commits, with and
without :WRITE-P."
  (dolist (write-p '(nil t))
    (vwalk-check ((lambda (fn)
                    (map-view fn 'g-person 'vwalk-by-name :write-p write-p))
                  (lambda ()
                    (vwalk-add "mine" 2000)
                    (length (vwalk-names))))
                 5 (format nil "write-p ~A" write-p))))

(test a-view-walk-may-change-what-it-walks
  "GH #12: the function saves each node it is called with, under a key that
is still ahead of the walk.  It is called once for each."
  (with-vwalk-graph (g)
    (vwalk-people 5)
    (let ((calls 0))
      (is-true
       (nth-value
        1 (vwalk-finishes-p
           g (lambda ()
               (map-view (lambda (key id value)
                           (declare (ignore value))
                           (incf calls)
                           (with-transaction ()
                             (let ((p (copy (lookup-vertex id))))
                               (setf (slot-value p 'name)
                                     (format nil "z-~A" key))
                               (save p))))
                         'g-person 'vwalk-by-name))))
       "the walk hung")
      (is (= 5 calls))
      (is (equal '("z-p0" "z-p1" "z-p2" "z-p3" "z-p4") (vwalk-names))))))

(test a-view-walk-is-of-one-state-of-the-view
  "What is committed during a walk does not move its entries: each is there
once, under the key it had.  A node deleted meanwhile is left out."
  (with-vwalk-graph (g)
    (vwalk-people 4)
    (let ((ids (map-view (lambda (key id value)
                           (declare (ignore key value))
                           id)
                         'g-person 'vwalk-by-name :collect-p t))
          (changed-p nil))
      (multiple-value-bind (keys finished-p)
          (vwalk-finishes-p
           g (lambda ()
               (map-view
                (lambda (key id value)
                  (declare (ignore id value))
                  (unless changed-p
                    (setf changed-p t)
                    (with-transaction ()
                      (make-g-person :name "p00" :age 50)
                      (let ((p (copy (lookup-vertex (third ids)))))
                        (setf (slot-value p 'name) "a")
                        (save p))
                      (mark-deleted (lookup-vertex (fourth ids)))))
                  key)
                'g-person 'vwalk-by-name :collect-p t)))
        (is-true finished-p "the walk hung")
        (is (equal '("p0" "p1" "p2") keys)))
      (is (equal '("a" "p0" "p00" "p1") (vwalk-names))))))

(test a-view-walk-with-a-count-reads-no-more-than-it-needs
  "GH #568: the entries are read before the first call, so :COUNT has to
bound the reading and not only the calls."
  (with-vwalk-graph (g :index-backend :bplus-tree)
    (vwalk-people 2000)
    (flet ((pages (walk &rest keys)
             (let ((graph-db::*bpt-page-trace* (make-hash-table)))
               (apply walk (constantly nil) 'g-person keys)
               (hash-table-count graph-db::*bpt-page-trace*))))
      (let ((all (pages #'map-view 'vwalk-by-name))
            (some (pages #'map-view 'vwalk-by-name :count 2 :skip 2)))
        (is (< (* 4 some) all) "~D pages of ~D" some all))
      (let ((all (pages #'map-reduced-view 'vwalk-ages))
            (some (pages #'map-reduced-view 'vwalk-ages :count 2 :skip 2)))
        (is (< (* 4 some) all) "~D pages of ~D" some all)))))

(defun vwalk-ages-desc-view ()
  (def-view vwalk-ages-desc :greaterp (g-person :graph-db-integration-test)
    (:map (lambda (p) (yield (slot-value p 'age) 1)))
    (:reduce (lambda (keys vals)
               (declare (ignore keys))
               (apply #'+ vals)))))

(defun vwalk-groups (view &rest keys)
  (apply #'map-reduced-view
         (lambda (key id value) (declare (ignore id)) (cons key value))
         'g-person view :collect-p t keys))

(test a-reduced-view-walk-takes-a-range-in-either-order
  "Both ends of a range are in it, and paging counts groups."
  (dolist (backend '(:skip-list :bplus-tree))
    (with-vwalk-graph (g :index-backend backend)
      (vwalk-ages-desc-view)
      (vwalk-people 5)
      (vwalk-people 4)
      (is (equal '((1 . 2) (2 . 2) (3 . 2))
                 (vwalk-groups 'vwalk-ages :start-key 1 :end-key 3)))
      (is (equal '((3 . 2) (4 . 1))
                 (vwalk-groups 'vwalk-ages :start-key 3)))
      (is (equal '((3 . 2) (2 . 2) (1 . 2))
                 (vwalk-groups 'vwalk-ages-desc :start-key 3 :end-key 1)))
      (is (equal '((4 . 1) (3 . 2))
                 (vwalk-groups 'vwalk-ages-desc :end-key 3)))
      (multiple-value-bind (groups found)
          (vwalk-groups 'vwalk-ages :skip 1 :count 2)
        (is (equal '((1 . 2) (2 . 2)) groups))
        (is (= 2 found))))))

(test a-page-of-a-raw-walk-has-no-aggregates
  "MAP-VIEW on a map-reduce view goes past the entries that are no node's,
and they do not count for :SKIP and :COUNT."
  (with-vwalk-graph (g)
    (vwalk-people 4)
    (multiple-value-bind (keys found)
        (map-view (lambda (key id value) (declare (ignore id value)) key)
                  'g-person 'vwalk-ages :collect-p t :skip 1 :count 2)
      (is (equal '(1 2) keys))
      (is (= 2 found)))))

(test a-view-walk-can-include-deleted-nodes
  "With :INCLUDE-DELETED-P the live ones are there as well, where there was
nothing at all.  A commit takes a deleted node's entry out of the view, so
one is left only by a walk that began before."
  (with-vwalk-graph (g)
    (vwalk-people 3)
    (flet ((walk (include-deleted-p)
             (let ((deleted-p nil))
               (vwalk-finishes-p
                g (lambda ()
                    (map-view
                     (lambda (key id value)
                       (declare (ignore id value))
                       (unless deleted-p
                         (setf deleted-p t)
                         (with-transaction ()
                           (mark-deleted
                            (lookup-vertex
                             (cdr (assoc :id (car (last (invoke-graph-view
                                                         'g-person
                                                         'vwalk-by-name)))))))))
                       key)
                     'g-person 'vwalk-by-name :collect-p t
                     :include-deleted-p include-deleted-p))))))
      (is (equal '("p0" "p1" "p2") (walk t)))
      (is (equal '("p0") (walk nil))))))

;;; A rebuild reads the nodes, and a commit writes them before it updates the
;;; views.  So the two must not overlap.

(defun vwalk-rebuild ()
  (regenerate-view *graph* 'g-person 'vwalk-ages)
  (regenerate-view *graph* 'g-person 'vwalk-by-name))

(defun vwalk-rebuild-during (graph commit &optional (rebuild #'vwalk-rebuild))
  "Call REBUILD while COMMIT is past its nodes and not at its views.
=> whether both finished."
  (let ((written (bt:make-semaphore))
        (go-on (bt:make-semaphore))
        (committed (bt:make-semaphore)))
    (setf graph-db::*after-apply-tx-writes-hook*
          (lambda ()
            (bt:signal-semaphore written)
            (bt:wait-on-semaphore go-on :timeout *vwalk-limit*)))
    (vwalk-commit-in-thread graph commit committed)
    (bt:wait-on-semaphore written :timeout *vwalk-limit*)
    ;; The rebuild has to be let go on, so it has a moment to overtake.
    (bt:make-thread (lambda () (sleep 1) (bt:signal-semaphore go-on))
                    :name "vwalk-go-on")
    (and (nth-value 1 (vwalk-finishes-p graph rebuild))
         (bt:wait-on-semaphore committed :timeout *vwalk-limit*)
         t)))

(test a-rebuilt-view-has-a-commit-under-way-once
  "GH #568: the node was counted by the rebuild and again by its commit."
  (with-vwalk-graph (g)
    (vwalk-people 3)
    (is-true (vwalk-rebuild-during
              g (lambda () (vwalk-add "late" 1))))
    (is (equal '((0 . 1) (1 . 2) (2 . 1)) (vwalk-groups 'vwalk-ages)))
    (is (equal '("late" "p0" "p1" "p2") (vwalk-names)))
    (is-true (vwalk-rebuild-during
              g (lambda ()
                  (with-transaction ()
                    (let ((p (copy (lookup-vertex
                                    (cdr (assoc :id (first (invoke-graph-view
                                                            'g-person
                                                            'vwalk-by-name
                                                            :key "p0"))))))))
                      (setf (slot-value p 'age) 2)
                      (save p))))))
    (is (equal '((1 . 2) (2 . 2)) (vwalk-groups 'vwalk-ages)))))

(test a-view-can-be-defined-during-a-commit
  "GH #568: DEF-VIEW on an open graph takes the locks in a commit's order."
  (with-vwalk-graph (g)
    (vwalk-people 2)
    (is-true (vwalk-rebuild-during
              g (lambda () (vwalk-add "late" 1)) #'vwalk-ages-desc-view)
             "the definition or the commit hung")
    (is (equal '((1 . 2) (0 . 1)) (vwalk-groups 'vwalk-ages-desc)))))

(test a-rebuild-is-of-the-live-state
  "Inside a snapshot or a transaction that is older than a commit, a rebuild
put back the values from before it.  Inside a transaction it also took what
that had not committed, and the commit then added it again."
  (dolist (around (list (lambda (fn) (graph-db:with-read-snapshot ()
                                       (funcall fn)))
                        (lambda (fn) (with-transaction ()
                                       (vwalk-add "own" 7)
                                       (funcall fn)))))
    (with-vwalk-graph (g)
      (vwalk-people 2)
      (let ((own-p nil)
            (done (bt:make-semaphore)))
        (is-true
         (nth-value
          1 (vwalk-finishes-p
             g (lambda ()
                 (funcall around
                          (lambda ()
                            (setf own-p (and graph-db::*transaction* t))
                            (vwalk-commit-in-thread
                             g (lambda () (vwalk-add "late" 1)) done)
                            (bt:wait-on-semaphore done :timeout 5)
                            (vwalk-rebuild)))))))
        (is (equal (if own-p
                       '((0 . 1) (1 . 2) (7 . 1))
                       '((0 . 1) (1 . 2)))
                   (vwalk-groups 'vwalk-ages)))))))

(test a-view-can-be-queried-while-it-is-rebuilt
  "INVOKE-GRAPH-VIEW had the view's read lock twice.  A rebuild that came in
between waited for the first, and the second for the rebuild."
  (with-vwalk-graph (g)
    (vwalk-people 3)
    (let ((real (fdefinition 'map-view))
          (rebuilt (bt:make-semaphore))
          (started-p nil))
      (unwind-protect
           (progn
             ;; A generic function: ECL calls others of one file directly.
             (setf (fdefinition 'map-view)
                   (lambda (&rest args)
                     (unless started-p
                       (setf started-p t)
                       (vwalk-commit-in-thread g #'vwalk-rebuild rebuilt)
                       (sleep 1))
                     (apply real args)))
             (is (equal '("p0" "p1" "p2")
                        (mapcar (lambda (hit) (cdr (assoc :key hit)))
                                (vwalk-finishes-p
                                 g (lambda ()
                                     (invoke-graph-view 'g-person
                                                        'vwalk-by-name))))))
             (is-true (bt:wait-on-semaphore rebuilt :timeout 5)
                      "the rebuild hung"))
        (setf (fdefinition 'map-view) real)))))

(defvar *vwalk-in-map* nil "Called by VWALK-LOOKING's map function.")

(defun vwalk-look (person)
  (when *vwalk-in-map* (funcall *vwalk-in-map*))
  (graph-db:with-read-snapshot () (slot-value person 'name)))

(test a-view-whose-map-function-takes-a-snapshot-can-be-defined
  "GH #568: DEF-VIEW on an open graph calls the map function on every node,
and a commit of the type comes in between."
  (with-vwalk-graph (g)
    (vwalk-people 3)
    (let ((committed (bt:make-semaphore))
          (started-p nil))
      (unwind-protect
           (progn
             (setf *vwalk-in-map*
                   (lambda ()
                     (unless started-p
                       (setf started-p t)
                       (vwalk-commit-in-thread
                        g (lambda () (vwalk-add "late" 9)) committed)
                       (sleep 1))))
             (is-true (nth-value
                       1 (vwalk-finishes-p
                          g (lambda ()
                              (def-view vwalk-looking :lessp
                                  (g-person :graph-db-integration-test)
                                (:map (lambda (p)
                                        (yield (vwalk-look p) nil)))))))
                      "the definition hung")
             (is-true (bt:wait-on-semaphore committed :timeout *vwalk-limit*)
                      "the commit hung")
             (is (equal '("late" "p0" "p1" "p2")
                        (map-view (lambda (key id value)
                                    (declare (ignore id value))
                                    key)
                                  'g-person 'vwalk-looking :collect-p t))))
        (setf *vwalk-in-map* nil)))))
