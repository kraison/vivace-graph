;;;; Vector search on a device finds what the device holds (GH #567).
;;;;
;;;; What a hub sends and what it purges reached every index of the device but
;;;; the vector segments.  The ops are applied as the device's writer does, with
;;;; no transport.

(in-package #:graph-db/test)

(def-suite peer-vector-suite
  :description "The vector segments of a device."
  :in graph-db-suite)

(in-suite peer-vector-suite)

(defparameter *pv-graph-name* :graph-db-peer-vector-test)
(defparameter *pv-hub-origin* (id16 8))

(eval-when (:load-toplevel :execute)
  (setf (gethash *pv-graph-name* graph-db::*schema-node-metadata*) nil))

(def-vertex pv-doc ()
  ((title) (embedding :vector-index t))
  :graph-db-peer-vector-test)

(def-edge pv-cites ()
  ((embedding :vector-index t))
  :graph-db-peer-vector-test)

(defun pv-vec (&rest numbers)
  (map '(simple-array single-float (*))
       (lambda (n) (coerce n 'single-float))
       numbers))

(defun pv-open (opener dir)
  (funcall opener *pv-graph-name* dir
           :peer-role :device :origin-id (id16 3)
           :peer-host "localhost" :replication-port 0 :buffer-pool-size 1000))

(defmacro with-pv-device ((g dir) &body body)
  "An on-disk device bound to G and *GRAPH*.  BODY may close it and set G to
another."
  `(with-temp-directory (temp)
     (let* ((,dir (namestring temp))
            (,g (pv-open #'make-graph ,dir)))
       (unwind-protect (let ((*graph* ,g)) ,@body)
         (close-graph ,g :snapshot-p nil)))))

(defun pv-node (graph id data &key from to)
  "A pv-doc, or with FROM and TO a pv-cites, as it comes off the wire."
  (let* ((kind (if from :edge :vertex))
         (class (if from 'pv-cites 'pv-doc))
         (n (let ((graph-db::*initializing-node* t))
              (make-instance class :id id :revision 0
                                   :type-id (graph-db::node-type-id
                                             (graph-db::lookup-node-type-by-name
                                              class kind :graph graph))))))
    (setf (graph-db::data n) data
          (graph-db::bytes n) (graph-db::serialize data))
    (when from
      (setf (from n) from (to n) to))
    n))

(defvar *pv-epoch* 7000 "The hub's epoch, and its clock.")

(defun pv-ship (graph id data &rest ends)
  "Apply the node ID as a hub ships it.  => ID"
  (graph-db::apply-peer-create-writes
   graph (incf *pv-epoch*)
   (list (make-instance 'graph-db::tx-create
                        :node (apply #'pv-node graph id data ends)))
   *pv-hub-origin*)
  id)

(defun pv-stream (graph write)
  "Apply WRITE as an op from the hub's feed."
  (graph-db::apply-peer-authored-op
   graph (graph-db::make-peer-op
          :kind :authored :op-id (graph-db::gen-op-id)
          :origin *pv-hub-origin* :lamport (incf *pv-epoch*)
          :tx-id *pv-epoch* :writes (list write))))

(defun pv-update (graph id old new)
  "The write of an edit of node ID, from the data OLD to NEW."
  (flet ((node (data)
           (let ((n (pv-node graph id data)))
             ;; As on the wire: it is of a node its author had written.
             (setf (graph-db::written-p n) t)
             n)))
    (make-instance 'graph-db::tx-update :node (node new) :old-node (node old))))

(defun pv-edit (graph id old new)
  (pv-stream graph (pv-update graph id old new)))

(defun pv-hits (graph vector &optional (class 'pv-doc))
  "The ids found, nearest first."
  (mapcar #'cdr (vector-search graph class 'embedding vector 10)))

(defun pv-data (title &rest numbers)
  `((:title . ,title) (:embedding . ,(apply #'pv-vec numbers))))

(test a-device-finds-the-nodes-it-is-sent
  (with-pv-device (g dir)
    (let ((mine (id (with-transaction ()
                      (make-pv-doc :title "mine" :embedding (pv-vec 1 0)))))
          (shipped (pv-ship g (gen-id) (pv-data "shipped" 0.9 0.1)))
          (streamed (gen-id)))
      (pv-stream g (make-instance
                    'graph-db::tx-create
                    :node (pv-node g streamed (pv-data "streamed" 0 1))))
      (is (equalp (list mine shipped streamed) (pv-hits g (pv-vec 1 0))))
      ;; And after a reopen.
      (close-graph g :snapshot-p nil)
      (setf g (pv-open #'open-graph dir))
      (is (equalp (list mine shipped streamed) (pv-hits g (pv-vec 1 0)))))))

(test a-device-follows-the-hub-s-edits-of-a-vector
  (with-pv-device (g dir)
    (let* ((old (pv-data "a" 1 0))
           (a (pv-ship g (gen-id) old))
           (b (pv-ship g (gen-id) (pv-data "b" 0.5 0.5))))
      (is (equalp (list a b) (pv-hits g (pv-vec 1 0))))
      (pv-edit g a old (pv-data "a" 0 1))
      (is (equalp (list b a) (pv-hits g (pv-vec 1 0))) "moved by an edit")
      (pv-ship g b (pv-data "b" -1 0))
      (is (equalp (list a b) (pv-hits g (pv-vec 1 0))) "shipped again")
      (pv-edit g a (pv-data "a" 0 1) '((:title . "a")))
      (is (equalp (list b) (pv-hits g (pv-vec 1 0))) "cleared")
      (let ((gone (pv-node g b '())))
        (setf (graph-db::deleted-p gone) t)
        (pv-stream g (make-instance 'graph-db::tx-delete
                                    :node gone
                                    :old-node (pv-node g b '()))))
      (is (null (pv-hits g (pv-vec 1 0))) "deleted"))))

(defun pv-file-has-p (dir octets &optional (class "pv-doc"))
  "Are OCTETS in the segment file of CLASS?"
  (with-open-file (in (format nil "~A/vseg-~A-embedding.dat" dir class)
                      :element-type '(unsigned-byte 8))
    (let ((all (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence all in)
      (and (search octets all) t))))

(defun pv-octets (number)
  "NUMBER as a segment has it."
  (let ((bits (ieee-floats:encode-float32 (coerce number 'single-float))))
    (coerce (loop for i below 4 collect (ldb (byte 8 (* 8 i)) bits))
            '(vector (unsigned-byte 8)))))

(test a-purged-node-is-not-found-and-not-in-the-segment
  "Nor is a vector it once had: what a device may no longer see must not be
read off its files."
  (with-pv-device (g dir)
    (let* ((edited (pv-data "a" 0.1234567 0.7654321))
           (a (pv-ship g (gen-id) edited))
           (b (pv-ship g (gen-id) (pv-data "b" 0.2345671 0.5)))
           (kept (pv-ship g (gen-id) (pv-data "kept" 0.3456712 0.5)))
           (link (pv-ship g (gen-id) `((:embedding . ,(pv-vec 0.4567123 1)))
                          :from b :to kept)))
      (is (equalp (list link) (pv-hits g (pv-vec 1 0) 'pv-cites)))
      ;; A's vector is cleared first, and is out of the segment by then.
      (pv-edit g a edited '((:title . "a")))
      (graph-db::apply-peer-purge g (list a b link))
      (is (equalp (list kept) (pv-hits g (pv-vec 1 0))))
      (is (null (pv-hits g (pv-vec 1 0) 'pv-cites)))
      (close-graph g :snapshot-p nil)
      (is-true (pv-file-has-p dir kept))
      (is-true (pv-file-has-p dir (pv-octets 0.3456712)))
      (dolist (octets (list a b (pv-octets 0.1234567) (pv-octets 0.7654321)
                            (pv-octets 0.2345671)))
        (is-false (pv-file-has-p dir octets)))
      (dolist (octets (list link (pv-octets 0.4567123)))
        (is-false (pv-file-has-p dir octets "pv-cites")))
      (setf g (pv-open #'open-graph dir))
      (is (equalp (list kept) (pv-hits g (pv-vec 1 0)))))))

(test a-device-follows-the-hub-to-another-width
  "A hub that changes its embedding model clears every vector, drops the
segment and fills it at the new width.  A device can be sent a node of the new
width while it has others of the old."
  (with-pv-device (g dir)
    (let* ((old-a (pv-data "a" 1 0))
           (old-b (pv-data "b" 0 1))
           (a (pv-ship g (gen-id) old-a))
           (b (pv-ship g (gen-id) old-b))
           (c (pv-ship g (gen-id) (pv-data "c" 1 0 0))))
      (is (equalp (list c) (pv-hits g (pv-vec 1 0 0))))
      (pv-edit g a old-a (pv-data "a" 0.9 0.1 0))
      (pv-edit g b old-b '((:title . "b")))
      (pv-edit g b '((:title . "b")) (pv-data "b" 0 1 0))
      (is (equalp (list c a b) (pv-hits g (pv-vec 1 0 0))))
      (close-graph g :snapshot-p nil)
      (setf g (pv-open #'open-graph dir))
      (is (equalp (list c a b) (pv-hits g (pv-vec 1 0 0)))))))

(test a-vector-the-device-keeps-does-not-set-the-width
  "The hub's op changes two vectors to another width, and the device has a later
edit of one of them.  That one is left out; it ended the pull with an error."
  (with-pv-device (g dir)
    (let* ((a (pv-ship g (gen-id) (pv-data "a" 1 0)))
           (b (pv-ship g (gen-id) (pv-data "b" 0 1))))
      ;; Later than the op, which is stamped 1.
      (graph-db::peer-observe-lamport g 10)
      (with-transaction ()
        (let ((n (copy (lookup-vertex a))))
          (setf (slot-value n 'embedding) (pv-vec 0.5 0.5))
          (save n)))
      (graph-db::apply-peer-authored-op
       g (graph-db::make-peer-op
          :kind :authored :op-id (graph-db::gen-op-id)
          :origin *pv-hub-origin* :lamport 1 :tx-id (incf *pv-epoch*)
          :writes (list (pv-update g a (pv-data "a" 1 0) (pv-data "a2" 1 0 0))
                        (pv-update g b (pv-data "b" 0 1) (pv-data "b" 0 1 0)))))
      (is (equalp (pv-vec 0.5 0.5) (slot-value (lookup-vertex a) 'embedding)))
      (is (equal "a2" (slot-value (lookup-vertex a) 'title)))
      (is (equalp (list b) (pv-hits g (pv-vec 1 0 0))))
      ;; Nor does an edit of another field bring the old width back.
      (pv-edit g a '((:title . "a2")) '((:title . "a3")))
      (is (equal "a3" (slot-value (lookup-vertex a) 'title)))
      (is (equalp (list b) (pv-hits g (pv-vec 1 0 0)))))))

(test a-device-follows-an-edit-to-another-width
  (with-pv-device (g dir)
    (let ((a (pv-ship g (gen-id) (pv-data "a" 1 0)))
          (b (pv-ship g (gen-id) (pv-data "b" 0 1))))
      (pv-edit g b (pv-data "b" 0 1) (pv-data "b" 0 1 0))
      (is (equalp (list b) (pv-hits g (pv-vec 1 0 0))))
      (pv-edit g a (pv-data "a" 1 0) (pv-data "a" 1 0 0))
      (is (equalp (list a b) (pv-hits g (pv-vec 1 0 0)))))))

(defun pv-reopen-killed (graph dir)
  "Close GRAPH, take the mark of a clean close from its segment, and open it."
  (let ((path (graph-db::%segment-file graph 'pv-doc 'embedding)))
    (close-graph graph :snapshot-p nil)
    (graph-db::munmap-file
     (graph-db::segment-mmap (graph-db::open-vector-segment path)))
    (handler-bind ((warning #'muffle-warning))
      (pv-open #'open-graph dir))))

(test a-device-killed-between-two-widths-opens
  "The segment is built again from the nodes, and takes those of the width it
had.  One of another width ended the open."
  (with-pv-device (g dir)
    (let* ((a (pv-ship g (gen-id) (pv-data "a" 1 0)))
           (c (pv-ship g (gen-id) (pv-data "c" 1 0 0))))
      (declare (ignorable a))
      (setf g (pv-reopen-killed g dir))
      (is (equalp (list c) (pv-hits g (pv-vec 1 0 0)))))))

(test a-device-killed-with-no-node-of-the-width-opens
  "The nodes have two other widths.  The first that is found is taken."
  (with-pv-device (g dir)
    (let ((a (pv-ship g (gen-id) (pv-data "a" 1 0)))
          (b (pv-ship g (gen-id) (pv-data "b" 1 0 0))))
      (graph-db::apply-peer-purge
       g (list (pv-ship g (gen-id) (pv-data "c" 1 0 0 0))))
      (setf g (pv-reopen-killed g dir))
      (let ((width (graph-db::segment-dimension
                    (gethash '(pv-doc . embedding)
                             (graph-db::vector-segments g)))))
        (is (equalp (ecase width (2 (list a)) (3 (list b)))
                    (pv-hits g (if (= width 2)
                                   (pv-vec 1 0)
                                   (pv-vec 1 0 0)))))))))

(test the-segments-of-a-device-can-be-built-again
  "For a device that synced before this: it misses what it was sent, and has
what was purged."
  (with-pv-device (g dir)
    (let* ((a (pv-ship g (gen-id) (pv-data "a" 1 0)))
           (b (pv-ship g (gen-id) (pv-data "b" 0 1)))
           (segment (gethash '(pv-doc . embedding)
                             (graph-db::vector-segments g))))
      (graph-db::segment-remove segment a)
      (graph-db::segment-put segment (gen-id) (pv-vec 1 0))
      (regenerate-vector-segments g)
      (is (equalp (list a b) (pv-hits g (pv-vec 1 0)))))))

(test segments-are-built-again-from-the-live-nodes
  "Inside a snapshot that is older than an edit, the old vector came back."
  (with-pv-device (g dir)
    (let ((a (pv-ship g (gen-id) (pv-data "a" 1 0)))
          (b (pv-ship g (gen-id) (pv-data "b" 0.5 0.5)))
          (done (bt:make-semaphore)))
      (graph-db:with-read-snapshot ()
        (bt:make-thread
         (lambda ()
           (let ((*graph* g))
             (with-transaction ()
               (let ((n (copy (lookup-vertex a))))
                 (setf (slot-value n 'embedding) (pv-vec 0 1))
                 (save n))))
           (bt:signal-semaphore done))
         :name "pv-commit")
        (is-true (bt:wait-on-semaphore done :timeout 10))
        (is (= 2 (regenerate-vector-segments g))))
      (is (equalp (list b a) (pv-hits g (pv-vec 1 0)))))))

;;; A device's replay of its own op on a node that is not in the store
;;; (GH #10121): what a restore from an older checkpoint leaves of a pull.

(defun pv-titles (g)
  (sort (map-vertices (lambda (v) (slot-value v 'title)) g
                      :collect-p t :vertex-type 'pv-doc)
        #'string<))

(defun pv-unpushed (g)
  "How many ops of its own the device G has to push."
  (let ((n 0))
    (graph-db::map-unpushed-ops (lambda (&rest packets)
                                  (declare (ignore packets))
                                  (incf n))
                                g)
    n))

(defun pv-marks (g)
  "Whether the device G's two marks of a lost pull are down: the
pull's, then the full sync's."
  (list (and (probe-file (graph-db::peer-pull-pending-file g)) t)
        (and (probe-file (graph-db::peer-resync-needed-file g)) t)))

(defun %pv-replay-after-lost-pull (kind check)
  "Ship a node to a device on disk, make the device's own op of KIND
on it (:update, :delete or :edge), take the node out of the files with
no record, and open the store so that the op is replayed.  CHECK is
called with the open graph, the node's id and the op's own node's id."
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (pv-open #'make-graph dir))
           (pulled (gen-id))
           (own nil))
      (unwind-protect
           (let ((*graph* g))
             (pv-ship g pulled (pv-data "pulled" 0.5 0.5))
             (ecase kind
               (:update
                (with-transaction ()
                  (let ((copy (copy (lookup-vertex pulled))))
                    (setf (slot-value copy 'title) "edited")
                    (save copy))))
               (:delete
                (with-transaction ()
                  (mark-deleted (lookup-vertex pulled))))
               (:edge
                (let ((mine (with-transaction ()
                              (make-pv-doc :title "mine"
                                           :embedding (pv-vec 1 0)))))
                  (setf own
                        (id (with-transaction ()
                              (make-pv-cites
                               :from mine :to (lookup-vertex pulled)
                               :embedding (pv-vec 0 1))))))))
             (graph-db::apply-peer-purge g (list pulled))
             (assert (null (lookup-vertex pulled))))
        (close-graph g :snapshot-p nil))
      (leave-last-commit-to-replay g)
      (let ((again (pv-open #'open-graph dir)))
        (unwind-protect
             (let ((*graph* again))
               (funcall check again pulled own))
          (close-graph again :snapshot-p nil))))))

(test a-device-s-replayed-update-of-a-node-that-is-gone-makes-it
  (%pv-replay-after-lost-pull
   :update
   (lambda (g pulled own)
     (declare (ignore own))
     (let ((node (lookup-vertex pulled)))
       (is-true node)
       (is (equal "edited" (and node (slot-value node 'title)))))
     (is (equal '("edited") (pv-titles g)))
     (is-true (member pulled (pv-hits g (pv-vec 0.5 0.5))
                      :test #'equalp))
     (is (= 1 (pv-unpushed g)))
     ;; A pull was lost, restore or none: a full sync is due.
     (is (equal '(t t) (pv-marks g))))))

(test a-device-s-replayed-delete-of-a-node-that-is-gone-is-dropped
  (%pv-replay-after-lost-pull
   :delete
   (lambda (g pulled own)
     (declare (ignore own))
     (is (null (lookup-vertex pulled)))
     (is (equal '() (pv-titles g)))
     (is (= 1 (pv-unpushed g)))
     (is (equal '(t t) (pv-marks g))))))

(test a-device-s-replayed-edge-to-a-node-that-is-gone-opens
  "It passed before the rule: an edge's create reads no end."
  (%pv-replay-after-lost-pull
   :edge
   (lambda (g pulled own)
     (is-true (lookup-edge own))
     (is (null (lookup-vertex pulled)))
     ;; Nothing was reconciled: the replay saw no loss.
     (is (equal '(nil nil) (pv-marks g))))))

(defun %pv-replay-of-a-lost-edge (kind check)
  "As %PV-REPLAY-AFTER-LOST-PULL for a pulled edge between two pulled
vertices: the device's own op of KIND on the edge is replayed when the
edge is not in the store.  CHECK is called with the open graph, the
edge's id and its two ends' ids."
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (pv-open #'make-graph dir))
           (from (gen-id)) (to (gen-id)) (edge (gen-id)))
      (unwind-protect
           (let ((*graph* g))
             (pv-ship g from (pv-data "from" 1 0))
             (pv-ship g to (pv-data "to" 0 1))
             (pv-ship g edge `((:embedding . ,(pv-vec 0.5 0.5)))
                      :from from :to to)
             (ecase kind
               (:update
                (with-transaction ()
                  (let ((copy (copy (lookup-edge edge))))
                    (setf (slot-value copy 'embedding) (pv-vec 0.25 0.75))
                    (save copy))))
               (:delete
                (with-transaction ()
                  (mark-deleted (lookup-edge edge)))))
             (graph-db::apply-peer-purge g (list edge))
             (assert (null (lookup-edge edge))))
        (close-graph g :snapshot-p nil))
      (leave-last-commit-to-replay g)
      (let ((again (pv-open #'open-graph dir)))
        (unwind-protect
             (let ((*graph* again))
               (funcall check again edge from to))
          (close-graph again :snapshot-p nil))))))

(test a-device-s-replayed-update-of-an-edge-that-is-gone-makes-it
  (%pv-replay-of-a-lost-edge
   :update
   (lambda (g edge from to)
     (is-true (lookup-edge edge))
     (is (equalp (list edge)
                 (mapcar #'id (outgoing-edges (lookup-vertex from)))))
     (is (equalp (list edge)
                 (mapcar #'id (incoming-edges (lookup-vertex to)))))
     (is (equalp (list edge)
                 (pv-hits g (pv-vec 0.25 0.75) 'pv-cites)))
     (is (equal '(t t) (pv-marks g))))))

(test a-device-s-replayed-delete-of-an-edge-that-is-gone-is-dropped
  (%pv-replay-of-a-lost-edge
   :delete
   (lambda (g edge from to)
     (declare (ignore to))
     (is (null (lookup-edge edge)))
     (is (null (outgoing-edges (lookup-vertex from))))
     (is (equal '(t t) (pv-marks g))))))

(test reconcile-absent-writes-keeps-a-delete-of-a-node-the-list-makes
  "A transaction can make a node and delete it: both writes are in its
record, the create first, and the node is not in the store yet."
  (with-pv-device (g dir)
    (flet ((a-node (id title) (pv-node g id (pv-data title 1 0)))
           (a-write (class node)
             (make-instance class :node node :old-node node)))
      (let* ((x (gen-id)) (y (gen-id)) (z (gen-id))
             (w (pv-ship g (gen-id) (pv-data "w" 0 1)))
             (create-x (make-instance 'graph-db::tx-create
                                      :node (a-node x "x")))
             (delete-x (a-write 'graph-db::tx-delete (a-node x "x")))
             (update-y (pv-update g y (pv-data "y" 1 0)
                                  (pv-data "y2" 1 0)))
             (delete-z (a-write 'graph-db::tx-delete (a-node z "z")))
             (update-w (pv-update g w (pv-data "w" 0 1)
                                  (pv-data "w2" 0 1)))
             (result (graph-db::reconcile-absent-writes
                      (list create-x delete-x update-y delete-z update-w)
                      g)))
        (is (= 4 (length result)))
        ;; The second value: a write was changed or left out.
        (is-true (nth-value 1 (graph-db::reconcile-absent-writes
                               (list update-y) g)))
        (is-true (nth-value 1 (graph-db::reconcile-absent-writes
                               (list delete-z) g)))
        (is-false (nth-value 1 (graph-db::reconcile-absent-writes
                                (list create-x delete-x update-w) g)))
        (is (eq create-x (first result)))
        (is (eq delete-x (second result)))
        (is (eq 'graph-db::tx-create (type-of (third result))))
        (is (equalp y (id (graph-db::node (third result)))))
        (is (eq update-w (fourth result)))
        ;; A later write of a node that an update made.
        (let ((twice (graph-db::reconcile-absent-writes
                      (list update-y delete-x) g)))
          (is (= 1 (length twice))))
        (let ((after (graph-db::reconcile-absent-writes
                      (list update-y
                            (a-write 'graph-db::tx-delete (a-node y "y2")))
                      g)))
          (is (= 2 (length after)))
          (is (eq 'graph-db::tx-delete (type-of (second after)))))))))

(test a-device-s-replay-of-a-node-made-and-deleted-leaves-a-tombstone
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (pv-open #'make-graph dir))
           (made nil))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction ()
               (let ((n (make-pv-doc :title "brief"
                                     :embedding (pv-vec 1 0))))
                 (setf made (id n))
                 (mark-deleted n)))
             (is-true (lookup-vertex made))
             ;; As a restore from an older checkpoint leaves it.
             (graph-db::apply-peer-purge g (list made))
             (is (null (lookup-vertex made))))
        (close-graph g :snapshot-p nil))
      (leave-last-commit-to-replay g)
      (let ((again (pv-open #'open-graph dir)))
        (unwind-protect
             (let* ((*graph* again)
                    (node (lookup-vertex made)))
               (is-true node)
               (is-true (and node (graph-db::deleted-p node)))
               (is (equal '() (pv-titles again)))
               ;; Nothing was reconciled.
               (is (null (second (pv-marks again)))))
          (close-graph again :snapshot-p nil))))))
