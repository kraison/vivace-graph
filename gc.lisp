(in-package :graph-db)

;;; Mapping graph nodes
(defun %map-version-chain-addresses (fn heap pointer)
  ;; The head block and the data block of each archived version from
  ;; POINTER back along the PREV-POINTERs.
  (loop until (zerop pointer)
        do (funcall fn pointer)
           (multiple-value-bind (d w hw tiw vw vew vvw type-id rev data
                                 epoch prev)
               (deserialize-node-head heap pointer)
             (declare (ignore d w hw tiw vw vew vvw type-id rev epoch))
             (when (> data 0)
               (funcall fn data))
             (setf pointer prev))))

(defun map-live-node-addresses (fn graph)
  "Call FN with every heap address the nodes of GRAPH hold: the data
block of each written node that is not deleted, and the head and data
block of each archived MVCC version behind it.  Read from the stored
heads in one pass of the vertex and edge tables; no node is built
(GH #511).  Trap: an edge counts by its own deleted flag, whatever
became of its endpoints, since its head names its block until it is
deleted itself."
  (let ((heap (heap graph)))
    (flet ((head (file offset)
             (multiple-value-bind (deleted-p written-p hw tiw vw vew vvw
                                   type-id rev data epoch prev)
                 (funcall *node-head-reader* file offset)
               (declare (ignore hw tiw vw vew vvw type-id rev epoch))
               (when (and written-p (not deleted-p))
                 (unless (zerop data)
                   (funcall fn data))
                 (%map-version-chain-addresses fn heap prev)))))
      (map-lhash-value-offsets #'head (vertex-table graph))
      (map-lhash-value-offsets #'head (edge-table graph)))))

;;; Mapping graph index lists
(defun map-index-list-addresses (fn index-list)
  "Call FN with the heap address of each pcons in INDEX-LIST."
  (let ((address (index-list-head index-list)))
    (loop
       (when (zerop address)
         (return))
       (funcall fn address)
       (let ((pcons (deserialize-pcons index-list address)))
         (setf address (%pcons-cdr pcons))))))

(defun map-edge-index-list-addresses (fn graph)
  "Call FN with each index list heap address involved in the edge
indexes (ve-index-in, ve-index-out, vev-index) of GRAPH."
  (let ((in (ve-index-table (ve-index-in graph)))
        (out (ve-index-table (ve-index-out graph)))
        (vev (vev-index-table (vev-index graph))))
    (flet ((map-table (fn table)
             (map-lhash (lambda (cons)
                          (let ((index-list (cdr cons)))
                            (map-index-list-addresses fn index-list)))
                        table)))
      (map-table fn in)
      (map-table fn out)
      (map-table fn vev))))

(defun map-type-index-list-addresses (fn graph)
  "Call FN with the heap address of the index lists of each type index
table index (edge-index, vertex-index) of GRAPH.

The type-index cache is LAZY on every implementation (#46 for ECL originally;
generalized to all of them by #166, since a TYPE-INDEX no longer preallocates
by +MAX-NODE-TYPES+).  MAPHASHing the cache directly would therefore miss the
index-lists of any type not yet touched THIS session -- e.g. right after
OPEN-GRAPH, before any scan -- and this function feeds GC-HEAP's mark phase:
missing a live type here means GC-HEAP reclaims that type's still-live nodes
as garbage.  Enumerate every ASSIGNED type-id instead, materializing each via
GET-TYPE-INDEX-LIST, which lazily deserializes-and-caches on first touch.

The ids the SCHEMA actually holds, not a range: type-ids come from the
system-wide registry as of #186, so a store's are sparse and a DOTIMES up to
a counter would skip live types -- and skipping one here marks its nodes
garbage."
  (flet ((map-idx (idx type-ids)
           (dolist (tid type-ids)
             (let ((il (get-type-index-list idx tid)))
               (when il (map-index-list-addresses fn il))))))
    ;; LIST-*-TYPES already prepends 0, the generic type-id, which is never a
    ;; key in the type-table.
    (map-idx (edge-index graph) (list-edge-types graph))
    (map-idx (vertex-index graph) (list-vertex-types graph))))

(defun map-all-index-list-addresses (fn graph)
  "Call FN with the heap address of the elements of all index lists
used for indexing in GRAPH."
  (map-type-index-list-addresses fn graph)
  (map-edge-index-list-addresses fn graph))

;;; Mapping graph view skip lists -- but view skip lists use their own
;;; heap, not GC'd for now.
(defun map-view-skip-lists (fn graph)
  "Call FN for each view skip list in FN."
  (let ((views-table (views graph)))
    (maphash (lambda (class-name view-group)
               (declare (ignore class-name))
               (maphash (lambda (slot-name view)
                          (declare (ignore slot-name))
                          (let ((skip-list (view-skip-list view)))
                            (funcall fn skip-list)))
                        (view-group-table view-group)))
             views-table)))

(defun map-all-view-skip-list-addresses (fn graph)
  "Call FN for each heap address in each view skip list of GRAPH."
  (map-view-skip-lists
   (lambda (skip-list)
     (map-skip-list (lambda (skip-list-node)
                      (funcall fn
                               (%sn-addr skip-list-node)))
                    skip-list))
   graph))

;;; Putting it all together
(defun map-all-heap-allocations (fn graph)
  "Call FN for each 'raw' heap address in GRAPH, determined only by
walking the heap."
  (map-memory (lambda (allocation-data-offset size free?)
                (declare (ignore size free?))
                (funcall fn allocation-data-offset))
              (heap graph)))

(defun map-all-graph-allocations (fn graph)
  "Call FN for each heap address referenced through a data structure
within GRAPH."
  (map-live-node-addresses fn graph)
  (map-all-index-list-addresses fn graph))

(defun heap-allocation-table (graph)
  "Return a hash table mapping each 'raw' heap address of GRAPH to T."
  (let ((table (make-hash-table)))
    (map-all-heap-allocations (lambda (address)
                                (setf (gethash address table) t))
                              graph)
    table))

(defun graph-allocation-table (graph)
  "Return a hash table mapping each heap address referenced through a
data structure in GRAPH to T. Used for debugging, not used in GC."
  (let ((table (make-hash-table)))
    (map-all-graph-allocations (lambda (address)
                                 (setf (gethash address table) t))
                               graph)
    table))

(defun gc-heap (graph)
  "Garbage-collect the heap of GRAPH by calling FREE on any
allocations that are not referenced through any data structure in
GRAPH."
  ;; A memory-graph has no mmap heap (nodes are live objects, DATA-POINTER 0),
  ;; so heap GC is a no-op -- there is nothing to reclaim and (HEAP GRAPH) is NIL.
  ;; Guard so an explicit GC-HEAP on a memory-graph is safe rather than a nil-heap
  ;; dereference.
  (unless (heap graph)
    (return-from gc-heap nil))
  (log:debug "gc-ing graph database heap.")
  (let ((allocation-table (heap-allocation-table graph))
        (heap (heap graph)))
    (map-all-graph-allocations (lambda (pointer)
                                 (remhash pointer allocation-table))
                               graph)
    ;; Past the gate in runs of at most 1,024 frees: it holds no
    ;; manager lock, and a checkpoint comes in between two runs
    ;; (store-gate.lisp, GH #10119).
    (let ((pointers (loop for pointer being the hash-keys
                            of allocation-table
                          collect pointer)))
      (loop while pointers
            do (with-store-gate (graph)
                 (loop repeat 1024
                       while pointers
                       do (let ((pointer (pop pointers)))
                            (log:debug "Freeing ~A" pointer)
                            (free heap pointer)))))))
  (log:debug "gc complete"))
