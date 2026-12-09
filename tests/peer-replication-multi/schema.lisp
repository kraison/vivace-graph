;;;; Shared schema for the 3-process (1 hub + 2 device) peer-replication test.
;;;;
;;;; Loaded IDENTICALLY by the hub and both devices (same schema-digest, same
;;;; node type-ids on the wire).  Models authority-scoped disclosure across MORE
;;;; THAN ONE device, to exercise what the 2-process test cannot: scope isolation
;;;; (A sees data B doesn't, and vice versa), overlap (a node both devices hold),
;;;; per-device re-task purge, and purge -> re-entry (PT-2).
;;;;
;;;; Disclosure is keyed by a per-node TEAM and a per-device SCOPE: a node is
;;;; disclosable to a device iff its TEAM is "both" or equals the device's SCOPE.
;;;; The graph is a closed subgraph rooted at the shared DEPOT:
;;;;
;;;;            depot (both)
;;;;          /     |      \
;;;; inspection-a inspection-b inspection-s inspection-a: team "alpha"
;;;;   (alpha)    (bravo)    (both)          inspection-b: team "bravo"
;;;;    /  \        |          |             inspection-s: team "both"  (shared)
;;;;  fa1  fa2     fb1        fs1
;;;; (alpha)(alpha)(bravo)   (both)
;;;;
;;;; Device A (scope "alpha") holds: depot, inspection-a, fa1, fa2,
;;;; inspection-s, fs1.
;;;; Device B (scope "bravo") holds: depot, inspection-b, fb1, inspection-s,
;;;; fs1.
;;;; Overlap (both hold): depot, inspection-s, fs1. A never sees fb1; B never
;;;; sees fa*.
;;;;
;;;; Note the closed-subgraph reachability: fa* sit UNDER inspection-a (alpha),
;;;; which B cannot traverse -- so even re-teaming fa1 to "bravo" does NOT leak
;;;; it to B
;;;; (the only path runs through an undisclosed inspection). That's the engine
;;;; doing the right thing, and the re-task phases below assert it.

(in-package :graph-db)

(def-vertex m-depot ()
  ((name :type string)
   (team :type string))
  :peer-multi-app)

(def-vertex m-inspection ()
  ((name :type string)
   (team :type string))
  :peer-multi-app)

(def-vertex m-item ()
  ((name   :type string)
   (team   :type string)
   (status :type string)
   (note   :type string)                 ; what a device edits (GH #566)
   (embedding :vector-index t))          ; by its name's last digit (GH #567)
  :peer-multi-app)

(def-edge m-has-inspection () () :peer-multi-app)   ; depot   -> inspection
(def-edge m-has-item   ()               ; inspection -> item
  ((shelf) (checked))
  :peer-multi-app)

;;; Fixed device origin ids known to all three processes (the hub mints them for
;;; real; here constants avoid a side channel).
(defparameter *device-a-origin*
  (make-array 16 :element-type '(unsigned-byte 8)
                 :initial-contents '(10 10 10 10 0 0 0 0 0 0 0 0 0 0 0 1)))
(defparameter *device-b-origin*
  (make-array 16 :element-type '(unsigned-byte 8)
                 :initial-contents '(11 11 11 11 0 0 0 0 0 0 0 0 0 0 0 2)))

;;; The disclosure seam (design §7): disclosable to SCOPE iff team "both" or =SCOPE.
;;; Downward-closed by construction (a child's team is visible wherever its parent
;;; is: alpha/bravo items under same-team inspections under the "both" depot).
(defun peer-multi-disclosable (vertex graph scope)
  (declare (ignore graph))
  (let ((team (slot-value vertex 'team)))
    (or (string= team "both")
        (string= team scope))))

;;; The node that phase 6 edits on two peers at once, as the peer has it:
;;; the item's status and note, and the shelf, the mark and the weight of the
;;; edge to it.
(defun shared-item (graph)
  (first (remove-if-not (lambda (v) (string= "Item-S1" (slot-value v 'name)))
                        (map-vertices #'identity graph
                                      :collect-p t :vertex-type 'm-item))))

(defun shared-item-state (graph)
  (let* ((item (shared-item graph))
         (edge (first (incoming-edges item :graph graph
                                           :edge-type 'm-has-item))))
    (flet ((value (node slot)
             (and (slot-boundp node slot) (slot-value node slot))))
      (list (value item 'status) (value item 'note)
            (value edge 'shelf) (value edge 'checked) (weight edge)))))

(defun edit-shared-item (graph item-slot item-value edge-fn)
  "One transaction: ITEM-SLOT of the item, or its clearing with :UNBOUND, and
what EDGE-FN does to a copy of the edge."
  (with-transaction ()
    (let* ((item (shared-item graph))
           (edge (copy (first (incoming-edges item :graph graph
                                                   :edge-type 'm-has-item))))
           (item (copy item)))
      (if (eq item-value :unbound)
          (slot-makunbound item item-slot)
          (setf (slot-value item item-slot) item-value))
      (funcall edge-fn edge)
      (save item)
      (save edge))))

(defun item-embedding (name)
  "Items of one digit have one vector, and a search finds any of them."
  (let ((digit (digit-char-p (char name (1- (length name))))))
    (coerce (list 1.0 (float digit)) '(simple-array single-float (*)))))

(defun found-items (graph)
  "The names of the items vector search finds, sorted.  NIL for an id that is
not here."
  (sort (mapcar (lambda (hit)
                  (let ((v (lookup-vertex (cdr hit) :graph graph)))
                    (and v (slot-value v 'name))))
                (vector-search graph 'm-item 'embedding
                               (item-embedding "Item-1") 100))
        #'string< :key #'string))
