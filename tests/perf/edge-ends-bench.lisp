;;;; A claim about a claim, stored three ways on the same data (GH #632;
;;;; design docs/superpowers/specs/2026-12-16-edge-ends-design.md,
;;;; section 7).  Key record: the rules layer's DERIVATION record, as
;;;; it writes and reads it.  Link claim: a link claim from the citing
;;;; claim to the cited.  Bare edge: a slotless edge between the two.
;;;; Own graph name and schema.  Reported, not gated.

(in-package #:graph-db/perf-test)

(defparameter *eb-graph-name* :graph-db-perf-edge-ends)

(eval-when (:load-toplevel :execute)
  (setf (gethash *eb-graph-name* *schema-node-metadata*) nil))

(graph-db.spacetime:def-source eb-thing :graph-db-perf-edge-ends
    ((thing-id :initarg :thing-id :accessor eb-thing-id))
  :identity     (:namespace :eb-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "perf fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(graph-db.spacetime:def-claim-classes eb-fact :graph-db-perf-edge-ends
  :links t)
(graph-db.spacetime:def-claim-link eb-fact eb-knows
  :graph-db-perf-edge-ends)
(graph-db.spacetime:def-claim-link eb-fact eb-rests-on
  :graph-db-perf-edge-ends)
(graph-db:def-edge eb-bare () () :graph-db-perf-edge-ends)
(graph-db.rules:def-rules-schema :graph-db-perf-edge-ends)

(defmacro with-eb-graph ((g) &body body)
  (let ((d (gensym "DIR")))
    `(with-temp-directory (,d)
       (let ((,g (make-graph *eb-graph-name* (namestring ,d)
                             :buffer-pool-size 4000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun eb-key (i) (format nil "t-~D" i))

(defun eb-insert-facts (g n per &key (batch 500))
  "N things, then PER EB-KNOWS link claims out of each.  => the claims'
ids, a vector in the order written."
  (let ((i 0))
    (loop while (< i n) do
      (graph-db:with-transaction ()
        (dotimes (k (min batch (- n i)))
          (make-eb-thing :thing-id (eb-key i))
          (incf i)))))
  (let ((ids (make-array (* n per) :fill-pointer 0))
        (j 0)
        (m (* n per)))
    (loop while (< j m) do
      (graph-db:with-transaction ()
        (dotimes (k (min batch (- m j)))
          (multiple-value-bind (s d) (floor j per)
            (vector-push
             (graph-db:id
              (graph-db.spacetime:make-claim
               'eb-fact :graph g
               :subject-namespace :eb-things :subject-key (eb-key s)
               :relation "eb-knows"
               :object-namespace :eb-things
               :object-key (eb-key (mod (+ s d 1) n))
               :producer "bench" :standing :observed))
             ids))
          (incf j))))
    ids))

(defun eb-premise-index (x turn derived)
  "The fact the derived fact X cites on TURN: one of the second half."
  (+ derived (mod (+ (* 3 x) (* 7 turn)) derived)))

(defun eb-cite-key (g citing cited)
  (declare (ignorable g))
  (graph-db.rules::make-derivation-binary
   :graph g :subject-namespace :claim
   :subject-key (graph-db.spacetime:claim-identity-key citing)
   :relation "derived-from"
   :object-namespace :claim
   :object-key (graph-db.spacetime:claim-identity-key cited)
   :producer "rule/eb" :rule-version "1" :method nil
   :standing :inferred))

(defun eb-cite-link (g citing cited)
  (graph-db.spacetime:make-claim
   'eb-fact :graph g :subject-namespace :claim
   :subject-key (graph-db.spacetime:claim-identity-key citing)
   :relation "eb-rests-on"
   :object-namespace :claim
   :object-key (graph-db.spacetime:claim-identity-key cited)
   :producer "rule/eb" :rule-version "1" :standing :inferred
   :subject-node citing :object-node cited))

(defun eb-cite-bare (g citing cited)
  (make-eb-bare :graph g :from citing :to cited))

(defun eb-ends (g node class direction)
  "The far ends of NODE's CLASS edges going DIRECTION, as nodes: read
past the walk's test, as a reader of provenance reads."
  (let ((out '()))
    (graph-db:map-edges
     (lambda (e)
       (unless (graph-db:deleted-p e)
         (let ((far (graph-db:lookup-edge-end
                     (if (eq direction :out)
                         (graph-db:to e)
                         (graph-db:from e))
                     :graph g)))
           (when far (push far out)))))
     g :vertex node :direction direction :edge-type class
       :include-deleted-p t)
    out))

(defun eb-key-premises-in-family (g claim)
  "PREMISES-OF with the cited claim's family known: one index read a
record and not one a registered family.  What a key record could cost
at best."
  (let ((out '()))
    (dolist (r (graph-db.spacetime:claims-touching
                g 'graph-db.rules::derivation :claim
                (graph-db.spacetime:claim-identity-key claim)
                :role :subject :relation "derived-from"))
      (let ((key (graph-db.spacetime:claim-object-key r)))
        (multiple-value-bind (producer namespace subject relation)
            (graph-db.spacetime:split-claim-identity-key key)
          (declare (ignore producer))
          (dolist (c (graph-db:index-lookup
                      g 'eb-fact
                      '(graph-db.spacetime::subject-namespace
                        graph-db.spacetime::subject-key
                        graph-db.spacetime::relation)
                      (list namespace subject relation)))
            (when (string= key
                           (graph-db.spacetime:claim-identity-key c))
              (push c out))))))
    out))

(defun eb-checked-ends (g node class direction)
  "EB-ENDS through the engine's liveness test: each edge's far end is
looked up, and for an end that is an edge its own two ends."
  (let ((graph-db::*edge-liveness-only* t)
        (out '()))
    (graph-db:map-edges
     (lambda (e)
       (let ((far (graph-db:lookup-edge-end
                   (if (eq direction :out)
                       (graph-db:to e)
                       (graph-db:from e))
                   :graph g)))
         (when far (push far out))))
     g :vertex node :direction direction :edge-type class)
    out))

(defun eb-store-bytes (g)
  "The size of every file of G's directory: the tables' rows too,
which the allocator regions do not hold.  Files grow in steps."
  (let ((sum 0))
    (uiop:collect-sub*directories
     (uiop:ensure-directory-pathname (graph-db::location g))
     (constantly t) (constantly t)
     (lambda (dir)
       (dolist (f (uiop:directory-files dir))
         (incf sum (file-size f)))))
    sum))

(defstruct eb-way name write premises dependents checked)

(defun eb-ways ()
  (list
   (make-eb-way
    :name "key" :write #'eb-cite-key
    :premises (lambda (g c) (graph-db.rules:premises-of g c))
    :dependents (lambda (g c) (graph-db.rules:dependents-of g c)))
   (make-eb-way
    :name "link" :write #'eb-cite-link
    :premises (lambda (g c) (eb-ends g c 'eb-rests-on :out))
    :dependents (lambda (g c) (eb-ends g c 'eb-rests-on :in))
    :checked (lambda (g c) (eb-checked-ends g c 'eb-rests-on :out)))
   (make-eb-way
    :name "bare" :write #'eb-cite-bare
    :premises (lambda (g c) (eb-ends g c 'eb-bare :out))
    :dependents (lambda (g c) (eb-ends g c 'eb-bare :in))
    :checked (lambda (g c) (eb-checked-ends g c 'eb-bare :out)))))

(defvar *eb-shape* 10
  "How many facts each thing is the subject of, in the run at hand:
the hits a key's index read returns before the one it wants.")

(defun eb-label (way case)
  (format nil "eb~D-~A-~A" *eb-shape* (eb-way-name way) case))

(defparameter *eb-read-passes* 40
  "Timed passes over the read set: one pass of an edge read is too
short to time.")

(defun eb-timed-reads (label nodes fn)
  "One untimed pass of FN over NODES, counting what it returns, then
*EB-READ-PASSES* timed.  => the count: the ways must agree on it."
  (let ((sum 0))
    (dolist (n nodes) (incf sum (length (funcall fn n))))
    (timed-ops (label (* *eb-read-passes* (length nodes)))
      (dotimes (i *eb-read-passes*)
        (dolist (n nodes) (funcall fn n))))
    sum))

(defun eb-run-way (way n per turns reads)
  "Every case for WAY on one fresh store: N things, PER facts out of
each; the first half of the facts each cites TURNS of the second."
  (with-eb-graph (g)
    (let* ((ids (eb-insert-facts g n per))
           (derived (floor (length ids) 2))
           (citations (* derived turns))
           (before (ce-allocated g))
           (files (eb-store-bytes g))
           (x 0))
      (flet ((fact (i) (graph-db:lookup-edge (aref ids i) :graph g)))
        (timed-ops ((eb-label way "write") citations)
          (loop while (< x derived) do
            (graph-db:with-transaction ()
              (dotimes (k (min 250 (- derived x)))
                (let ((citing (fact x)))
                  (dotimes (turn turns)
                    (funcall (eb-way-write way) g citing
                             (fact (eb-premise-index x turn derived)))))
                (incf x)))))
        (record (eb-label way "bytes")
                :per-citation (round (- (ce-allocated g) before)
                                     citations)
                :files-per-citation (round (- (eb-store-bytes g) files)
                                           citations))
        (let ((citing (loop for i below reads collect (fact i)))
              (cited (loop for i below reads
                           collect (fact (+ derived i)))))
          (record (eb-label way "returned")
                  :premises (eb-timed-reads
                             (eb-label way "premises") citing
                             (lambda (c)
                               (funcall (eb-way-premises way) g c)))
                  :dependents (eb-timed-reads
                               (eb-label way "dependents") cited
                               (lambda (c)
                                 (funcall (eb-way-dependents way) g c))))
          (when (eb-way-checked way)
            (record (eb-label way "returned-checked")
                    :premises (eb-timed-reads
                               (eb-label way "premises-checked") citing
                               (lambda (c)
                                 (funcall (eb-way-checked way) g c)))))
          (when (string= "key" (eb-way-name way))
            (record (eb-label way "returned-in-family")
                    :premises (eb-timed-reads
                               (eb-label way "premises-in-family") citing
                               (lambda (c)
                                 (eb-key-premises-in-family g c))))))))))

(defun eb-rotated (list by)
  (let ((k (mod by (length list))))
    (append (nthcdr k list) (subseq list 0 k))))

(defun bench-edge-ends ()
  "GH #632: a claim about a claim as a key record, as a link claim and
as a bare edge, on the same data.  Two shapes: ten facts out of each
thing, and one.  The ways go in an order EB_ROUND rotates, so over
three rounds each way is first, second and last once."
  (let ((facts (scale 20000 2000)) (turns 2) (reads (scale 500 50))
        (round (parse-integer (or (uiop:getenv "EB_ROUND") "0"))))
    (record "eb-families"
            :registered (hash-table-count
                         graph-db.spacetime::*claim-families*))
    (dolist (per '(10 1))
      (let ((*eb-shape* per))
        (dolist (way (eb-rotated (eb-ways) round))
          (eb-run-way way (floor facts per) per turns reads))))))
