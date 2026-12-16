;;;; A derived claim and the rule that made it, with and without the
;;;; claim layer's PRODUCER-OF edge between them (GH #646; spec
;;;; docs/superpowers/specs/2026-12-16-producer-edge-design.md, 11).
;;;; Name: a family declared :PRODUCER-LINKS NIL, the producer string
;;;; alone.  Given: the record passed as :PRODUCER-NODE, as a rule run
;;;; passes it.  Found: the engine's own lookup by the producer's name.
;;;; Hand: the edge written by hand on the opted-out family, the floor.
;;;; A rule run, linked and not, by turns.  Own graph name and schema.

(in-package #:graph-db/perf-test)

(defparameter *rr-graph-name* :graph-db-perf-rule-edge)

(eval-when (:load-toplevel :execute)
  (setf (gethash *rr-graph-name* *schema-node-metadata*) nil))

(graph-db.spacetime:def-source rr-thing :graph-db-perf-rule-edge
    ((thing-id :initarg :thing-id :accessor rr-thing-id))
  :identity     (:namespace :rr-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "perf fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(graph-db.spacetime:def-claim-classes rr-fact :graph-db-perf-rule-edge
  :links t)
(graph-db.spacetime:def-claim-link rr-fact rr-knows
  :graph-db-perf-rule-edge)
(graph-db.spacetime:def-claim-classes rr-quiet :graph-db-perf-rule-edge
  :links t :producer-links nil)
(graph-db.spacetime:def-claim-link rr-quiet rr-hears
  :graph-db-perf-rule-edge)
(graph-db.rules:def-rules-schema :graph-db-perf-rule-edge)

(defmacro with-rr-graph ((g) &body body)
  (let ((d (gensym "DIR")))
    `(with-temp-directory (,d)
       (let ((,g (make-graph *rr-graph-name* (namestring ,d)
                             :buffer-pool-size 4000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun rr-key (i) (format nil "t-~D" i))
(defun rr-rule-name (k) (format nil "rr-~D" k))

(defun rr-setup (g things rules &key (batch 500))
  "THINGS things and RULES rule records in G.  => the records, a
vector.  RULE is declared in every bench store: name G."
  (let ((i 0))
    (loop while (< i things) do
      (graph-db:with-transaction ()
        (dotimes (k (min batch (- things i)))
          (make-rr-thing :graph g :thing-id (rr-key i))
          (incf i)))))
  (let ((out (make-array rules)))
    (graph-db:with-transaction ()
      (dotimes (k rules)
        (setf (aref out k)
              (graph-db.rules:make-rule
               :graph g :name (rr-rule-name k) :version "1" :family "rr-fact"
               :head "(claim ?c rr-fact \"rr-things\" ?s
                             \"rr-score\" \"rr-scores\" ?o)"
               :body "(claim ?p rr-fact \"rr-things\" ?s
                             \"rr-seen\" \"rr-scores\" ?o)"))))
    out))

(defvar *rr-kind* :value
  "The derived claim in the run at hand.  :VALUE: a binary vertex claim
whose object is a value, with its SUBJECT-OF edge to its thing.  :LINK:
a link claim, the edge between two things, so the rule's edge starts
at an edge (#632).")

(defun rr-derive (g j things rule family node)
  "Derived claim J of FAMILY, as RULE writes it; NODE, when given, is
passed as :PRODUCER-NODE."
  (let ((s (rr-key (mod j things)))
        (producer (format nil "rule/~A" (graph-db.rules:rule-name rule)))
        (node-arg (and node (list :producer-node node))))
    (ecase *rr-kind*
      (:value
       (apply #'graph-db.spacetime:make-claim
              family :graph g
              :subject-namespace :rr-things :subject-key s
              :object-namespace :rr-scores
              :object-key (format nil "s-~D" j)
              :relation "rr-score" :producer producer :rule-version "1"
              :standing :inferred node-arg))
      (:link
       (apply #'graph-db.spacetime:make-claim
              family :graph g
              :subject-namespace :rr-things :subject-key s
              :relation (if (eq family 'rr-fact) "rr-knows" "rr-hears")
              :object-namespace :rr-things
              :object-key (rr-key (mod (+ 1 (* 7 j) (floor j things))
                                       things))
              :producer producer :rule-version "1" :standing :inferred
              node-arg)))))

(defun rr-producer-rule (g claim)
  "CLAIM's rule record, found by the name its producer carries."
  (graph-db.rules:find-rule
   g (subseq (graph-db.spacetime:claim-producer claim) 5)))

(defun rr-ends (g node direction)
  "The far ends of NODE's live PRODUCER-OF edges going DIRECTION."
  (let ((out '()))
    (graph-db:map-edges
     (lambda (e)
       (let ((far (graph-db:lookup-edge-end
                   (if (eq direction :out) (graph-db:to e)
                       (graph-db:from e))
                   :graph g)))
         (when far (push far out))))
     g :vertex node :direction direction
       :edge-type 'graph-db.spacetime:producer-of)
    out))

(defstruct rr-way name family given-p hand-p rule-of claims-of)

(defun rr-ways ()
  (list
   (make-rr-way
    :name "name" :family 'rr-quiet
    :rule-of (lambda (g c) (let ((r (rr-producer-rule g c)))
                             (and r (list r))))
    :claims-of (lambda (g rule)
                 (graph-db.spacetime:claims-by-producer
                  g 'rr-quiet
                  (format nil "rule/~A"
                          (graph-db.rules:rule-name rule)))))
   (make-rr-way
    :name "given" :family 'rr-fact :given-p t
    :rule-of (lambda (g c) (rr-ends g c :out))
    :claims-of (lambda (g rule) (rr-ends g rule :in)))
   (make-rr-way
    :name "found" :family 'rr-fact
    :rule-of (lambda (g c) (rr-ends g c :out))
    :claims-of (lambda (g rule) (rr-ends g rule :in)))
   ;; The edge written by hand on an opted-out family, as the bench at
   ;; 0b35d47 wrote it: the engine's GIVEN is measured against this.
   (make-rr-way
    :name "hand" :family 'rr-quiet :hand-p t
    :rule-of (lambda (g c) (rr-ends g c :out))
    :claims-of (lambda (g rule) (rr-ends g rule :in)))))

(defvar *rr-rules* 1
  "How many rules derived the run's claims: one, as one rule concluded
most of a store, or many.")

(defun rr-label (way case)
  (format nil "rr-~(~A~)~D-~A-~A" *rr-kind* *rr-rules*
          (rr-way-name way) case))

(defparameter *rr-read-passes* 40
  "Timed passes over a read set: one pass is too short to time.")

(defun rr-timed-reads (label items fn passes)
  "One untimed pass of FN over ITEMS counting what it returns, then
PASSES timed, as items returned per second.  => the count: the ways
must agree on it."
  (let ((sum 0))
    (dolist (x items) (incf sum (length (funcall fn x))))
    (timed-ops (label (* passes sum))
      (dotimes (i passes)
        (dolist (x items) (funcall fn x))))
    sum))

(defun rr-run-way (way things claims reads)
  "Every case for WAY on one fresh store: THINGS things, *RR-RULES*
rules, CLAIMS derived claims, the rules by turns."
  (with-rr-graph (g)
    (let* ((rules (rr-setup g things *rr-rules*))
           (ids (make-array claims))
           (before (ce-allocated g))
           (files (eb-store-bytes g))
           (j 0))
      (timed-ops ((rr-label way "write") claims)
        (loop while (< j claims) do
          (graph-db:with-transaction ()
            (dotimes (k (min 250 (- claims j)))
              (let* ((rule (aref rules (mod j *rr-rules*)))
                     (c (rr-derive g j things rule (rr-way-family way)
                                   (and (rr-way-given-p way) rule))))
                (when (rr-way-hand-p way)
                  (graph-db.spacetime:make-producer-of
                   :graph g :from c :to rule))
                (setf (aref ids j) (graph-db:id c)))
              (incf j)))))
      (record (rr-label way "bytes")
              :per-claim (round (- (ce-allocated g) before) claims)
              :files-per-claim (round (- (eb-store-bytes g) files)
                                      claims))
      (let ((sample (loop for i below reads
                          collect (graph-db:lookup-edge-end
                                   (aref ids (floor (* i claims) reads))
                                   :graph g)))
            (rules (coerce rules 'list)))
        (record (rr-label way "returned")
                :rules (rr-timed-reads
                        (rr-label way "rule-of") sample
                        (lambda (c) (funcall (rr-way-rule-of way) g c))
                        *rr-read-passes*)
                :claims (rr-timed-reads
                         (rr-label way "claims-of") rules
                         (lambda (r)
                           (funcall (rr-way-claims-of way) g r))
                         (max 1 (floor 40000 claims))))))))

(defun rr-run-case (linked n)
  "One RUN-RULE of a stored rule over N premises on a fresh store, its
family linking producers or, LINKED nil, opted out."
  (with-rr-graph (g)
    (let* ((family (if linked 'rr-fact 'rr-quiet))
           (name (string-downcase (symbol-name family)))
           (label (format nil "rr-run-~:[quiet~;linked~]" linked))
           (i 0)
           (rule nil)
           (report nil))
      (rr-setup g n 0)
      (loop while (< i n) do
        (graph-db:with-transaction ()
          (dotimes (k (min 500 (- n i)))
            (graph-db.spacetime:make-claim
             family :graph g
             :subject-namespace :rr-things :subject-key (rr-key i)
             :object-namespace :rr-scores :object-key (format nil "s-~D" i)
             :relation "rr-seen" :producer "bench" :standing :observed)
            (incf i))))
      (graph-db:with-transaction ()
        (setf rule
              (graph-db.rules:make-rule
               :graph g :name "rr-run" :version "1" :family name
               :head (format nil "(claim ?c ~A \"rr-things\" ?s ~
                                  \"rr-score\" \"rr-scores\" ?o)" name)
               :body (format nil "(claim ?p ~A \"rr-things\" ?s ~
                                  \"rr-seen\" \"rr-scores\" ?o)" name))))
      (timed-ops (label n)
        (setf report (graph-db.rules:run-rule g rule)))
      (record (format nil "~A-derived" label)
              :derived (graph-db.rules:rule-report-derived report)))))

(defun bench-rule-edge ()
  "GH #646: derived claims named by their rule's producer alone, and
with the engine's edge to the rule's record, given or found, on the
same data; two kinds of claim and two rule counts.  Then one rule run,
linked and not.  The ways go in an order RR_ROUND rotates, so over
three rounds each is first, second and last once."
  (let ((things (scale 1000 100)) (claims (scale 10000 1000))
        (reads (scale 1000 100))
        (round (parse-integer (or (uiop:getenv "RR_ROUND") "0"))))
    (dolist (kind '(:value :link))
      (let ((*rr-kind* kind))
        (dolist (rules '(1 100))
          (let ((*rr-rules* rules))
            (dolist (way (eb-rotated (rr-ways) round))
              (rr-run-way way things claims reads))))))
    (dolist (linked (eb-rotated '(t nil) round))
      (rr-run-case linked (scale 2000 200)))))
