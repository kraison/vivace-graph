;;;; A relationship between two nodes, stored each way the claim layer
;;;; can store it, on the same data (GH #630; design section 6:
;;;; docs/superpowers/specs/2026-12-14-claims-as-edges-design.md).
;;;; Three ways: keys only, linked, and edges (the third from #630).
;;;; Own graph name and schema, so no existing bench's work changes.
;;;; Reported, not gated: the numbers go to #630.

(in-package #:graph-db/perf-test)

(defparameter *ce-graph-name* :graph-db-perf-claim-edges)

(eval-when (:load-toplevel :execute)
  (setf (gethash *ce-graph-name* *schema-node-metadata*) nil))

(graph-db.spacetime:def-source ce-thing :graph-db-perf-claim-edges
    ((thing-id :initarg :thing-id :accessor ce-thing-id))
  :identity     (:namespace :ce-things :key-slot thing-id)
  :space        :none
  :time         :none
  :attribution  (:licence "CC0-1.0" :citation "perf fixtures")
  :sensitivity  (:class :public)
  :registration :none
  :indexed-text :none)

(graph-db.spacetime:def-claim-classes ce-claim :graph-db-perf-claim-edges)

;; The same relationships as link claims: a family with links, and each
;; relation an edge class named by it (GH #630, design 5.1, 5.2).
(graph-db.spacetime:def-claim-classes ce-fact :graph-db-perf-claim-edges
  :links t)
(graph-db.spacetime:def-claim-link ce-fact likes
  :graph-db-perf-claim-edges)
(graph-db.spacetime:def-claim-link ce-fact knows
  :graph-db-perf-claim-edges)
(graph-db.spacetime:def-claim-link ce-fact cites
  :graph-db-perf-claim-edges)
(graph-db.spacetime:def-claim-link ce-fact liked-by
  :graph-db-perf-claim-edges)
(graph-db.rules:def-rules-schema :graph-db-perf-claim-edges)

(defparameter *ce-relations* #("likes" "knows" "cites"))

(defmacro with-ce-graph ((g) &body body)
  "A fresh on-disk graph with the CE schema and the rules schema."
  (let ((d (gensym "DIR")))
    `(with-temp-directory (,d)
       (let ((,g (make-graph *ce-graph-name* (namestring ,d)
                             :buffer-pool-size 4000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defun ce-key (i) (format nil "t-~D" i))

(defun ce-insert-things (n &key (batch 500))
  (let ((i 0))
    (loop while (< i n) do
      (graph-db:with-transaction ()
        (dotimes (k (min batch (- n i)))
          (make-ce-thing :thing-id (ce-key i))
          (incf i))))))

(defun ce-subject (j n) (mod j n))

(defun ce-relation (j n)
  "Relationship J's relation: the three by turns, one turn per N."
  (aref *ce-relations* (mod (floor j n) 3)))

(defun ce-object (j n)
  "Relationship J's other end, a different thing each turn."
  (mod (+ 1 (* 7 j) (* 13 (floor j n))) n))

(defun ce-open-extent ()
  "Valid from an hour ago, with no end."
  (graph-db.spacetime:make-interval
   (graph-db.spacetime:exact-bound
    (local-time:timestamp- (local-time:now) 1 :hour))
   (graph-db.spacetime:unknown-bound)
   :semantics :validity :standing :observed))

(defun ce-holds-p (claim)
  "A presence; currency and validity are the reader's own filters."
  (graph-db.spacetime:standing-present-p
   (graph-db.spacetime:claim-standing claim)))

;;; A way: how one relationship is written, and how the other ends that
;;; hold now are read back, as keys.

(defstruct ce-way
  name          ; the label's middle word
  family        ; the claim family's parent name
  write         ; (lambda (subject-key relation object-key extent))
  hop           ; (lambda (g key relation)) => other ends' keys
  untyped)      ; (lambda (g key)) => other ends' keys, any relation

(defun ce-write-vertex (subject relation object extent)
  (make-ce-claim-binary
   :subject-namespace :ce-things :subject-key subject
   :object-namespace :ce-things :object-key object
   :relation relation :producer "perf" :standing :observed
   :extent extent))

(defun ce-keys-hop (g key relation)
  (loop for c in (graph-db.spacetime:claims-touching
                  g 'ce-claim :ce-things key :role :subject
                  :relation relation :current t
                  :at (local-time:now))
        when (ce-holds-p c)
          collect (graph-db.spacetime:claim-object-key c)))

(defun ce-linked-hop (g key relation)
  (let ((s (first (graph-db:index-lookup g 'ce-thing '(thing-id) key))))
    (when s
      (loop for c in (graph-db.spacetime:node-claims
                      s :graph g :role :subject :relation relation
                      :current t :at (local-time:now))
            for o = (and (ce-holds-p c)
                         (graph-db.spacetime:claim-endpoint c :object))
            when o collect (ce-thing-id o)))))

(defun ce-edges-hop (g key class)
  "The other ends of KEY's node along its out-edges of CLASS that hold
now: the walk itself tests that (design 5.9)."
  (let ((s (first (graph-db:index-lookup g 'ce-thing '(thing-id) key))))
    (when s
      (loop for e in (graph-db:outgoing-edges s :graph g
                                                :edge-type class)
            collect (ce-thing-id
                     (graph-db:lookup-vertex (graph-db:to e)
                                             :graph g))))))

(defun ce-ways ()
  "The representations measured.  KEYS: binary vertex claims, their
ends keys only.  LINKED: the same with SUBJECT-OF and OBJECT-OF.
EDGES: link claims, each the edge between its ends' nodes."
  (list
   (make-ce-way
    :name "keys" :family 'ce-claim
    :write (lambda (s r o e)
             (let ((graph-db.spacetime:*link-claims-at-write* nil))
               (ce-write-vertex s r o e)))
    :hop #'ce-keys-hop
    :untyped (lambda (g key) (ce-keys-hop g key nil)))
   (make-ce-way
    :name "linked" :family 'ce-claim
    :write #'ce-write-vertex
    :hop #'ce-linked-hop
    :untyped (lambda (g key) (ce-linked-hop g key nil)))
   (make-ce-way
    :name "edges" :family 'ce-fact
    :write (lambda (s r o e)
             (graph-db.spacetime:make-claim
              'ce-fact
              :subject-namespace :ce-things :subject-key s
              :object-namespace :ce-things :object-key o
              :relation r :producer "perf" :standing :observed
              :extent e))
    :hop (lambda (g key relation)
           (ce-edges-hop g key
                         (graph-db.spacetime:claim-link-class
                          'ce-fact relation)))
    ;; Any relation of the family: its link class, subclasses and all.
    :untyped (lambda (g key) (ce-edges-hop g key 'ce-fact-link)))))

(defun ce-label (way case)
  (format nil "ce-~A-~A" (ce-way-name way) case))

(defun ce-insert-relationships (way m n &key (from 0) (batch 500))
  (let ((j from) (extent (ce-open-extent)))
    (loop while (< j m) do
      (graph-db:with-transaction ()
        (dotimes (k (min batch (- m j)))
          (funcall (ce-way-write way)
                   (ce-key (ce-subject j n)) (ce-relation j n)
                   (ce-key (ce-object j n)) extent)
          (incf j))))))

(defun ce-allocated (g)
  "Bytes handed out so far by G's two allocator regions."
  (+ (graph-db::memory-pointer (graph-db::heap g))
     (graph-db::memory-pointer (graph-db::indexes g))))

(defparameter *ce-read-passes* 20
  "Timed passes over the read keys: one pass is too short to time.")

(defun ce-timed-reads (label keys fn)
  "One untimed pass of FN over KEYS, then *CE-READ-PASSES* timed."
  (dolist (key keys) (funcall fn key))
  (timed-ops (label (* *ce-read-passes* (length keys)))
    (dotimes (i *ce-read-passes*)
      (dolist (key keys) (funcall fn key)))))

(defun ce-three-hop (way g key)
  "Ends three LIKES hops from KEY; the count."
  (let ((n 0))
    (dolist (a (funcall (ce-way-hop way) g key "likes"))
      (dolist (b (funcall (ce-way-hop way) g a "likes"))
        (incf n (length (funcall (ce-way-hop way) g b "likes")))))
    n))

(defun ce-query-rows (g text)
  (length (nth-value 1 (graph-db.query:run-guarded-prolog
                        text g :format :raw :limit 500))))

(defun ce-claims-of (way g key relation)
  "The way's current claims from KEY under RELATION, as nodes."
  (graph-db.spacetime:claims-touching
   g (ce-way-family way) :ce-things key :role :subject
   :relation relation :current t))

(defun ce-make-rule (way g)
  "LIKED-BY: the reverse of every LIKES, one derived claim each."
  (let ((family (string-downcase (ce-way-family way))))
    (graph-db:with-transaction ((graph-db::transaction-manager g))
      (graph-db.rules:make-rule
       :graph g :name "ce-liked-by" :version "1" :family family
       :head (format nil "(claim ?c ~A \"ce-things\" ?o \"liked-by\" ~
\"ce-things\" ?s)" family)
       :body (format nil "(claim ?p ~A \"ce-things\" ?s \"likes\" ~
\"ce-things\" ?o)" family)))))

(defun ce-run-way (way n m k)
  "Every case for WAY, on one fresh store of N things and M
relationships, read at K keys."
  (with-ce-graph (g)
    (ce-insert-things n)
    (let ((keys (loop for i below k collect (ce-key (* i 3))))
          (before (ce-allocated g)))
      (timed-ops ((ce-label way "writes") m)
        (ce-insert-relationships way m n))
      (record (ce-label way "bytes-per-claim")
              :bytes (round (- (ce-allocated g) before) m))
      ;; The answers, so the ways can be seen to agree.
      (record (ce-label way "answers")
              :one-hop (loop for key in keys
                             sum (length (funcall (ce-way-hop way)
                                                  g key "likes")))
              :three-hop (loop for key in keys
                               sum (ce-three-hop way g key))
              :untyped (loop for key in keys
                             sum (length (funcall (ce-way-untyped way)
                                                  g key))))
      (ce-timed-reads (ce-label way "one-hop") keys
                      (lambda (key)
                        (funcall (ce-way-hop way) g key "likes")))
      (ce-timed-reads (ce-label way "three-hop") keys
                      (lambda (key) (ce-three-hop way g key)))
      (ce-timed-reads (ce-label way "untyped-hop") keys
                      (lambda (key) (funcall (ce-way-untyped way) g key)))
      (let ((family (string-downcase (ce-way-family way))))
        (ce-timed-reads
         (ce-label way "claim7-subject") keys
         (lambda (key)
           (ce-query-rows g (format nil "(claim ?c ~A \"ce-things\" ~S ~
\"likes\" ?ons ?o)" family key))))
        (ce-timed-reads
         (ce-label way "claim7-object") keys
         (lambda (key)
           (ce-query-rows g (format nil "(claim ?c ~A ?sns ?s \"likes\" ~
\"ce-things\" ~S)" family key)))))
      (ce-rule-cases way g n m k keys)
      ;; Last: it leaves K claims with a second version each.
      (let ((claims (loop for key in keys
                          append (ce-claims-of way g key "likes"))))
        (timed-ops ((ce-label way "retract-reassert") (length claims))
          (dolist (c claims)
            (let ((r (graph-db:with-transaction ()
                       (graph-db.spacetime:retract-claim c))))
              (graph-db:with-transaction ()
                (graph-db.spacetime:reopen-claim r)))))))))

(defun ce-rule-cases (way g n m k keys)
  "The rules layer over WAY's claims: a first run, a forward step, and
a citation read each way round."
  (let ((rule (ce-make-rule way g))
        (graph-db.rules::*rules-max-solutions* (* 2 m))
        (graph-db::*query-default-max-inferences* (* 100 m))
        (graph-db::*query-default-timeout* 600)
        (producer "rule/ce-liked-by"))
    (timed-seconds ((ce-label way "rule-first-run"))
      (graph-db.rules:run-rule g rule))
    (let ((derived (graph-db.spacetime:claims-by-producer
                    g (ce-way-family way) producer)))
      (when (zerop (length derived))
        (error "~A: the rule derived nothing" (ce-way-name way)))
      (record (ce-label way "rule-derived") :claims (length derived))
      (ce-timed-reads (ce-label way "premises")
                      (subseq derived 0 (min k (length derived)))
                      (lambda (c) (graph-db.rules:premises-of g c)))
      (ce-timed-reads (ce-label way "dependents")
                      (loop for key in keys
                            append (ce-claims-of way g key "likes"))
                      (lambda (c) (graph-db.rules:dependents-of g c))))
    (graph-db.rules:enable-forward-rules g)
    ;; One untimed commit first: first-use costs are not the step's.
    ;; Then twenty, each one new LIKES and the step it sets off.
    (ce-insert-relationships way (+ m 1) n :from m)
    (let ((steps 20))
      (record (ce-label way "forward-step")
              :ms (float-3
                   (/ (* 1000
                         (timed-seconds ((ce-label way "forward-steps"))
                           (loop for j from (+ m 1) to (+ m steps)
                                 do (ce-insert-relationships
                                     way (+ j 1) n :from j))))
                      steps))))
    (let ((status (graph-db.rules:forward-rules-status g)))
      (when (getf status :failures)
        (error "~A: forward step failed: ~S" (ce-way-name way) status)))
    (graph-db.rules:disable-forward-rules g)))

(defun bench-claim-edges ()
  "GH #630, design section 6: one relationship between two nodes,
written and read each way the claim layer stores it.  N things, M
relationships (two per subject and relation), K read keys; the same on
every way."
  (let* ((n (scale 1000 200)) (m (* 6 n)) (k (scale 200 40)))
    (dolist (way (ce-ways))
      (ce-run-way way n m k))))

;;; Where an edge hop's time goes (GH #630): the cases above start each
;;; hop from a key, so the three ways answer alike.  A walk does not: it
;;; stays on nodes.  And a walk's test reads each edge's claim slots and
;;; the clock.  These take the edge way apart.

(defun ce-node-hop (node class &key past-the-test)
  "The nodes at the far end of NODE's out-edges of CLASS."
  (loop for e in (graph-db:outgoing-edges
                  node :edge-type class
                       :include-deleted-p past-the-test)
        collect (graph-db:lookup-vertex (graph-db:to e))))

(defun ce-node-three-hop (node class &key past-the-test)
  (let ((n 0))
    (dolist (a (ce-node-hop node class :past-the-test past-the-test))
      (dolist (b (ce-node-hop a class :past-the-test past-the-test))
        (incf n (length (ce-node-hop b class
                                     :past-the-test past-the-test)))))
    n))

(defun bench-claim-edge-walks ()
  "GH #630: one hop and three hops along link edges from a node in
hand, three ways: as a walk is (each edge's claim tested, the clock
read per edge); with the instant bound once; and past the test, which
is the adjacency read alone."
  (let* ((n (scale 1000 200)) (m (* 6 n)) (k (scale 200 40))
         (way (find "edges" (ce-ways) :key #'ce-way-name
                                      :test #'string=)))
    (with-ce-graph (g)
      (ce-insert-things n)
      (ce-insert-relationships way m n)
      (let ((nodes (loop for i below k
                         collect (first (graph-db:index-lookup
                                         g 'ce-thing '(thing-id)
                                         (ce-key (* i 3)))))))
        (flet ((cases (suffix &key past-the-test instant)
                 (let ((graph-db.spacetime:*claim-walk-instant* instant))
                   (ce-timed-reads
                    (format nil "ce-walk-one-hop~A" suffix) nodes
                    (lambda (node)
                      (ce-node-hop node 'likes
                                   :past-the-test past-the-test)))
                   (ce-timed-reads
                    (format nil "ce-walk-three-hop~A" suffix) nodes
                    (lambda (node)
                      (ce-node-three-hop
                       node 'likes :past-the-test past-the-test))))))
          (record "ce-walk-answers"
                  :three-hop (loop for node in nodes
                                   sum (ce-node-three-hop node 'likes)))
          (cases "")
          (cases "-instant-bound" :instant (local-time:now))
          (cases "-past-the-test" :past-the-test t))))))

;;; A thing found by a value a neighbouring claim holds (GH #634): the
;;; claim by its value, then the edge to the thing.  No index holds a
;;; value reached across vertex, edge, vertex, so this takes the two
;;; steps apart and sets them beside a slot of the thing itself, which
;;; is the yardstick and not a proposal.

(graph-db:def-vertex ce-named ()
  ((ce-name :initarg :ce-name :accessor ce-name))
  :graph-db-perf-claim-edges)
(graph-db:def-index ce-named (ce-name) :graph-db-perf-claim-edges
  :name ce-named-name)

(defun ce-name-of (i) (format nil "name-~D" i))

(defun ce-insert-names (n linked &key (batch 500))
  "A name claim for each of N things: a binary vertex claim whose
object is a value.  LINKED: with the SUBJECT-OF edge to its thing."
  (let ((i 0) (extent (ce-open-extent))
        (graph-db.spacetime:*link-claims-at-write* linked))
    (loop while (< i n) do
      (graph-db:with-transaction ()
        (dotimes (k (min batch (- n i)))
          (graph-db.spacetime:make-claim
           'ce-fact
           :subject-namespace :ce-things :subject-key (ce-key i)
           :object-namespace :ce-names :object-key (ce-name-of i)
           :relation "name" :producer "perf" :standing :observed
           :extent extent)
          (incf i))))))

(defun ce-name-claim (g name)
  "The current name claim whose value is NAME."
  (find-if #'ce-holds-p
           (graph-db.spacetime:claims-touching
            g 'ce-fact :ce-names name :role :object
            :relation "name" :current t)))

(defun ce-thing-by-key (g key)
  (first (graph-db:index-lookup g 'ce-thing '(thing-id) key)))

(defun ce-name-cases (linked n k)
  "The cases on one fresh store of N things, each with a name claim,
read at K names.  => how many of the K each case found."
  (with-ce-graph (g)
    (ce-insert-things n)
    (let* ((tag (if linked "edge" "key"))
           (names (loop for i below k collect (ce-name-of (* i 3))))
           (before (ce-allocated g))
           (found '()))
      (flet ((label (case) (format nil "ce-name-~A-~A" tag case))
             (count-found (fn)
               (push (count-if fn names) found)))
        (timed-ops ((label "writes") n)
          (ce-insert-names n linked))
        (record (label "bytes-per-claim")
                :bytes (round (- (ce-allocated g) before) n))
        ;; The claim alone: its subject's key is the answer today.
        (count-found (lambda (name) (ce-name-claim g name)))
        (ce-timed-reads (label "value-only") names
                        (lambda (name)
                          (graph-db.spacetime:claim-subject-key
                           (ce-name-claim g name))))
        ;; The claim, then its thing by the key the claim names.
        (count-found (lambda (name)
                       (ce-thing-by-key
                        g (graph-db.spacetime:claim-subject-key
                           (ce-name-claim g name)))))
        (ce-timed-reads (label "value-then-key") names
                        (lambda (name)
                          (ce-thing-by-key
                           g (graph-db.spacetime:claim-subject-key
                              (ce-name-claim g name)))))
        (when linked
          ;; The claim, then its edge to the thing.
          (count-found (lambda (name)
                         (graph-db.spacetime:claim-endpoint
                          (ce-name-claim g name) :subject)))
          (ce-timed-reads (label "value-then-edge") names
                          (lambda (name)
                            (graph-db.spacetime:claim-endpoint
                             (ce-name-claim g name) :subject)))
          ;; The edge alone, from a claim in hand.
          (ce-timed-reads (label "edge-alone")
                          (mapcar (lambda (name) (ce-name-claim g name))
                                  names)
                          (lambda (claim)
                            (graph-db.spacetime:claim-endpoint
                             claim :subject)))))
      (nreverse found))))

(defun ce-slot-cases (n k)
  "The yardstick: N vertices that hold the name themselves, indexed."
  (with-ce-graph (g)
    (let ((names (loop for i below k collect (ce-name-of (* i 3))))
          (before (ce-allocated g)))
      (timed-ops ("ce-name-slot-writes" n)
        (let ((i 0))
          (loop while (< i n) do
            (graph-db:with-transaction ()
              (dotimes (j (min 500 (- n i)))
                (make-ce-named :ce-name (ce-name-of i))
                (incf i))))))
      (record "ce-name-slot-bytes-per-node"
              :bytes (round (- (ce-allocated g) before) n))
      (flet ((by-slot (name)
               (first (graph-db:index-lookup g 'ce-named '(ce-name)
                                             name))))
        (prog1 (count-if #'by-slot names)
          (ce-timed-reads "ce-name-slot-lookup" names #'by-slot))))))

(defun bench-value-across-an-edge ()
  "GH #634: a thing found by a value a claim about it holds, with and
without the claim's edge to the thing, beside the same value as an
indexed slot of the thing."
  (let ((n (scale 5000 400)) (k (scale 1000 40)))
    (record "ce-name-answers"
            :key (ce-name-cases nil n k)
            :edge (ce-name-cases t n k)
            :slot (ce-slot-cases n k))
    n))
