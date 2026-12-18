;;;; tests/rules/suite.lisp -- runner + fixture for graph-db/rules
;;;; (GH #330).

(in-package #:graph-db/rules-test)

(def-suite rules-suite :description "graph-db/rules (GH #304).")

(defun run-rules-tests ()
  "Run the suite; T when every check passed.  Invoked by
(asdf:test-system :graph-db/rules-test)."
  (log:config :error)
  ;; Type-ids come from the image-wide registry, so every store this run
  ;; opens needs one system directory (GH #186).
  (let* ((system-dir (graph-db-test-scratch:make-scratch-directory
                      "graph-db-rules-sys"))
         (graph-db::*system-directory* (namestring system-dir))
         (graph-db::*type-registry* nil))
    (unwind-protect
         (let ((results (run 'rules-suite)))
           (explain! results)
           (results-status results))
      (graph-db-test-scratch:cleanup-scratch-run))))

(defparameter *graph-name* :graph-db-rules-test)

;; This file owns the graph name; the clear is what lets a second file
;; claiming it be seen (GH #198).
(eval-when (:load-toplevel :execute)
  (setf (gethash *graph-name* graph-db::*schema-node-metadata*) nil))

(def-claim-classes rt-claim :graph-db-rules-test)
(def-claim-classes rtt-claim :graph-db-rules-test :temporal t)

;; Ruling F-R1: a run cannot collide with its own dedupe key, so spec
;; §11's unique refusal needs a constraint the STORE declared on top of
;; the family's own -- here one object per (subject, relation), which a
;; rule deriving two objects for one subject breaks.
(def-claim-classes rtu-claim :graph-db-rules-test)

(graph-db:def-unique rtu-claim-binary
    (graph-db.spacetime::subject-namespace
     graph-db.spacetime::subject-key
     graph-db.spacetime::relation)
  :graph-db-rules-test :name rtu-one-object-per-subject)

;; R22's skip path, committed: *CLAIM-FAMILIES* is image-wide, so a
;; family declared on a graph name this suite never opens is registered
;; in it and indexed in no graph here -- which is the case
;; %PRODUCER-CANDIDATES has to skip.  Nothing writes claims of it.
(eval-when (:load-toplevel :execute)
  (setf (gethash :graph-db-rules-test-foreign
                 graph-db::*schema-node-metadata*)
        nil))

(def-claim-classes rtf-claim :graph-db-rules-test-foreign)

;; T4-R2's store: claim classes but no DEF-RULES-SCHEMA, so the schema
;; carries no RULE vertex type at all.
(eval-when (:load-toplevel :execute)
  (setf (gethash :graph-db-rules-norule
                 graph-db::*schema-node-metadata*)
        nil))

(def-claim-classes rtn-claim :graph-db-rules-norule)

;; S2: the rule record and the derivation family on the test store
;; (spec §5, §9).
(graph-db.rules:def-rules-schema :graph-db-rules-test)

(defmacro with-rules-graph ((g) &body body)
  "A fresh on-disk graph named *GRAPH-NAME*, in a scratch directory."
  (let ((dir (gensym "DIR")))
    `(let* ((,dir (graph-db-test-scratch:make-scratch-directory
                   "graph-db-rules"))
            (,g (make-graph *graph-name* (namestring ,dir)
                            :buffer-pool-size 1000)))
       (unwind-protect (let ((graph-db:*graph* ,g)) ,@body)
         (ignore-errors (close-graph ,g))))))

(defmacro with-rules-graph-dir ((g dir) &body body)
  "WITH-RULES-GRAPH with the directory bound to DIR, for a test that
closes and reopens the store."
  `(let* ((,dir (graph-db-test-scratch:make-scratch-directory
                 "graph-db-rules"))
          (,g (make-graph *graph-name* (namestring ,dir)
                          :buffer-pool-size 1000)))
     (unwind-protect (let ((graph-db:*graph* ,g)) ,@body)
       (ignore-errors (close-graph ,g)))))

(defmacro with-norule-graph ((g) &body body)
  "A fresh store under the graph name DEF-RULES-SCHEMA never touched."
  (let ((dir (gensym "DIR")))
    `(let* ((,dir (graph-db-test-scratch:make-scratch-directory
                   "graph-db-rules-norule"))
            (,g (make-graph :graph-db-rules-norule (namestring ,dir)
                            :buffer-pool-size 1000)))
       (unwind-protect (let ((graph-db:*graph* ,g)) ,@body)
         (ignore-errors (close-graph ,g))))))

(defun seed-temporal (g)
  "Three deployments of web, by producer \"deploy\": h1 twice with a gap,
h2 once.  With SEED's two version runs these are the premises the S2
temporal rules intersect.  Returns nothing."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rtt-claim-binary :graph g :subject-namespace :app
                           :subject-key "web" :relation "deployed-on"
                           :object-namespace :host :object-key "h1"
                           :producer "deploy" :standing :observed
                           :extent (interval (ts 2026 2 1) (ts 2026 6 30)))
    (make-rtt-claim-binary :graph g :subject-namespace :app
                           :subject-key "web" :relation "deployed-on"
                           :object-namespace :host :object-key "h1"
                           :producer "deploy" :standing :observed
                           :extent (interval (ts 2026 8 1) (ts 2026 9 30)))
    (make-rtt-claim-binary :graph g :subject-namespace :app
                           :subject-key "web" :relation "deployed-on"
                           :object-namespace :host :object-key "h2"
                           :producer "deploy" :standing :observed
                           :extent (interval (ts 2026 5 1)
                                             (ts 2026 5 31)))))

(defun delete-premise (claim)
  "Delete CLAIM, in the open transaction, with the derivation edges that
end at it: a claim a rule concluded from is not deleted alone (GH #636,
answer 4; docs/rules.md, Provenance)."
  (let* ((graph (graph-db::node-graph claim))
         (class (graph-db.spacetime:claim-link-class
                 'graph-db.rules:derivation "derived-from")))
    (when class
      (let ((graph-db:*edge-liveness-only* t))
        (dolist (e (graph-db:incoming-edges claim :graph graph
                                                  :edge-type class))
          (graph-db:mark-deleted e))))
    (graph-db:mark-deleted claim)))

(defun write-rule (g &rest args)
  "A RULE record written in its own transaction; ARGS are MAKE-RULE's
keywords.  Returns the record."
  (with-transaction ((graph-db::transaction-manager g))
    (apply #'graph-db.rules:make-rule :graph g args)))

(defun ts (y m d)
  "A UTC timestamp, so no test depends on the host timezone."
  (local-time:encode-timestamp 0 0 0 0 d m y
                               :timezone local-time:+utc-zone+))

(defun interval (from to)
  "The validity extent [FROM, TO], both endpoints exact."
  (make-interval (exact-bound from) (exact-bound to)
                 :semantics :validity :standing :asserted))

(defun seed (g)
  "Four rt-claims and two rtt-claims.  Returns nothing; tests query."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rt-claim-binary :graph g :subject-namespace :host :subject-key "h1"
                          :relation "runs" :object-namespace :app
                          :object-key "web" :producer "scan-a"
                          :standing :observed)
    (make-rt-claim-binary :graph g :subject-namespace :host :subject-key "h1"
                          :relation "runs" :object-namespace :app
                          :object-key "db" :producer "scan-a"
                          :standing :observed)
    (make-rt-claim-binary :graph g :subject-namespace :host :subject-key "h2"
                          :relation "runs" :object-namespace :app
                          :object-key "web" :producer "scan-b"
                          :standing :observed)
    (make-rt-claim-unary :graph g :subject-namespace :host :subject-key "h2"
                         :relation "reachable" :producer "scan-b"
                         :standing :inferred)
    (make-rtt-claim-binary :graph g :subject-namespace :app :subject-key "web"
                           :relation "version" :object-namespace :ver
                           :object-key "1" :producer "scan-a"
                           :standing :observed
                           :extent (interval (ts 2026 1 1) (ts 2026 3 31)))
    (make-rtt-claim-binary :graph g :subject-namespace :app :subject-key "web"
                           :relation "version" :object-namespace :ver
                           :object-key "2" :producer "scan-a"
                           :standing :observed
                           :extent (interval (ts 2026 4 1) (ts 2026 12 31)))))

(defun seed-keys (g n &key (relation "up"))
  "N unary rt-claims under :HOST, keys \"k00\" upward, zero padded to
two digits so string order is numeric order (GH #451 cost tests)."
  (with-transaction ((graph-db::transaction-manager g))
    (dotimes (i n)
      (make-rt-claim-unary :graph g :subject-namespace :host
                           :subject-key (format nil "k~2,'0D" i)
                           :relation relation :producer "p"
                           :standing :observed))))

(defmacro counting-lookups ((counter) &body body)
  "BODY with COUNTER bound to a place counting %SCOPE-LOOKUP calls: the
index reads a claim route pays, one per key on a namespace route
(GH #451).  The swap is undone on exit."
  (let ((orig (gensym "ORIG")) (cell (gensym "CELL")))
    `(let* ((,cell (list 0))
            (,orig (fdefinition 'graph-db::%scope-lookup)))
       (setf (fdefinition 'graph-db::%scope-lookup)
             (lambda (&rest args) (incf (car ,cell)) (apply ,orig args)))
       (unwind-protect
            (symbol-macrolet ((,counter (car ,cell))) ,@body)
         (setf (fdefinition 'graph-db::%scope-lookup) ,orig)))))

;;; GH #499's equivalence fixture: one relation of RTT-CLAIMs whose
;;; validity, currency and producers vary, and the instants its tests
;;; probe.

(defparameter *validity-t0* (ts 2026 6 1)
  "T0, the instant the validity fixture's closes straddle (GH #499).")

(defparameter *validity-close-end*
  (local-time:encode-timestamp 500000000 0 0 12 1 9 2026
                               :timezone local-time:+utc-zone+)
  "A close after T0 whose nanoseconds no other fixture instant shares.")

(defparameter *validity-instants*
  (list (ts 2020 1 1)                    ; before everything
        *validity-t0*
        *validity-close-end*             ; exactly a close end
        (local-time:timestamp+ *validity-close-end* -1 :nsec)
        (local-time:timestamp+ *validity-close-end* 1 :nsec)
        (ts 2030 1 1)                    ; after everything
        (ts 2026 7 1))                   ; an instant claim's instant
  "The instants CLAIM-CURRENT-VALID/10 must answer as the three goals
do (GH #499, design §2).")

(defun %validity-open-extent (from)
  "A validity extent open from FROM."
  (make-interval (exact-bound from) (unknown-bound)
                 :semantics :validity :standing :asserted))

(defun %validity-instant-extent (at)
  "A validity instant extent at AT: the claim holds at that instant only."
  (make-instant (exact-bound at) :semantics :validity :standing :asserted))

(defun seed-validity (g)
  "RTT-CLAIM's validity fixture under :VT, relation \"rel\": open
claims, claims closed before and after *VALIDITY-T0*, instant claims
at, before and after it, a retracted open and a retracted closed claim,
one key with three producers, a claim a test closes later, and an
unstamped claim (GH #499).  Returns nothing."
  (let ((graph-db:*graph* g))
    (flet ((claim (key okey extent &key (producer "seed-a"))
             (make-rtt-claim-binary
              :graph g :subject-namespace :vt :subject-key key
              :relation "rel" :object-namespace :vt-obj
              :object-key okey :producer producer :standing :observed
              :extent extent)))
      (with-transaction ((graph-db::transaction-manager g))
        (claim "a1" "o1" (%validity-open-extent (ts 2026 1 1)))
        (claim "a2" "o2" (interval (ts 2026 1 1) (ts 2026 3 1)))
        (claim "a3" "o3" (interval (ts 2026 1 1) *validity-close-end*))
        (claim "a4" "o4" (%validity-instant-extent (ts 2026 5 1)))
        (claim "a5" "o5" (%validity-instant-extent *validity-t0*))
        (claim "a6" "o6" (%validity-instant-extent (ts 2026 7 1)))
        (claim "a7" "o7" (%validity-open-extent (ts 2026 1 1)))
        (claim "a8" "o8" (interval (ts 2026 1 1) (ts 2026 3 1)))
        (claim "multi" "m1" (%validity-open-extent (ts 2026 1 1))
               :producer "p1")
        (claim "multi" "m2" (%validity-open-extent (ts 2026 1 1))
               :producer "p2")
        (claim "multi" "m3" (%validity-open-extent (ts 2026 1 1))
               :producer "p3")
        (claim "thread" "t1" (%validity-open-extent (ts 2025 1 1))
               :producer "threader"))
      (with-transaction ((graph-db::transaction-manager g))
        (dolist (key '("a7" "a8"))
          (retract-claim
           (first (claims-touching g 'rtt-claim :vt key :role :subject
                                   :relation "rel")))))
      (let ((unstamped
              (with-transaction ((graph-db::transaction-manager g))
                (claim "u1" "u9" (%validity-open-extent (ts 2026 1 1))
                       :producer "unstamped"))))
        ;; Withdraw the transition rule so a raw NIL stamp can be
        ;; written, as the spacetime suite's unstamped fixture does
        ;; (GH #148).
        (graph-db:undef-value-constraint rtt-claim :graph-db-rules-test
          :name graph-db.spacetime::transaction-extent-transition)
        (unwind-protect
             (with-transaction ((graph-db::transaction-manager g))
               (let ((c (copy unstamped)))
                 (setf (claim-transaction-extent-sexp c) nil)
                 (save c)))
          (graph-db:def-value-constraint
              rtt-claim graph-db.spacetime::transaction-extent-sexp
              :graph-db-rules-test
            :transition graph-db.spacetime:transaction-extent-step
            :name graph-db.spacetime::transaction-extent-transition))))))

(defun seed-validity-b (g)
  "Store B's share of the validity fixture: open and closed claims on
keys store A also files, so the scope merge is exercised (GH #499).
Returns nothing."
  (let ((graph-db:*graph* g))
    (with-transaction ((graph-db::transaction-manager g))
      (flet ((claim (key okey extent)
               (make-rtt-claim-binary
                :graph g :subject-namespace :vt :subject-key key
                :relation "rel" :object-namespace :vt-obj
                :object-key okey :producer "seed-b" :standing :observed
                :extent extent)))
        (claim "a1" "b1" (%validity-open-extent (ts 2026 1 1)))
        (claim "a3" "b3" (interval (ts 2026 1 1) (ts 2026 10 1)))
        (claim "multi" "bm" (%validity-open-extent (ts 2026 1 1)))))))

(defun close-validity (claim end)
  "Close CLAIM's validity at END: copy, set the extent, save -- the way
an absence closes a claim (GH #499).  Joins the ambient transaction, so
the caller opens one."
  (let* ((c (copy claim))
         (start (bound-earliest (extent-start (claim-extent claim)))))
    (setf (claim-extent c) (interval start end))
    (save c)))

(defmacro counting-resolutions ((counter) &body body)
  "BODY with COUNTER bound to a place counting
%RESOLVE-VALIDITY-CANDIDATES calls: the index tuples CLAIM-CURRENT-VALID/10's
validity route resolves, so a test can see that closed history is never
read (GH #499).  The swap is undone on exit."
  (let ((orig (gensym "ORIG")) (cell (gensym "CELL")))
    `(let* ((,cell (list 0))
            (,orig (fdefinition
                    'graph-db::%resolve-validity-candidates)))
       (setf (fdefinition 'graph-db::%resolve-validity-candidates)
             (lambda (&rest args) (incf (car ,cell)) (apply ,orig args)))
       (unwind-protect
            (symbol-macrolet ((,counter (car ,cell))) ,@body)
         (setf (fdefinition 'graph-db::%resolve-validity-candidates)
               ,orig)))))

;; S3: a second store the scope tests read from (spec §10, GH #332).  The
;; same families, declared under B's name too -- the registry is per
;; family symbol, the indexes per store (S2 recon A4) -- and every
;; constructor call passes :GRAPH, because this second declaration
;; rebinds the constructors' default store to B (S2 recon C2).
(eval-when (:load-toplevel :execute)
  (setf (gethash :graph-db-rules-b graph-db::*schema-node-metadata*) nil))

(def-claim-classes rt-claim :graph-db-rules-b)
(def-claim-classes rtt-claim :graph-db-rules-b :temporal t)

(defmacro with-two-stores ((a b) &body body)
  "A fresh store A (*GRAPH-NAME*) and a fresh store B (:GRAPH-DB-RULES-B),
*GRAPH* bound to A."
  (let ((da (gensym "DIR-A")) (db (gensym "DIR-B")))
    `(let* ((,da (graph-db-test-scratch:make-scratch-directory
                  "graph-db-rules-a"))
            (,db (graph-db-test-scratch:make-scratch-directory
                  "graph-db-rules-b"))
            (,a (make-graph *graph-name* (namestring ,da)
                            :buffer-pool-size 1000))
            (,b (make-graph :graph-db-rules-b (namestring ,db)
                            :buffer-pool-size 1000)))
       (unwind-protect (let ((graph-db:*graph* ,a)) ,@body)
         (ignore-errors (close-graph ,b))
         (ignore-errors (close-graph ,a))))))

(defun seed-b (g)
  "Store B's claims: h3 runs web (scan-c), h1 runs cache (scan-c), and
web version 3 valid Jul 1 - Sep 30 (scan-c).  Returns nothing."
  (with-transaction ((graph-db::transaction-manager g))
    (make-rt-claim-binary :graph g :subject-namespace :host :subject-key "h3"
                          :relation "runs" :object-namespace :app
                          :object-key "web" :producer "scan-c"
                          :standing :observed)
    (make-rt-claim-binary :graph g :subject-namespace :host :subject-key "h1"
                          :relation "runs" :object-namespace :app
                          :object-key "cache" :producer "scan-c"
                          :standing :observed)
    (make-rtt-claim-binary :graph g :subject-namespace :app :subject-key "web"
                           :relation "version" :object-namespace :ver
                           :object-key "3" :producer "scan-c"
                           :standing :observed
                           :extent (interval (ts 2026 7 1) (ts 2026 9 30)))))

(defmacro with-clocked-stores ((a b) &body body)
  "WITH-TWO-STORES under one system clock opened in a scratch directory,
so the two stores' snapshot epochs come from one counter (#168) -- equal
in a quiescent image, never guaranteed one instant (recon C2)."
  (let ((cdir (gensym "CLOCK-DIR")) (clock (gensym "CLOCK"))
        (da (gensym "DIR-A")) (db (gensym "DIR-B")))
    `(let* ((,cdir (graph-db-test-scratch:make-scratch-directory
                    "graph-db-rules-clock"))
            (,clock (graph-db:open-system-clock (namestring ,cdir)))
            (,da (graph-db-test-scratch:make-scratch-directory
                  "graph-db-rules-a"))
            (,db (graph-db-test-scratch:make-scratch-directory
                  "graph-db-rules-b"))
            (,a nil) (,b nil))
       (unwind-protect
            (progn
              (setf ,a (make-graph *graph-name* (namestring ,da)
                                   :buffer-pool-size 1000
                                   :system-clock ,clock)
                    ,b (make-graph :graph-db-rules-b (namestring ,db)
                                   :buffer-pool-size 1000
                                   :system-clock ,clock))
              (let ((graph-db:*graph* ,a)) ,@body))
         (when ,b (ignore-errors (close-graph ,b)))
         (when ,a (ignore-errors (close-graph ,a)))
         (graph-db:close-system-clock ,clock)))))
