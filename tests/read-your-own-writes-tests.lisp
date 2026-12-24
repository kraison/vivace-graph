;;;; tests/read-your-own-writes-tests.lisp -- a transaction sees its own
;;;; writes (GH #408).  Spec: docs/superpowers/specs/
;;;; 2026-10-29-read-your-own-writes-design.md.

(in-package #:graph-db/test)

(def-suite read-your-own-writes-suite
  :description "GH #408: reads inside a transaction see its own writes."
  :in graph-db-suite)

(in-suite read-your-own-writes-suite)

(defparameter *ryow-graph-name* :graph-db-ryow-test)

(def-vertex ryow-node ()
  ((k :type string :accessor ryow-node-k)
   (tag :type string :accessor ryow-node-tag :index t))
  :graph-db-ryow-test
  ;; The pre-image tests read two versions back; the reaper would
  ;; otherwise reclaim the older one at the next commit.
  :keep-revisions 2)

(def-edge ryow-link () () :graph-db-ryow-test)

(def-index ryow-node (k tag) :graph-db-ryow-test)

(defvar *ryow-keyed* 0
  "How often a read or a commit has keyed a node: the cost the #658
tests count, a busy machine's clock being no judge.")

(defun ryow-cost-key (value)
  "A canonicalizer that counts its calls."
  (incf *ryow-keyed*)
  value)

(def-vertex ryow-cost ()
  ((ck :type string :accessor ryow-cost-ck :index ryow-cost-key)
   (cu :type string :accessor ryow-cost-cu :unique ryow-cost-key))
  :graph-db-ryow-test)

(def-edge ryow-cost-link () () :graph-db-ryow-test)

(defmethod graph-db::from :around ((e ryow-cost-link))
  (incf *ryow-keyed*)
  (call-next-method))

(defun ryow-counted-p (node)
  "The CURRENT-P of the test count index: a node tagged \"x\" is not."
  (not (equal (ryow-node-tag node) "x")))

(def-count-index ryow-node (k tag) :graph-db-ryow-test
  :name ryow-count :current-p ryow-counted-p)

(defmacro with-ryow-graph ((g) &body body)
  "A fresh on-disk graph with *GRAPH* bound to it, closed on exit."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (make-graph *ryow-graph-name* (namestring ,dir)
                             :buffer-pool-size 1000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defmacro ryow-both-caches (() &body body)
  "Run BODY with the shared node cache on, then off: the cache hides
identity bugs (CLAUDE.md, Tests).  BODY makes its own graph."
  `(dolist (on '(t nil))
     (let ((graph-db::*cache-enabled* on))
       ,@body)))

;;; --- Task 1: the overlay core and the switch -----------------------------

(test ryow-overlay-effective-write-last-wins
  "Create then delete of one id leaves a TX-DELETE and no live node;
update then update leaves the later copy (spec §4.3)."
  (with-ryow-graph (g)
    (with-transaction ()
      (let ((v (make-ryow-node :k "a" :tag "t")))
        (mark-deleted v)
        (let ((ov (graph-db::overlay-of graph-db::*transaction*)))
          (is (typep (graph-db::overlay-effective-write ov (id v))
                     'graph-db::tx-delete))
          (is (null (graph-db::overlay-live-nodes ov))))))
    (let (a)
      (with-transaction () (setf a (make-ryow-node :k "v1" :tag "t")))
      (with-transaction ()
        (let ((c1 (copy a))) (setf (ryow-node-k c1) "v2") (save c1))
        (let ((c2 (copy a))) (setf (ryow-node-k c2) "v3") (save c2))
        (let* ((ov (graph-db::overlay-of graph-db::*transaction*))
               (w (graph-db::overlay-effective-write ov (id a))))
          (is (equal "v3" (ryow-node-k (graph-db::node w))))
          (is (= 1 (length (graph-db::overlay-live-nodes ov)))))))))

(test ryow-switch-off-under-commit-validators
  "*READ-OWN-WRITES* is NIL inside %COMMIT's validators and inside
VALIDATE-WRITES, T in the transaction body (spec §4.6)."
  (with-ryow-graph (g)
    (let* ((seen :unset)
           (graph-db::*commit-validators*
             (list (lambda (tx graph) (declare (ignore tx graph))
                     (setf seen graph-db::*read-own-writes*)))))
      (with-transaction ()
        (is (eq t graph-db::*read-own-writes*))
        (make-ryow-node :k "a" :tag "t"))
      (is (null seen))
      (setf seen :unset)
      (with-transaction ()
        (make-ryow-node :k "b" :tag "t")
        (graph-db:validate-transaction g)
        (is (null seen))
        (setf seen :unset))
      (is (null seen)))))

;;; --- Task 2: layer 1, own writes in the local cache ----------------------

(test ryow-lookup-sees-own-create
  (ryow-both-caches ()
    (with-ryow-graph (g)
      (with-transaction ()
        (let* ((v (make-ryow-node :k "a" :tag "t"))
               (e (make-ryow-link :from v :to v)))
          (is (eq v (lookup-vertex (id v))))
          (is (eq v (lookup-ryow-node (id v))))
          (is (eq e (lookup-edge (id e))))
          (is (eq e (lookup-ryow-link (id e)))))))))

(test ryow-lookup-sees-own-save-and-delete
  (ryow-both-caches ()
    (with-ryow-graph (g)
      (let (a e)
        (with-transaction ()
          (setf a (make-ryow-node :k "a" :tag "t")
                e (make-ryow-link :from a :to a)))
        (with-transaction ()
          (let ((c (copy (lookup-vertex (id a)))))
            (setf (ryow-node-k c) "a2")
            (save c)
            (is (equal "a2" (ryow-node-k (lookup-vertex (id a))))))
          (mark-deleted (lookup-edge (id e)))
          (is (deleted-p (lookup-edge (id e))))
          (is (null (lookup-ryow-link (id e)))))))))

(test ryow-rollback-and-nesting
  "A non-local exit leaves nothing; an inner WITH-TRANSACTION (an
independent commit, #401) does not see the outer's writes."
  (with-ryow-graph (g)
    (let (id)
      (ignore-errors
       (with-transaction ()
         (setf id (id (make-ryow-node :k "x" :tag "t")))
         (error "abort")))
      (with-transaction () (is (null (lookup-vertex id))))
      (with-transaction ()
        (let ((v (make-ryow-node :k "o" :tag "t")))
          (with-transaction ()
            (is (null (lookup-vertex (id v))))))))))

(test ryow-switch-off-reads-committed
  "With *READ-OWN-WRITES* NIL a lookup passes over an own write
(spec §4.6)."
  (with-ryow-graph (g)
    (let (a)
      (with-transaction () (setf a (make-ryow-node :k "a" :tag "t")))
      (with-transaction ()
        (let ((c (copy (lookup-vertex (id a)))))
          (setf (ryow-node-k c) "a2") (save c)
          (let ((graph-db::*read-own-writes* nil))
            (is (equal "a" (ryow-node-k (lookup-vertex (id a))))))
          (is (equal "a2" (ryow-node-k (lookup-vertex (id a))))))))))

;;; --- Task 3: copy and delete of an own write chain to the committed
;;; pre-image (spec §4.4) -----------------------------------------------

(defun ryow-epoch (g)
  "The last committed epoch of G, for an :AS-OF read of it."
  (graph-db:latest-epoch g))

(test ryow-copy-of-own-update-chains-to-committed
  "The archived pre-image of a save-of-a-copy-of-an-own-update is the
committed version."
  ;; Two committed versions first: an archived UNCOMMITTED copy still
  ;; points at the committed data block, so only the version behind it
  ;; shows the cut chain.
  (with-ryow-graph (g)
    (let (a e-v0 e0)
      (with-transaction () (setf a (make-ryow-node :k "v0" :tag "t")))
      (setf e-v0 (ryow-epoch g))
      (with-transaction ()
        (let ((c (copy a))) (setf (ryow-node-k c) "v1") (save c)))
      (setf a (lookup-vertex (id a))      ; the live head, not the stale
            e0 (ryow-epoch g))            ; first object
      (with-transaction ()
        (let ((c1 (copy a))) (setf (ryow-node-k c1) "v2") (save c1))
        (let ((c2 (copy (lookup-vertex (id a)))))
          (setf (ryow-node-k c2) "v3") (save c2)))
      (is (equal "v3" (ryow-node-k (lookup-vertex (id a)))))
      (is (equal "v1" (ryow-node-k (lookup-vertex (id a) :as-of e0))))
      (is (equal "v0" (ryow-node-k (lookup-vertex (id a) :as-of e-v0)))))))

(test ryow-copy-of-own-create-still-refused
  (with-ryow-graph (g)
    (with-transaction ()
      (let ((v (make-ryow-node :k "a" :tag "t")))
        (signals graph-db::copying-uncommitted-node
          (copy (lookup-vertex (id v))))))))

(test ryow-save-then-delete-pre-image
  "Save then MARK-DELETED of the looked-up copy: the committed index
entry under the old key is released and the chain is intact (review
focus 2)."
  (with-ryow-graph (g)
    (let (a e0)
      (with-transaction () (setf a (make-ryow-node :k "a" :tag "old")))
      (setf e0 (ryow-epoch g))
      (with-transaction ()
        (let ((c (copy a)))
          (setf (ryow-node-tag c) "new" (ryow-node-k c) "a2")
          (save c))
        (mark-deleted (lookup-vertex (id a))))
      ;; Entries, not live nodes: the deleted filter would hide an orphan.
      (is (= 0 (index-count g 'ryow-node 'tag "old")))
      (is (= 0 (index-count g 'ryow-node 'tag "new")))
      (is (equal "a" (ryow-node-k (lookup-vertex (id a) :as-of e0)))))))

(test ryow-copy-of-own-delete-undeletes
  (with-ryow-graph (g)
    (let (a)
      (with-transaction () (setf a (make-ryow-node :k "a" :tag "t")))
      (with-transaction ()
        (mark-deleted a)
        (let ((c (copy (lookup-vertex (id a)))))
          (setf (deleted-p c) nil) (save c)))
      (is (lookup-ryow-node (id a))))))

;;; --- Task 4: typed scans (spec §4.3) --------------------------------------

(test ryow-typed-scan-sees-create-once-and-update-once
  (ryow-both-caches ()
    (with-ryow-graph (g)
      (let (a)
        (with-transaction () (setf a (make-ryow-node :k "a" :tag "t")))
        (with-transaction ()
          (let ((c (copy a))) (setf (ryow-node-k c) "a2") (save c))
          (make-ryow-node :k "b" :tag "t")
          (let ((ks (map-vertices #'ryow-node-k g :vertex-type 'ryow-node
                                  :collect-p t)))
            (is (equal '("a2" "b") (sort ks #'string<)))))))))

(test ryow-typed-edge-scan-and-create-then-delete-invisible
  "Review focus 1: created-then-deleted appears nowhere live, and
commits only a tombstone."
  (with-ryow-graph (g)
    (flet ((links (&rest args)
             (length (apply #'map-edges #'identity g :edge-type 'ryow-link
                            :collect-p t args))))
      (let (a e0)
        (with-transaction ()
          (setf a (make-ryow-node :k "a" :tag "t")
                e0 (make-ryow-link :from a :to a)))
        (with-transaction ()
          (let ((e (make-ryow-link :from a :to a)))
            (is (= 2 (links)))
            (mark-deleted e)
            (is (= 1 (links)))
            ;; E0 is committed: the walk must skip it (it is an own
            ;; write now) and the overlay supply it once.
            (mark-deleted e0)
            (is (= 0 (links)))
            (is (= 2 (links :include-deleted-p t)))
            (is (= 1 (length (map-vertices #'identity g
                                           :vertex-type 'ryow-node
                                           :collect-p t))))))
        (is (= 0 (links)))))))

;;; --- Task 5: adjacency and EDGE-EXISTS-P (spec §4.3) ----------------------

(test ryow-issue-408-drop-then-make-twice
  "The issue's repro: replace-the-edge twice in one transaction leaves
one edge."
  (ryow-both-caches ()
    (with-ryow-graph (g)
      (let (a b)
        (with-transaction ()
          (setf a (make-ryow-node :k "a" :tag "t")
                b (make-ryow-node :k "b" :tag "t")))
        (with-transaction ()
          (dotimes (i 2)
            (dolist (e (map-edges #'identity g :vertex a :direction :out
                                  :edge-type 'ryow-link :collect-p t))
              (mark-deleted e))
            (make-ryow-link :from a :to b)))
        (is (= 1 (length (outgoing-edges a :edge-type 'ryow-link))))
        (is (= 1 (length (incoming-edges b :edge-type 'ryow-link))))))))

(test ryow-adjacency-in-out-between-and-exists
  (with-ryow-graph (g)
    (let (a b e0)
      (with-transaction ()
        (setf a (make-ryow-node :k "a" :tag "t")
              b (make-ryow-node :k "b" :tag "t")
              e0 (make-ryow-link :from b :to a)))
      (with-transaction ()
        (is (null (edge-exists-p 'ryow-link a b)))
        (let ((e (make-ryow-link :from a :to b)))
          (is (eq e (edge-exists-p 'ryow-link a b)))
          (is (= 1 (length (incoming-edges b :edge-type 'ryow-link))))
          (is (= 1 (length (map-edges #'identity g :from-vertex a
                                      :to-vertex b :edge-type 'ryow-link
                                      :collect-p t))))
          ;; E0 is committed: the walks must skip it once deleted here,
          ;; and supply it once under :INCLUDE-DELETED-P.
          (mark-deleted e0)
          (is (= 0 (length (incoming-edges a :edge-type 'ryow-link))))
          (is (= 1 (length (incoming-edges a :edge-type 'ryow-link
                                           :include-deleted-p t))))
          (is (null (edge-exists-p 'ryow-link b a)))
          (mark-deleted e)
          (is (null (edge-exists-p 'ryow-link a b))))))))

(test ryow-cardinality-counts-once
  "Review focus 4: a :MAX 1 vertex gains one edge and commits; the
validator does not see it twice (spec §4.6)."
  (with-ryow-graph (g)
    (let (a b)
      (with-transaction ()
        (setf a (make-ryow-node :k "a" :tag "t")
              b (make-ryow-node :k "b" :tag "t")))
      ;; The declaration is keyed by graph NAME in a global registry, so
      ;; it must not outlive this test (review finding 3).
      (def-cardinality ryow-node ryow-link :graph-db-ryow-test :max 1)
      (unwind-protect
           (progn
             (finishes
               (with-transaction ()
                 (make-ryow-link :from a :to b)
                 (is (= 1 (length (outgoing-edges a :edge-type 'ryow-link))))
                 (is (null (graph-db::validation-report-violations
                            (graph-db:validate-transaction g))))))
             (signals graph-db::cardinality-violation
               (with-transaction () (make-ryow-link :from a :to b))))
        (undef-cardinality ryow-node :graph-db-ryow-test
                           :edge-type ryow-link))
      ;; Withdrawn: a second link commits.
      (finishes (with-transaction () (make-ryow-link :from a :to b))))))

;;; --- Task 6: secondary-index reads (spec §4.3) ----------------------------

(test ryow-index-lookup-sees-create-and-moved-key
  (ryow-both-caches ()
    (with-ryow-graph (g)
      (let (a)
        (with-transaction () (setf a (make-ryow-node :k "a" :tag "old")))
        (with-transaction ()
          (make-ryow-node :k "b" :tag "new")
          (let ((c (copy a))) (setf (ryow-node-tag c) "new") (save c))
          (is (null (index-lookup g 'ryow-node 'tag "old")))
          (is (equal '("a" "b")
                     (sort (mapcar #'ryow-node-k
                                   (index-lookup g 'ryow-node 'tag "new"))
                           #'string<)))
          (is (eq t (index-lookup g 'ryow-node 'tag "new" :collect-p nil)))
          (is (= 1 (length (index-lookup g 'ryow-node '(k tag) '("b")
                                         :prefix t)))))))))

(test ryow-map-index-order-and-range-with-own-writes
  (with-ryow-graph (g)
    (flet ((tags (start end)
             (mapcar #'ryow-node-tag
                     (index-range g 'ryow-node 'tag :start start :end end))))
      (with-transaction ()
        (make-ryow-node :k "1" :tag "b") (make-ryow-node :k "2" :tag "d"))
      (with-transaction ()
        (make-ryow-node :k "3" :tag "a") (make-ryow-node :k "4" :tag "c")
        (make-ryow-node :k "5" :tag "e")
        (is (equal '("a" "b" "c" "d" "e") (tags "a" "e")))
        (is (equal '("b" "c" "d") (tags "b" "d")))
        ;; A committed entry whose node this transaction deleted drops out
        ;; of the walk; a moved key is merged at its new position.
        (mark-deleted (first (index-lookup g 'ryow-node 'tag "d")))
        (let ((c (copy (first (index-lookup g 'ryow-node 'tag "b")))))
          (setf (ryow-node-tag c) "f") (save c))
        (is (equal '("a" "c" "e" "f") (tags "a" "f")))))))

(test ryow-composite-range-with-short-bounds-keeps-own-rows
  "Review finding 1: on a multi-slot index with both bounds given, a
short END includes every committed extension of it (IX-MAP's bounded
cursor pads it with the max sentinels), so the overlay must include the
transaction's own extensions too."
  (with-ryow-graph (g)
    (flet ((rows (start end)
             (mapcar (lambda (n) (list (ryow-node-k n) (ryow-node-tag n)))
                     (index-range g 'ryow-node '(k tag)
                                  :start start :end end))))
      (with-transaction ()
        (make-ryow-node :k "1" :tag "a") (make-ryow-node :k "4" :tag "z"))
      (with-transaction ()
        (make-ryow-node :k "2" :tag "m") (make-ryow-node :k "4" :tag "x")
        (is (equal '(("1" "a") ("2" "m") ("4" "x") ("4" "z"))
                   (rows '("1") '("4"))))
        (is (equal '(("2" "m") ("4" "x") ("4" "z"))
                   (rows '("2") '("4"))))
        (is (equal '(("1" "a") ("2" "m"))
                   (rows '("1") '("2"))))))))

(test ryow-composite-range-with-one-short-bound-keeps-own-rows
  "GH #413: with ONE bound given, a short tuple is still a prefix bound
\(IX-MAP now takes one range cursor on either path), so the overlay must
include the transaction's own extensions of a short END here too."
  (with-ryow-graph (g)
    (flet ((rows (&rest range)
             (mapcar (lambda (n) (list (ryow-node-k n) (ryow-node-tag n)))
                     (apply #'index-range g 'ryow-node '(k tag) range))))
      (with-transaction ()
        (make-ryow-node :k "1" :tag "a") (make-ryow-node :k "4" :tag "z"))
      (with-transaction ()
        (make-ryow-node :k "2" :tag "m") (make-ryow-node :k "4" :tag "x")
        (is (equal '(("1" "a") ("2" "m") ("4" "x") ("4" "z"))
                   (rows :end '("4"))))
        (is (equal '(("4" "x") ("4" "z"))
                   (rows :start '("4"))))
        (is (equal '(("1" "a") ("2" "m"))
                   (rows :end '("2"))))))))

;;; --- GH #409: entry-level reads that resolve no node ---------------------

(test ryow-index-count-reflects-own-writes
  "GH #409: INDEX-COUNT inside a transaction counts the entries the
transaction will commit: an own create adds one, a moved key leaves its
old value and arrives under the new, a delete leaves."
  (with-ryow-graph (g)
    (flet ((n (value) (index-count g 'ryow-node 'tag value))
           (nk (tuple) (index-count g 'ryow-node '(k tag) tuple :prefix t)))
      (with-transaction ()
        (make-ryow-node :k "1" :tag "a") (make-ryow-node :k "2" :tag "b"))
      (with-transaction ()
        (make-ryow-node :k "3" :tag "a")
        (is (= 2 (n "a")) "an own create counts")
        (is (= 1 (nk '("3"))) "and under a prefix")
        (let ((c (copy (first (index-lookup g 'ryow-node 'tag "b")))))
          (setf (ryow-node-tag c) "c") (save c))
        (is (= 0 (n "b")) "a moved key leaves its old value")
        (is (= 1 (n "c")) "and arrives under the new")
        (mark-deleted (first (index-lookup g 'ryow-node '(k tag)
                                           '("1" "a"))))
        (is (= 1 (n "a")) "a delete leaves")
        (is (= 0 (nk '("1")))))
      (is (= 1 (n "a")) "the same answers once committed")
      (is (= 1 (n "c")))
      (is (= 0 (n "b"))))))

(test ryow-map-index-prefixes-lists-own-prefixes
  "GH #409: MAP-INDEX-PREFIXES inside a transaction lists each prefix
the transaction will commit once, in index order: one its creates
introduce, not one whose only row it deleted or moved away, and a
prefix shared by a committed row and an own row once."
  (with-ryow-graph (g)
    (flet ((walk (arity &optional start)
             (let ((out '()))
               (map-index-prefixes (lambda (p) (push p out)) g 'ryow-node
                                   '(k tag) :arity arity :start start)
               (nreverse out))))
      (with-transaction ()
        (make-ryow-node :k "1" :tag "a") (make-ryow-node :k "2" :tag "b")
        (make-ryow-node :k "4" :tag "d"))
      (with-transaction ()
        (make-ryow-node :k "0" :tag "x")   ; a new first prefix
        (make-ryow-node :k "1" :tag "z")   ; a second row under "1"
        (make-ryow-node :k "3" :tag "y")   ; a new prefix in the middle
        (mark-deleted (first (index-lookup g 'ryow-node '(k tag)
                                           '("2" "b"))))
        (let ((c (copy (first (index-lookup g 'ryow-node '(k tag)
                                            '("4" "d"))))))
          (setf (ryow-node-k c) "5") (save c))   ; "4" moves to "5"
        (is (equal '(("0") ("1") ("3") ("5")) (walk 1)))
        (is (equal '(("0" "x") ("1" "a") ("1" "z") ("3" "y") ("5" "d"))
                   (walk 2)))
        (is (equal '(("1") ("3") ("5")) (walk 1 '("1"))) ":start inclusive")
        (is (equal '(("3") ("5")) (walk 1 '("2")))
            "a :start at the prefix only the deleted row held"))
      (is (equal '(("0") ("1") ("3") ("5")) (walk 1))
          "the same once committed"))))

(test ryow-count-index-reflects-own-writes
  "GH #411: COUNT-INDEX-LOOKUP and MAP-COUNT-INDEX inside a transaction
answer what it will commit: a create adds at every prefix (CURRENT by
the predicate), a moved tuple leaves the old name and arrives under the
new, a delete leaves, a name whose ALL falls to 0 is dropped and a new
name lands at its place in the order."
  (with-ryow-graph (g)
    (flet ((pair (tuple)
             (multiple-value-list
              (count-index-lookup g 'ryow-node '(k tag) tuple)))
           (names (&key (depth 1) prefix)
             (let ((out '()))
               (map-count-index (lambda (c a n) (push (list c a n) out))
                                g 'ryow-node '(k tag)
                                :depth depth :prefix prefix)
               (nreverse out))))
      (with-transaction ()
        (make-ryow-node :k "1" :tag "a") (make-ryow-node :k "2" :tag "b"))
      (with-transaction ()
        (make-ryow-node :k "3" :tag "a")
        (make-ryow-node :k "4" :tag "x")
        (let ((c (copy (first (index-lookup g 'ryow-node 'tag "b")))))
          (setf (ryow-node-tag c) "c") (save c))
        (mark-deleted (first (index-lookup g 'ryow-node 'tag "a")))
        (is (equal '(1 1) (pair '("3"))) "a create counts, and is current")
        (is (equal '(1 0) (pair '("4"))) "a create the predicate rejects")
        (is (equal '(0 0) (pair '("1"))) "a delete leaves")
        (is (equal '(1 1) (pair '("2" "c"))) "a moved tuple arrives")
        (is (equal '(0 0) (pair '("2" "b"))) "and leaves its old name")
        (is (equal '((("2") 1 1) (("3") 1 1) (("4") 1 0)) (names))
            "depth 1: \"1\" dropped, \"3\" and \"4\" merged in order")
        (is (equal '((("2" "c") 1 1)) (names :depth 2 :prefix '("2")))))
      (is (equal '((("2") 1 1) (("3") 1 1) (("4") 1 0)) (names))
          "the same once committed")
      (is (equal '(0 0) (pair '("1")))))))

;;; --- GH #416: a declared index no commit has built yet --------------------

(test ryow-unbuilt-index-reads-own-writes
  "GH #416: on a fresh graph nothing of the class has committed, so the
index exists only as a declaration (%REQUIRE-INDEX answers NIL).  The
four readers still answer the transaction's own creates.  Every index
test above commits first, which hid the gap until spacetime's own
overlay went (#411)."
  (with-ryow-graph (g)
    (with-transaction ()
      (make-ryow-node :k "a" :tag "t") (make-ryow-node :k "b" :tag "u")
      (is (null (graph-db::%require-index g 'ryow-node 'tag))
          "the fixture: no index built yet")
      (is (equal '("a") (mapcar #'ryow-node-k
                                (index-lookup g 'ryow-node 'tag "t"))))
      (is (eq t (index-lookup g 'ryow-node 'tag "u" :collect-p nil)))
      (is (= 1 (length (index-lookup g 'ryow-node '(k tag) '("b")
                                     :prefix t))))
      (is (equal '("t" "u")
                 (mapcar #'ryow-node-tag
                         (index-range g 'ryow-node 'tag
                                      :start "t" :end "u"))))
      (is (= 1 (index-count g 'ryow-node 'tag "t")))
      (is (= 1 (index-count g 'ryow-node '(k tag) '("b") :prefix t)))
      (let ((out '()))
        (map-index-prefixes (lambda (p) (push p out)) g 'ryow-node
                            '(k tag) :arity 1)
        (is (equal '(("a") ("b")) (nreverse out)))))
    (is (equal '("a") (mapcar #'ryow-node-k
                              (index-lookup g 'ryow-node 'tag "t")))
        "the same once committed")))

;;; --- Task 7: OCC (spec §4.5) ----------------------------------------------

(test ryow-own-read-not-in-read-set
  "Review focus 5: reading an own write adds nothing to the read-set,
and an unrelated concurrent commit does not force a retry."
  (with-ryow-graph (g)
    (let ((attempts 0) a)
      (with-transaction () (setf a (make-ryow-node :k "a" :tag "t")))
      (with-transaction ()
        (incf attempts)
        (let ((c (copy a))) (setf (ryow-node-k c) "a2") (save c))
        (lookup-vertex (id a))
        (is (zerop (graph-db::object-set-count
                    (graph-db::read-set graph-db::*transaction*))))
        (when (= attempts 1)
          (bt:join-thread
           (bt:make-thread
            (lambda ()
              (let ((*graph* g))
                (with-transaction ()
                  (make-ryow-node :k "other" :tag "t"))))))))
      (is (= 1 attempts)))))

;;; --- GH #658: a read costs its answer, not the transaction's writes -------

(defun ryow-growth (fn)
  "The cost of (FN 160) over that of (FN 80), in nodes keyed: about 2
when a read costs its answer, 4 when it walks every write."
  (flet ((cost (n)
           (let ((*ryow-keyed* 0))
             (funcall fn n)
             *ryow-keyed*)))
    (/ (cost 160) (cost 80) 1.0)))

(test ryow-index-lookup-cost-follows-the-answer
  "GH #658: a write, then an exact and a missing lookup, N times over.
Each lookup walked every write of the transaction."
  (with-ryow-graph (g)
    (is (> 2.5 (ryow-growth
                (lambda (n)
                  (with-transaction ()
                    (dotimes (i n)
                      (let ((k (format nil "~D-~D" n i)))
                        (make-ryow-cost :ck k)
                        (assert (= 1 (length (index-lookup
                                              g 'ryow-cost 'ck k))))
                        (assert (null (index-lookup g 'ryow-cost 'ck
                                                    "none"))))))))))))

(test ryow-unbuilt-index-lookup-cost-follows-the-answer
  "GH #658 on a store's first load, whose index is a new transient one
at each read (GH #416): two fresh stores, nothing committed in either."
  (is (> 2.5 (ryow-growth
              (lambda (n)
                (with-ryow-graph (g)
                  (with-transaction ()
                    (dotimes (i n)
                      (let ((k (format nil "~D" i)))
                        (make-ryow-cost :ck k)
                        (assert (= 1 (length (index-lookup
                                              g 'ryow-cost 'ck k)))))))))))))

(test ryow-unique-lookup-cost-follows-the-answer
  "GH #658: UNIQUE-LOOKUP walked every write too."
  (with-ryow-graph (g)
    (is (> 2.5 (ryow-growth
                (lambda (n)
                  (with-transaction ()
                    (dotimes (i n)
                      (let ((k (format nil "~D-~D" n i)))
                        (make-ryow-cost :cu k)
                        (assert (unique-lookup g 'ryow-cost 'cu k))
                        (assert (null (unique-lookup g 'ryow-cost 'cu
                                                     "none"))))))))))))

(test ryow-adjacency-cost-follows-the-answer
  "GH #658: the edges at a vertex, out and in, and between two, asked
after each edge written."
  (with-ryow-graph (g)
    (is (> 2.5 (ryow-growth
                (lambda (n)
                  (with-transaction ()
                    (dotimes (i n)
                      (let ((a (make-ryow-node :k "a" :tag "t"))
                            (b (make-ryow-node :k "b" :tag "t")))
                        (make-ryow-cost-link :from a :to b)
                        (assert (= 1 (length (outgoing-edges a))))
                        (assert (= 1 (length (incoming-edges b))))
                        (assert (edge-exists-p 'ryow-cost-link a b))
                        (assert (not (edge-exists-p
                                      'ryow-cost-link b a))))))))))))

(defun ryow-dice (seed)
  "A function of N that answers 0 .. N-1, the same run for one SEED."
  (let ((state seed))
    (lambda (n)
      (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
      (mod (ash state -8) n))))

(defun ryow-ids (nodes)
  (sort (mapcar (lambda (n) (string-id (id n))) nodes) #'string<))

(test ryow-index-reads-match-a-model-after-every-write
  "GH #658: the own writes are filed by key, so each way a key can move
is one a stale entry can hide behind: a create, a slot set on a create
or on a saved copy, a save, a delete, an undelete.  After each, every
exact, prefix and range read must answer what the model holds."
  (let ((ks #("a" "b" "c")) (tags #("t" "u" "v")))
    (dolist (seed '(1 2 3 4 5 6))
      (with-ryow-graph (g)
        (let ((dice (ryow-dice seed)) (model '()) (wrong '()))
          ;; MODEL: (ID WRITABLE-NODE-OR-NIL K TAG LIVE-P)
          (labels ((pick (v) (aref v (funcall dice (length v))))
                   (want (pred)
                     (sort (loop for (id nil k tag live) in model
                                 when (and live (funcall pred k tag))
                                   collect (string-id id))
                           #'string<))
                   (check (step what got pred)
                     (unless (equal (ryow-ids got) (want pred))
                       (push (list seed step what) wrong)))
                   (check-all (step)
                     (loop for tag across tags
                           do (check step (list :tag tag)
                                     (index-lookup g 'ryow-node 'tag tag)
                                     (lambda (k x) (declare (ignore k))
                                       (equal x tag))))
                     (loop for k across ks
                           do (check step (list :prefix k)
                                     (index-lookup g 'ryow-node '(k tag)
                                                   (list k) :prefix t)
                                     (lambda (x tag) (declare (ignore tag))
                                       (equal x k)))
                              (check step (list :both k)
                                     (index-lookup g 'ryow-node '(k tag)
                                                   (list k "t"))
                                     (lambda (x tag)
                                       (and (equal x k) (equal tag "t")))))
                     (check step :range
                            (index-range g 'ryow-node 'tag
                                         :start "t" :end "u")
                            (lambda (k tag) (declare (ignore k))
                              (and (string<= "t" tag) (string<= tag "u"))))
                     (check step :scan
                            (map-vertices #'identity g
                                          :vertex-type 'ryow-node
                                          :collect-p t)
                            (constantly t))))
            (with-transaction ()
              (dotimes (i 5)
                (let* ((k (pick ks)) (tag (pick tags))
                       (n (make-ryow-node :k k :tag tag)))
                  (push (list (id n) nil k tag t) model))))
            (with-transaction ()
              (dotimes (step 60)
                (let* ((row (elt model (funcall dice (length model))))
                       (live (fifth row)) (node (second row))
                       (k (pick ks)) (tag (pick tags)))
                  (case (funcall dice 6)
                    ((0 1)
                     (let ((n (make-ryow-node :k k :tag tag)))
                       (push (list (id n) n k tag t) model)))
                    ;; A create or a saved copy, its slots set in place.
                    (2 (when (and live node)
                         (setf (ryow-node-k node) k (third row) k)))
                    (3 (when (and live node)
                         (setf (graph-db::node-slot-value node :tag) tag
                               (fourth row) tag)))
                    (4 (when (and live
                                  (not (graph-db::node-created-in-transaction-p
                                        (lookup-vertex (first row))
                                        graph-db::*transaction*)))
                         (let ((c (copy (lookup-vertex (first row)))))
                           (setf (ryow-node-k c) k (ryow-node-tag c) tag)
                           (save c)
                           (setf (second row) c (third row) k
                                 (fourth row) tag))))
                    (5 (when live
                         (mark-deleted (lookup-vertex (first row)))
                         (setf (fifth row) nil (second row) nil)))))
                (check-all step))
              (is (null wrong) "seed, step, read: ~S" (reverse wrong)))
            (setf wrong '())
            (check-all :committed)
            (is (null wrong) "once committed: ~S" wrong)))))))

(test ryow-edge-reads-match-a-model-after-every-write
  "GH #658: the same for the edges at a vertex and between two."
  (dolist (seed '(1 2 3))
    (with-ryow-graph (g)
      (let ((dice (ryow-dice seed)) (vs #()) (edges '()) (wrong '()))
        (flet ((check (step what got pred)
                 (unless (equal (ryow-ids got)
                                (ryow-ids (mapcar #'first
                                                  (remove-if-not pred
                                                                 edges))))
                   (push (list seed step what) wrong))))
          (with-transaction ()
            (setf vs (coerce (loop repeat 3
                                   collect (make-ryow-node :k "a" :tag "t"))
                             'vector)))
          (with-transaction ()
            (dotimes (step 40)
              (let ((a (funcall dice 3)) (b (funcall dice 3)))
                (if (or (null edges) (plusp (funcall dice 3)))
                    (push (list (make-ryow-link :from (aref vs a)
                                                :to (aref vs b))
                                a b)
                          edges)
                    (let ((row (elt edges (funcall dice (length edges)))))
                      (mark-deleted (lookup-edge (id (first row))))
                      (setf edges (remove row edges)))))
              (dotimes (i 3)
                (check step (list :out i) (outgoing-edges (aref vs i))
                       (lambda (e) (= i (second e))))
                (check step (list :in i) (incoming-edges (aref vs i))
                       (lambda (e) (= i (third e))))
                (dotimes (j 3)
                  (check step (list :between i j)
                         (map-edges #'identity g :edge-type 'ryow-link
                                                 :from-vertex (aref vs i)
                                                 :to-vertex (aref vs j)
                                                 :collect-p t)
                         (lambda (e) (and (= i (second e))
                                          (= j (third e)))))
                  (unless (eq (and (edge-exists-p 'ryow-link (aref vs i)
                                                  (aref vs j))
                                   t)
                              (and (find-if (lambda (e)
                                              (and (= i (second e))
                                                   (= j (third e))))
                                            edges)
                                   t))
                    (push (list seed step :exists i j) wrong)))))))
        (is (null wrong) "seed, step, read: ~S" (reverse wrong))))))

(test ryow-unique-lookup-matches-a-model-after-every-write
  "GH #658: the same for a unique key, which one node holds at a time."
  (dolist (seed '(1 2 3))
    (with-ryow-graph (g)
      (let ((dice (ryow-dice seed)) (holders '()) (wrong '())
            (codes #("a" "b" "c" "d" "e")))
        ;; HOLDERS: (CODE . NODE).  Never committed: a key freed and
        ;; taken again in one transaction is refused there (GH #636).
        (block nil
          (with-transaction ()
            (dotimes (step 60)
              (let* ((code (aref codes (funcall dice 5)))
                     (row (assoc code holders :test #'equal)))
                (cond ((null row)
                       (if (and holders (zerop (funcall dice 2)))
                           (let ((moved (first holders)))
                             (setf (ryow-cost-cu (cdr moved)) code
                                   (car moved) code))
                           (push (cons code (make-ryow-cost :cu code))
                                 holders)))
                      ((zerop (funcall dice 2))
                       (mark-deleted (cdr row))
                       (setf holders (remove row holders)))))
              (loop for code across codes
                    for want = (cdr (assoc code holders :test #'equal))
                    for got = (unique-lookup g 'ryow-cost 'cu code)
                    unless (equalp (and want (id want)) (and got (id got)))
                      do (push (list seed step code) wrong)))
            (return)))
        (is (null wrong) "seed, step, code: ~S" (reverse wrong))))))

(test ryow-a-scan-that-writes-visits-each-node-once
  "GH #658: what counts as the transaction's own in a scan is what it had
written when the scan began.  A body that saves the node it is given, or
one the walk has yet to reach, or makes more, changes neither: each node
there at the start is visited once, and no other."
  (with-ryow-graph (g)
    (let (a (nodes '()) (edges '()))
      (with-transaction ()
        (setf a (make-ryow-node :k "hub" :tag "hub"))
        (dotimes (i 4)
          (let ((n (make-ryow-node :k "n" :tag "t")))
            (push n nodes)
            (push (make-ryow-link :from a :to n) edges))))
      (with-transaction ()
        ;; An own write of each kind first, so there is an own half.
        (let ((n (make-ryow-node :k "n" :tag "t")))
          (push n nodes)
          (push (make-ryow-link :from a :to n) edges))
        (flet ((check (what want scan)
                 (let ((seen '()))
                   (funcall scan (lambda (n)
                                   (push n seen)
                                   (make-ryow-link
                                    :from a
                                    :to (make-ryow-node :k "m" :tag "m"))
                                   (when (null (rest seen))
                                     (dolist (x (rest want))
                                       (save (copy (graph-db::%node-by-id
                                                    (id x) g)))))))
                   (is (equal (ryow-ids want) (ryow-ids seen)) what))))
          (check "edges at a vertex" edges
                 (lambda (see)
                   (map-edges see g :edge-type 'ryow-link :vertex a
                                    :direction :out)))
          (check "edges between two" (last edges)
                 (lambda (see)
                   (map-edges see g :edge-type 'ryow-link :from-vertex a
                                    :to-vertex (first (last nodes)))))
          (check "vertices by type" (cons (first nodes)
                                          (append (rest nodes) (list a)))
                 (lambda (see)
                   (map-vertices (lambda (v)
                                   (unless (equal "m" (ryow-node-tag v))
                                     (funcall see v)))
                                 g :vertex-type 'ryow-node))))))))

(test ryow-a-key-that-flips-leaves-nothing-to-reread
  "GH #658: a node filed again under a key it had before leaves its old
entry stale; the next read of that key drops it."
  (with-ryow-graph (g)
    (with-transaction ()
      (let ((n (make-ryow-node :k "a" :tag "t")))
        (dotimes (i 50)
          (setf (ryow-node-tag n) (if (evenp i) "u" "t"))
          (assert (= 1 (length (index-lookup g 'ryow-node 'tag
                                             (if (evenp i) "u" "t"))))))
        (let ((longest 0))
          (maphash (lambda (name file)
                     (declare (ignore name))
                     (maphash (lambda (key row)
                                (declare (ignore key))
                                (setf longest (max longest (length row))))
                              (graph-db::overlay-file-entries file)))
                   (graph-db::own-writes-files
                    (graph-db::%own-writes-of graph-db::*transaction*)))
          (is (>= 2 longest)))))))

(test ryow-a-create-after-a-delete-of-its-id-stays-deleted
  "The write-set wins over the create-set whichever came last, as the
commit applies them (GH #658: writes now arrive one at a time)."
  (with-ryow-graph (g)
    (let (a)
      (with-transaction () (setf a (make-ryow-node :k "a" :tag "t")))
      (with-transaction ()
        (graph-db::overlay-of graph-db::*transaction*)
        (mark-deleted a)
        (make-ryow-node :k "again" :tag "t" :id (id a))
        (is (typep (graph-db::overlay-effective-write
                    (graph-db::overlay-of graph-db::*transaction*) (id a))
                   'graph-db::tx-delete))
        (is (null (index-lookup g 'ryow-node 'tag "t")))))))

(test ryow-a-change-behind-the-files-back-is-seen
  "A node's deleted flag set and cleared again without a write, and a
key's own string changed in place and saved: the filed reads answer from
the node as it is (GH #658)."
  (with-ryow-graph (g)
    (flet ((hits (tag)
             (length (index-lookup g 'ryow-node 'tag tag))))
      (with-transaction ()
        (let ((n (make-ryow-node :k "a" :tag "t"))
              (u (make-ryow-cost :ck "a" :cu "a")))
          (is (= 1 (hits "t")))
          (is-true (unique-lookup g 'ryow-cost 'cu "a"))
          (setf (graph-db::deleted-p n) t
                (graph-db::deleted-p u) t)
          (is (= 0 (hits "t")))
          (is (null (unique-lookup g 'ryow-cost 'cu "a")))
          (setf (graph-db::deleted-p n) nil
                (graph-db::deleted-p u) nil)
          (is (= 1 (hits "t")))
          (is-true (unique-lookup g 'ryow-cost 'cu "a"))))
      (let ((stored (with-transaction ()
                      (make-ryow-node :k "b" :tag (copy-seq "u")))))
        (with-transaction ()
          (let ((c (copy stored)) (tag (copy-seq "v")))
            (setf (ryow-node-tag c) tag)
            (save c)
            (is (= 1 (hits "v")))
            (setf (char tag 0) #\w
                  (ryow-node-tag c) tag)
            (is (= 0 (hits "v")))
            (is (= 1 (hits "w")))))))))

(test ryow-a-vector-key-is-found-in-its-transaction
  "An own node under a vector key answers to an equal vector, not only
to the same one (GH #657, #658)."
  (with-ryow-graph (g)
    (with-transaction ()
      (let ((n (make-ryow-cost :ck (vector 1 "a") :cu (vector 2 "b"))))
        (flet ((found (nodes) (mapcar #'id nodes)))
          (is (equalp (list (id n))
                      (found (index-lookup g 'ryow-cost 'ck
                                           (vector 1 "a")))))
          (is (null (index-lookup g 'ryow-cost 'ck (vector 1 "b"))))
          (is (equalp (id n) (id (unique-lookup g 'ryow-cost 'cu
                                                (vector 2 "b")))))
          (is (null (unique-lookup g 'ryow-cost 'cu (vector 2)))))))))
