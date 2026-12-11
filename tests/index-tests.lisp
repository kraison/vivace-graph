;;;; Tests for the general ordered secondary index (:INDEX slot option / DEF-INDEX).
;;;; See docs/general-index-design.md.  The index is "\:unique minus enforcement":
;;;; equality lookup + ascending range, NIL-exempt, class-scoped (spans subclasses),
;;;; maintained on the commit apply path, durable (on-disk sidecar), backend-agnostic.

(in-package #:graph-db/test)

(defparameter *ix-graph-name* :graph-db-index-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *ix-graph-name* graph-db::*schema-node-metadata*) nil))

(def-vertex ix-person ()
  ((name  :initarg :name  :accessor ix-name  :index t)              ; plain index
   (age   :initarg :age   :accessor ix-age   :index t)              ; numeric range
   (email :initarg :email :accessor ix-email :index string-downcase) ; canonicalized
   (note  :initarg :note  :accessor ix-note))                       ; NOT indexed
  :graph-db-index-test)

;; A subclass: an :INDEX slot on the parent is one shared index across subclasses.
(def-vertex ix-employee (ix-person)
  ((title :initarg :title :accessor ix-title))
  :graph-db-index-test)

;; The standalone declaration surface: index NOTE, which is NOT marked :index t on
;; the slot, with a canonicalizer.  Declared before any graph is open -> registered,
;; then built at open (or maintained on apply for a fresh make-graph).
(def-index ix-person note :graph-db-index-test :canonicalize string-downcase)

;; Multi-slot: the endpoint-identity shape (namespace, external-key) (GH #107).
(def-vertex ix-claim ()
  ((ns  :initarg :ns  :accessor ix-ns)
   (key :initarg :key :accessor ix-key)
   (rel :initarg :rel :accessor ix-rel))
  :graph-db-index-test)

(def-index ix-claim (ns key rel) :graph-db-index-test)

;; The ambiguous shape from code review: slot A independently marked :index
;; with ITS OWN canonicalizer, AND the first slot of an unrelated multi-slot
;; def-index (A B) with a DIFFERENT canonicalizer.  On reopen, resolving
;; (A B)'s canonicalizer must not accidentally match A's own single-slot
;; :INDEX declaration just because they share a name -- string-upcase (A's)
;; vs string-downcase ((A B)'s) are deliberately conflicting transforms, so a
;; wrong match is observable, not just "no transform happened to still work"
;; (GH #107).
(def-vertex ix-dual ()
  ((a :initarg :a :accessor ix-dual-a :index string-upcase)
   (b :initarg :b :accessor ix-dual-b))
  :graph-db-index-test)

(def-index ix-dual (a b) :graph-db-index-test :canonicalize string-downcase)

;; Multi-slot with a POSITIONAL :canonicalize -- component 0 downcased,
;; component 1 (NIL entry) left as identity (GH #107, Task 6).
(def-index ix-claim (ns key) :graph-db-index-test
  :canonicalize (string-downcase nil))

;; Single-slot backward-compatibility gate: :canonicalize as a #'FN function
;; designator, not a bare symbol -- #'FN reads as (FUNCTION FN), a cons, so
;; this pins that a single-slot spec is not misread as a positional list
;; (GH #107, Task 6).
(def-vertex ix-solo ()
  ((tag :initarg :tag :accessor ix-solo-tag))
  :graph-db-index-test)

(def-index ix-solo tag :graph-db-index-test :canonicalize #'string-downcase)

;; A SECOND graph whose schema carries NO MOP :INDEX slot at all, so every
;; index in it is DEF-INDEX-only.  *IX-GRAPH-NAME* cannot show that shape:
;; IX-PERSON's :INDEX slots make a MOP-only guard answer T for the whole
;; graph, masking the case where the guard is the only thing standing between
;; a DEF-INDEX and a silent drop (GH #107).
(defparameter *ix-di-graph-name* :graph-db-index-defonly-test)

(eval-when (:load-toplevel :execute)
  (setf (gethash *ix-di-graph-name* graph-db::*schema-node-metadata*) nil))

(def-vertex ix-di-claim ()
  ((ns  :initarg :ns  :accessor ix-di-ns)
   (ky  :initarg :ky  :accessor ix-di-ky))
  :graph-db-index-defonly-test)

;; Declared, but deliberately never given a node: only INSTALL creates its
;; SLOT-INDEX, since REBUILD only creates one when it meets a node.
(def-vertex ix-di-empty ()
  ((tag :initarg :tag :accessor ix-di-tag))
  :graph-db-index-defonly-test)

(def-index ix-di-claim (ns ky) :graph-db-index-defonly-test)
(def-index ix-di-empty tag :graph-db-index-defonly-test)

(def-suite index-suite
  :description "General ordered secondary index (:INDEX / def-index)."
  :in graph-db-suite)

(in-suite index-suite)

(defmacro with-ix-graph ((g &key (backend :skip-list)) &body body)
  "A fresh on-disk graph named *IX-GRAPH-NAME* on BACKEND, in a temp dir."
  (let ((dir (gensym)))
    `(with-temp-directory (,dir)
       (let ((,g (make-graph *ix-graph-name* (namestring ,dir)
                             :buffer-pool-size 1000 :index-backend ,backend)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g))
           (collect-garbage))))))

(defmacro with-ix-bplus-graph ((g) &body body)
  "WITH-IX-GRAPH on the B+ tree index backend."
  `(with-ix-graph (,g :backend :bplus-tree) ,@body))

(defmacro with-ix-memory-graph ((g) &body body)
  "A fresh in-memory graph named *IX-GRAPH-NAME*, in a temp dir."
  (let ((dir (gensym)))
    `(with-temp-directory (,dir)
       (let ((,g (graph-db::make-memory-graph *ix-graph-name* (namestring ,dir))))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

(defmacro with-ix-di-graph ((g) &body body)
  "A fresh on-disk graph named *IX-DI-GRAPH-NAME* (def-index-only schema)."
  (let ((dir (gensym)))
    `(with-temp-directory (,dir)
       (let ((,g (make-graph *ix-di-graph-name* (namestring ,dir)
                             :buffer-pool-size 1000)))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (ignore-errors (close-graph ,g))
           (collect-garbage))))))

(defun ix-names (nodes) (sort (mapcar #'ix-name nodes) #'string<))

;;; --- characterisation: single-slot behaviour must survive Task 3 (GH #107) --

(test characterise-single-slot-equality-and-range
  "Pins the caller-visible single-slot contract across the slot-list refactor."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-person :name "a" :age 30)
      (make-ix-person :name "b" :age 40)
      (make-ix-person :name "c" :age 50))
    (is (equal '("a") (ix-names (index-lookup g 'ix-person 'name "a"))))
    (is (equal '("a" "b") (ix-names (index-range g 'ix-person 'age
                                                 :start 30 :end 40))))
    (is (null (index-lookup g 'ix-person 'name "nope")))))

(test characterise-single-slot-canonicalizer-and-unindexed
  "Pins canonicalized lookup and the error on a genuinely unindexed slot."
  (with-ix-graph (g)
    (with-transaction () (make-ix-person :name "d" :email "D@X.COM"))
    (is (equal '("d") (ix-names (index-lookup g 'ix-person 'email "d@x.com"))))
    ;; Typed: the caller's error, not a defect (GH #286).
    (signals graph-db:query-precondition-error
      (index-lookup g 'ix-person 'title "x"))))

;;; --- the generalised composite comparator (GH #107) -------------------------

(test index-comparator-matches-reduce-comp-at-arity-2
  "%INDEX-COMP-LESSP must order 2-element keys exactly as REDUCE-COMP-LESSP, or
every existing single-slot index would need a rebuild."
  (let ((a (list "alice" graph-db::+null-key+))
        (b (list "bob"   graph-db::+null-key+))
        (c (list "alice" graph-db::+max-key+)))
    (is (eq (graph-db::reduce-comp-lessp a b)
            (graph-db::%index-comp-lessp a b)))
    (is (eq (graph-db::reduce-comp-lessp a c)
            (graph-db::%index-comp-lessp a c)))
    (is (eq (graph-db::reduce-comp-lessp b a)
            (graph-db::%index-comp-lessp b a)))
    (is (eq (graph-db::reduce-equal a a) (graph-db::%index-equal a a)))
    (is (eq (graph-db::reduce-equal a b) (graph-db::%index-equal a b)))))

(test index-comparator-orders-tuples-and-prefix-bounds
  "Longer keys order component-wise; a short bound key sorts before any
longer key sharing its prefix, so a prefix range scan terminates correctly."
  (let ((k  (list "a" "b" "c" graph-db::+null-key+))
        (lo (list "a" "b"))
        (hi (list "a" "b" graph-db::+max-sentinel+ graph-db::+max-key+)))
    (is-true  (graph-db::%index-comp-lessp lo k))
    (is-false (graph-db::%index-comp-lessp hi k))
    (is-true  (graph-db::%index-comp-lessp k hi))
    (is-false (graph-db::%index-equal lo k))))

(test null-component-orders-below-real-values
  "+NULL-COMPONENT+ sits above +MIN-SENTINEL+ and below every real value, so a
null-bearing tuple falls inside a prefix scan of its populated parts (#107)."
  (is-true  (less-than graph-db::+min-sentinel+ graph-db::+null-component+))
  (is-false (less-than graph-db::+null-component+ graph-db::+min-sentinel+))
  (is-true  (less-than graph-db::+null-component+ graph-db::+max-sentinel+))
  (is-true  (less-than graph-db::+null-component+ 0))
  (is-true  (less-than graph-db::+null-component+ "a"))
  (is-true  (less-than graph-db::+null-component+ 'zzz))
  (is-false (less-than 0 graph-db::+null-component+))
  (is-false (less-than "a" graph-db::+null-component+))
  (is-false (less-than graph-db::+null-component+ graph-db::+null-component+)))

(test null-component-orders-below-timestamps-and-uuids
  "The +NULL-COMPONENT+ block enumerates concrete types explicitly rather than
falling back to a general catch-all, so TIMESTAMP and UUID:UUID -- which have
their own LESS-THAN methods (utilities.lisp) -- need their own overrides too:
without one, dispatch silently falls through to the generic SYMBOL methods
and inverts the ordering, breaking transitivity with e.g. number (#107)."
  (let ((ts (local-time:now))
        (id (uuid:make-v4-uuid)))
    (is-true  (less-than graph-db::+null-component+ ts))
    (is-false (less-than ts graph-db::+null-component+))
    (is-true  (less-than graph-db::+null-component+ id))
    (is-false (less-than id graph-db::+null-component+))))

;;; --- equality ---------------------------------------------------------------

(test lookup-returns-all-sharing-nodes
  "index-lookup returns every node with the value (a non-unique slot -> many ids)."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-person :name "a" :age 30)
      (make-ix-person :name "b" :age 30)
      (make-ix-person :name "c" :age 40))
    (is (equal '("a" "b") (ix-names (index-lookup g 'ix-person 'age 30))))
    (is (equal '("c")     (ix-names (index-lookup g 'ix-person 'age 40))))
    (is (null (index-lookup g 'ix-person 'age 99)))))

(test lookup-canonicalized
  "A canonicalizer (string-downcase) index matches case-insensitively; the probe is
canonicalized too."
  (with-ix-graph (g)
    (with-transaction () (make-ix-person :name "a" :email "Alice@X.com"))
    (is (equal '("a") (ix-names (index-lookup g 'ix-person 'email "alice@x.com"))))
    (is (equal '("a") (ix-names (index-lookup g 'ix-person 'email "ALICE@X.COM"))))))

(test null-and-unbound-excluded
  "A NULL / unbound indexed slot is not indexed (SQL-style); a declared-but-empty
index is a legitimate empty result, not an error."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-person :name "a" :age 30)                ; email unbound
      (make-ix-person :name "b" :age 30 :email nil)     ; email NIL
      (make-ix-person :name "c" :age 30 :email "c@x"))  ; email present
    ;; only the node with a real email is indexed
    (is (equal '("c") (ix-names (index-lookup g 'ix-person 'email "c@x"))))
    (is (= 1 (graph-db::ix-count (graph-db::%secondary-index-lookup g 'ix-person 'email))))
    ;; querying a declared index for a value nobody holds -> empty, not an error
    (is (null (index-lookup g 'ix-person 'email "nobody@x")))))

;;; --- multi-slot tuple keys (GH #107) ------------------------------------

(test multi-slot-index-finds-exact-tuple
  "A three-component index resolves an exact tuple (#107)."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-claim :ns "ops" :key "e1" :rel "at")
      (make-ix-claim :ns "ops" :key "e2" :rel "at"))
    (let ((hits (index-lookup g 'ix-claim '(ns key rel)
                             (list "ops" "e1" "at"))))
      (is (= 1 (length hits)))
      (is (string= "e1" (ix-key (first hits)))))))

(test multi-slot-index-stores-null-component
  "A tuple with a null component is still indexed, so it stays findable (#107)."
  (with-ix-graph (g)
    (with-transaction () (make-ix-claim :ns "ops" :key nil :rel "at"))
    (is (= 1 (length (index-lookup g 'ix-claim '(ns key rel)
                                   (list "ops") :prefix t))))))

;;; --- query API: tuple lookup and :prefix (GH #107, Task 7) -----------------

(test short-value-without-prefix-signals
  "A value list shorter than the arity must signal, never silently return a
superset -- silent-wrong-answer is this project's dominant defect shape (#107)."
  (with-ix-graph (g)
    (with-transaction () (make-ix-claim :ns "ops" :key "e1" :rel "at"))
    (signals error (index-lookup g 'ix-claim '(ns key rel) (list "ops")))
    (is (= 1 (length (index-lookup g 'ix-claim '(ns key rel)
                                   (list "ops") :prefix t))))))

(test long-value-signals-even-with-prefix
  "Too MANY values is never a prefix scan -- :PREFIX T does not rescue an
overshoot, only a shortfall (#107)."
  (with-ix-graph (g)
    (with-transaction () (make-ix-claim :ns "ops" :key "e1" :rel "at"))
    (signals error (index-lookup g 'ix-claim '(ns key rel)
                                 (list "ops" "e1" "at" "extra") :prefix t))))

(test prefix-lookup-finds-null-trailing-components
  "A prefix lookup must return a row whose components BEYOND the queried
prefix are null (stored as +NULL-COMPONENT+) -- otherwise storing nulls
rather than skipping them (Task 5) buys nothing (#107)."
  (with-ix-graph (g)
    (with-transaction () (make-ix-claim :ns "ops" :key "e1" :rel nil))
    (let ((hits (index-lookup g 'ix-claim '(ns key rel)
                              (list "ops" "e1") :prefix t)))
      (is (= 1 (length hits)))
      (is (string= "e1" (ix-key (first hits))))
      (is (null (ix-rel (first hits)))))))

(test index-range-multi-slot-full-tuple-bounds
  "INDEX-RANGE on a multi-slot index accepts a full-arity tuple for :START/
:END -- an exact-tuple window, the bounded fast path (#107)."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-claim :ns "ops" :key "e1" :rel "at")
      (make-ix-claim :ns "ops" :key "e2" :rel "at")
      (make-ix-claim :ns "sec" :key "e9" :rel "at"))
    (is (equal '("e1")
               (mapcar #'ix-key
                       (index-range g 'ix-claim '(ns key rel)
                                   :start (list "ops" "e1" "at")
                                   :end   (list "ops" "e1" "at")))))))

(test index-range-multi-slot-short-tuple-bounds
  "INDEX-RANGE on a multi-slot index also accepts a SHORT (fewer than arity)
tuple for :START/:END, padded like an equality prefix scan so the bounded
fast path never mis-scopes to an id-position sentinel compared against a
value component (#107)."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-claim :ns "ops" :key "e1" :rel "at")
      (make-ix-claim :ns "ops" :key "e2" :rel "at")
      (make-ix-claim :ns "ops" :key "e3" :rel "near")
      (make-ix-claim :ns "sec" :key "e9" :rel "at"))
    (is (equal '("e1" "e2")
               (sort (mapcar #'ix-key
                             (index-range g 'ix-claim '(ns key rel)
                                         :start (list "ops" "e1")
                                         :end   (list "ops" "e2")))
                     #'string<)))))

(defun ix-ns-key-rows (g &rest range)
  "INDEX-RANGE over IX-CLAIM's (ns key rel) index as (ns key) pairs, ascending."
  (mapcar (lambda (n) (list (ix-ns n) (ix-key n)))
          (apply #'index-range g 'ix-claim '(ns key rel) range)))

(defmacro short-end-alone-includes-its-extensions-on (make-graph-macro)
  "The #413 check inside MAKE-GRAPH-MACRO, one bound at a time."
  `(,make-graph-macro (g)
     (with-transaction ()
       (make-ix-claim :ns "a" :key "x" :rel "at")
       (make-ix-claim :ns "d" :key "x" :rel "at")
       (make-ix-claim :ns "d" :key "y" :rel "at")
       (make-ix-claim :ns "e" :key "x" :rel "at"))
     (is (equal '(("a" "x") ("d" "x") ("d" "y"))
                (ix-ns-key-rows g :end '("d")))
         ":end alone, a short tuple, includes its extensions")
     (is (equal '(("d" "x") ("d" "y") ("e" "x"))
                (ix-ns-key-rows g :start '("d")))
         ":start alone, a short tuple, begins at its first extension")
     (is (equal '(("a" "x") ("d" "x") ("d" "y"))
                (ix-ns-key-rows g :start '("a") :end '("d")))
         "both bounds: the same rows as :end alone, below \"e\"")
     (is (equal '(("a" "x") ("d" "x") ("d" "y") ("e" "x"))
                (ix-ns-key-rows g))
         "no bound: every row")))

(test index-range-short-end-alone-includes-its-extensions
  "GH #413: a short END tuple is a prefix bound, so [START, END] takes
every stored tuple that starts with END -- whether or not START is also
given.  Before the fix the single-bound path filtered on the bare tuple,
under which a strict prefix sorts BEFORE its extensions, so :end '(\"d\")
alone dropped the (\"d\" ...) rows the two-bound path returned."
  (short-end-alone-includes-its-extensions-on with-ix-graph))

(test index-range-short-end-alone-includes-its-extensions-bplus
  "GH #413 on the B+ tree backend."
  (short-end-alone-includes-its-extensions-on with-ix-bplus-graph))

(test index-range-short-end-alone-includes-its-extensions-memory
  "GH #413 on the memory-graph backend."
  (short-end-alone-includes-its-extensions-on with-ix-memory-graph))

(test index-range-open-ended-over-arity-start-signals
  "An over-arity :START alone (no :END) must signal -- the open-ended
(single-bound) path needs the same arity ceiling as the bounded one, or it
silently mis-filters rows out via %INDEX-VALUE-LESSP's length tie-break
instead of erroring (#107)."
  (with-ix-graph (g)
    (with-transaction () (make-ix-claim :ns "ops" :key "e1" :rel "at"))
    (signals error
      (index-range g 'ix-claim '(ns key rel)
                  :start (list "ops" "e1" "at" "extra")))))

(test index-range-open-ended-over-arity-end-signals
  "Same defect, mirrored on :END alone (no :START) (#107)."
  (with-ix-graph (g)
    (with-transaction () (make-ix-claim :ns "ops" :key "e1" :rel "at"))
    (signals error
      (index-range g 'ix-claim '(ns key rel)
                  :end (list "ops" "e1" "at" "extra")))))

(test all-null-query-prefix-is-a-real-prefix
  "GH #107 (whole-branch review): %INDEX-KEY computed its \"every component is
null\" gate over the GIVEN components rather than over the index ARITY, so an
all-null PREFIX -- a legitimate query, since the write side stores a null
component as +NULL-COMPONENT+ and the row does sit under it -- was
indistinguishable from \"no key at all\" and silently returned NIL.  The
lookup then found nothing and MAP-INDEX, seeing a NIL bound, went open-ended.
Only the read side was wrong; the write side has always been right."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-claim :ns nil :key "q" :rel "z")
      (make-ix-claim :ns "m" :key "n" :rel "o")
      (make-ix-claim :ns "x" :key "y" :rel "z"))
    (is (= 1 (length (index-lookup g 'ix-claim '(ns key rel) '(nil)
                                   :prefix t)))
        "the null-leading row is findable by its stored +NULL-COMPONENT+")
    (is (= 1 (length (index-range g 'ix-claim '(ns key rel)
                                  :start '(nil) :end '(nil))))
        "a (nil)..(nil) window is the null-leading rows, not every row")
    ;; The other half of the arity gate: at FULL arity an all-null tuple is
    ;; genuinely absent (%INDEX-TUPLE-KEY declines to index it), so NIL stands.
    (is (null (index-lookup g 'ix-claim '(ns key rel) '(nil nil nil)))
        "a full-arity all-null probe still matches nothing")))

;;; --- declaration surface: positional :canonicalize (GH #107, Task 6) -------

(test resolve-index-canonicalizers-positional-vs-single-spec
  "White-box: %RESOLVE-INDEX-CANONICALIZERS must tell a positional list apart
from a single spec, even though #'FN and a LAMBDA form are both conses."
  ;; NIL / T -> identity at every position.
  (is (equal '(nil nil) (graph-db::%resolve-index-canonicalizers nil 2)))
  (is (equal '(nil nil) (graph-db::%resolve-index-canonicalizers t 2)))
  ;; A bare symbol is a single spec: component 0 only, the rest identity.
  (let ((cans (graph-db::%resolve-index-canonicalizers 'string-downcase 3)))
    (is (= 3 (length cans)))
    (is (eq (fdefinition 'string-downcase) (first cans)))
    (is (null (second cans)))
    (is (null (third cans))))
  ;; #'FN reads as (FUNCTION FN) -- a cons, but still a single spec.
  (let ((cans (graph-db::%resolve-index-canonicalizers
               '(function string-downcase) 2)))
    (is (= 2 (length cans)))
    (is (eq (fdefinition 'string-downcase) (first cans)))
    (is (null (second cans))))
  ;; A LAMBDA form is also a single spec, not a 3-element positional list.
  (let ((cans (graph-db::%resolve-index-canonicalizers
               '(lambda (x) (string-downcase x)) 1)))
    (is (= 1 (length cans)))
    (is (functionp (first cans))))
  ;; A genuine positional list: one entry per component, NIL = identity.
  (let ((cans (graph-db::%resolve-index-canonicalizers
               '(string-downcase nil) 2)))
    (is (= 2 (length cans)))
    (is (eq (fdefinition 'string-downcase) (first cans)))
    (is (null (second cans))))
  ;; A positional list entry may itself be #'FN or a LAMBDA form -- the
  ;; per-position delegation to %RESOLVE-INDEX-CANONICALIZER must handle
  ;; both, not just a bare symbol, inside the positional branch.
  (let ((cans (graph-db::%resolve-index-canonicalizers
               (list '(lambda (x) (string-upcase x)) 'string-downcase
                     '(function string-upcase))
               3)))
    (is (= 3 (length cans)))
    (is (functionp (first cans)))
    (is (string= "AB" (funcall (first cans) "ab")))
    (is (eq (fdefinition 'string-downcase) (second cans)))
    (is (eq (fdefinition 'string-upcase) (third cans))))
  ;; A positional list whose length does not match ARITY signals -- silent
  ;; truncation/padding would hide a caller's miscounted :CANONICALIZE list.
  (signals error (graph-db::%resolve-index-canonicalizers
                  '(string-downcase) 2))
  (signals error (graph-db::%resolve-index-canonicalizers
                  '(string-downcase nil nil) 2)))

(test multi-slot-canonicalizer-is-positional
  "A per-position canonicalizer applies to its own component only (#107)."
  (with-ix-graph (g)
    (with-transaction () (make-ix-claim :ns "OPS" :key "E1" :rel "at"))
    (is (= 1 (length (index-lookup g 'ix-claim '(ns key) (list "ops" "E1")))))
    (is (= 0 (length (index-lookup g 'ix-claim '(ns key) (list "ops" "e1")))))))

(test single-slot-def-index-function-designator-canonicalizer-unchanged
  "Backward-compatibility gate: a single-slot DEF-INDEX with a single #'FN
:canonicalize keeps behaving exactly as before Task 6's positional split --
applied to the one component, case-insensitive lookup either way."
  (with-ix-graph (g)
    (with-transaction () (make-ix-solo :tag "MixedCase"))
    (is (= 1 (length (index-lookup g 'ix-solo 'tag "mixedcase"))))
    (is (= 1 (length (index-lookup g 'ix-solo 'tag "MIXEDCASE"))))
    (is (= 0 (length (index-lookup g 'ix-solo 'tag "nope"))))))

;;; --- def-index (standalone declaration surface) -----------------------------

(test def-index-maintains-and-queries
  "A def-index on a slot NOT marked :index t is maintained on apply and queryable;
its :canonicalize (string-downcase) makes it case-insensitive."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-person :name "a" :note "Hello")
      (make-ix-person :name "b" :note "world")
      (make-ix-person :name "c" :note "hello"))
    (is (equal '("a" "c") (ix-names (index-lookup g 'ix-person 'note "HELLO"))))
    (is (equal '("b")     (ix-names (index-lookup g 'ix-person 'note "world"))))))

(test def-index-empty-is-nil-not-error
  "Querying a declared def-index with no entries yet is an empty result, not an error."
  (with-ix-graph (g)
    (is (null (index-lookup g 'ix-person 'note "nobody")))))

(test def-index-reopen
  "A def-index'd index is durable and reopens from the sidecar."
  (with-temp-directory (dir)
    (let ((g (make-graph *ix-graph-name* (namestring dir) :buffer-pool-size 1000)))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction () (make-ix-person :name "a" :note "Hi")))
        (close-graph g)))
    (let ((g (open-graph *ix-graph-name* (namestring dir) :buffer-pool-size 1000)))
      (unwind-protect
           (is (equal '("a") (ix-names (index-lookup g 'ix-person 'note "HI"))))
        (ignore-errors (close-graph g))
        (collect-garbage)))))

;;; --- def-index-only schema: rebuild / regenerate (GH #107) -----------------

(test regenerate-rebuilds-def-index-only-indexes
  "GH #107 (whole-branch review): REGENERATE-SECONDARY-INDEXES silently emptied
every DEF-INDEX-only index.  %GRAPH-HAS-INDEXED-SLOTS-P consulted only the MOP
:INDEX slots -- and EVERY multi-slot index is DEF-INDEX-only, there being no
MOP surface for a tuple -- so the guarded REBUILD no-opped after the delete,
and an EMPTY sidecar was persisted.  Lookups then returned empty rather than
signalling, %REQUIRE-INDEX reading that as declared-but-empty.  Its unique
counterpart %GRAPH-HAS-UNIQUE-SLOTS-P already consulted the DEF-UNIQUE
registry; the two surfaces diverged exactly here.  REGENERATE also has to run
INSTALL, as OPEN-GRAPH does, or a declared index with no live node is dropped
outright."
  (with-ix-di-graph (g)
    (with-transaction ()
      (make-ix-di-claim :ns "ops" :ky "e1")
      (make-ix-di-claim :ns "ops" :ky "e2"))
    (is-true (graph-db::%graph-has-indexed-slots-p g)
             "a DEF-INDEX declaration counts as an indexed slot")
    (is (= 2 (length (index-lookup g 'ix-di-claim '(ns ky) '("ops")
                                   :prefix t))))
    (graph-db::regenerate-secondary-indexes g)
    (is (= 2 (length (index-lookup g 'ix-di-claim '(ns ky) '("ops")
                                   :prefix t)))
        "regenerate rebuilt the def-index-only index from the nodes")
    (is-true (graph-db::%secondary-index-lookup g 'ix-di-empty '(tag))
             "INSTALL recreated a declared index whose owner has no nodes")))

;;; --- range ------------------------------------------------------------------

(test range-bounded-and-open
  "index-range returns the ordered subset in [start,end]; open ends work."
  (with-ix-graph (g)
    (with-transaction ()
      (dolist (a '(10 20 30 40 50))
        (make-ix-person :name (format nil "n~D" a) :age a)))
    (is (equal '(20 30 40)
               (mapcar #'ix-age (index-range g 'ix-person 'age :start 20 :end 40))))
    (is (equal '(10 20)
               (mapcar #'ix-age (index-range g 'ix-person 'age :end 20))))
    (is (equal '(40 50)
               (mapcar #'ix-age (index-range g 'ix-person 'age :start 40))))
    (is (equal '(10 20 30 40 50)
               (mapcar #'ix-age (index-range g 'ix-person 'age))))))

;;; --- maintenance: update / delete -------------------------------------------

(test update-moves-node-between-values
  "Updating an indexed slot releases the old value and claims the new one."
  (with-ix-graph (g)
    (let (id)
      (with-transaction () (setq id (id (make-ix-person :name "a" :age 30))))
      (with-transaction ()
        (let ((v (copy (lookup-vertex id))))
          (setf (ix-age v) 31)
          (save v)))
      (is (null (index-lookup g 'ix-person 'age 30)) "old value released")
      (is (equal '("a") (ix-names (index-lookup g 'ix-person 'age 31))) "new value claimed"))))

(test delete-removes-from-index
  "A deleted node drops out of the index."
  (with-ix-graph (g)
    (let (id)
      (with-transaction () (setq id (id (make-ix-person :name "a" :age 30))))
      (with-transaction () (mark-deleted (lookup-vertex id)))
      (is (null (index-lookup g 'ix-person 'age 30))))))

;;; --- scope: subclasses ------------------------------------------------------

(test subclasses-share-parent-index
  "An index on a parent slot covers subclass instances (one shared index)."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-person   :name "p" :age 30)
      (make-ix-employee :name "e" :age 30 :title "boss"))
    ;; querying via the parent class sees both
    (is (equal '("e" "p") (ix-names (index-lookup g 'ix-person 'age 30))))
    ;; querying via the subclass sees the subclass instance (rooted at
    ;; ancestor), and only it (GH #585)
    (is (equal '("e") (ix-names (index-lookup g 'ix-employee 'age 30))))))

;;; --- reopen (on-disk sidecar) -----------------------------------------------

(test reopen-restores-index
  "The on-disk index reopens from its sidecar (no rebuild needed) and still answers."
  (with-temp-directory (dir)
    (let ((g (make-graph *ix-graph-name* (namestring dir) :buffer-pool-size 1000)))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction ()
               (make-ix-person :name "a" :age 30)
               (make-ix-person :name "b" :age 30)))
        (close-graph g)))
    (let ((g (open-graph *ix-graph-name* (namestring dir) :buffer-pool-size 1000)))
      (unwind-protect
           (is (equal '("a" "b") (ix-names (index-lookup g 'ix-person 'age 30))))
        (ignore-errors (close-graph g))
        (collect-garbage)))))

(test reopen-resolves-composite-canonicalizer-not-shared-first-slot
  "A multi-slot DEF-INDEX whose first slot ALSO carries its own independent
:index declaration must resolve ITS OWN canonicalizer on reopen, not the
unrelated single-slot one that merely shares a name (#107).  IX-DUAL.A is
:index STRING-UPCASE; (A B) is STRING-DOWNCASE'd -- deliberately conflicting
transforms.  Before the fix, %OWNER-SLOT-CANONICALIZER's arity-blind FIND
matched A's declaration first and returned STRING-UPCASE for the composite
too, so a reopened lookup -- built by upcasing the query instead of
downcasing it -- would never match the entry the ORIGINAL write-time
(correct) canonicalizer stored downcased."
  (with-temp-directory (dir)
    (let ((g (make-graph *ix-graph-name* (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction () (make-ix-dual :a "MixedCase" :b "y")))
        (close-graph g)))
    (let ((g (open-graph *ix-graph-name* (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (is (= 1 (length (index-lookup g 'ix-dual '(a b)
                                          (list "MixedCase" "y")))))
        (ignore-errors (close-graph g))
        (collect-garbage)))))

(test reopen-resolves-positional-canonicalizer-per-position
  "A multi-slot DEF-INDEX with a POSITIONAL :canonicalize survives a
close/reopen cycle, applying each entry to its own component -- not
signalling on open, and not collapsing to component-0-only (#107, Task 6).
IX-CLAIM's (NS KEY) index is (string-downcase nil): NS downcased, KEY left
alone.  Before the %OWNER-SLOT-CANONICALIZER fix, this reopen path handed
the positional list straight to the SINGULAR resolver, which has no branch
for a list spec and signals \"Invalid :INDEX spec\" -- the graph could not
even finish opening."
  (with-temp-directory (dir)
    (let ((g (make-graph *ix-graph-name* (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction ()
               (make-ix-claim :ns "OPS" :key "E1" :rel "at")))
        (close-graph g)))
    (let ((g (open-graph *ix-graph-name* (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (progn
             ;; component 0 (NS) was canonicalized -> a lowercase query matches.
             (is (= 1 (length (index-lookup g 'ix-claim '(ns key)
                                            (list "ops" "E1")))))
             ;; component 1 (KEY) was NOT canonicalized -> case must match.
             (is (= 0 (length (index-lookup g 'ix-claim '(ns key)
                                            (list "ops" "e1"))))))
        (ignore-errors (close-graph g))
        (collect-garbage)))))

(test legacy-single-slot-sidecar-restores
  "A sidecar record carrying a bare symbol (written before #107) must
restore as a 1-list, with no rebuild."
  (is (equal '(name)
             (graph-db::%normalize-slots 'name)))
  (is (equal '(ns key)
             (graph-db::%normalize-slots '(ns key)))))

(test legacy-sidecar-record-reopens-without-rebuild
  "The pre-Task-3 sidecar format stored a bare symbol in the slot position
(see fb83bf4^:index.lisp's SAVE-SECONDARY-INDEX-ROOTS); Task 3 changed the
write side to a list, but nothing exercised a sidecar written by the OLD
code.  DESTRUCTURING-BIND against that shape with no normalisation would
either error outright or, if masked by a broad handler, silently fall back
to REBUILD-SECONDARY-INDEXES -- which would look identical from the query
answer alone.  This constructs a real sidecar file with a legacy bare-symbol
record, then proves via the same fdefinition-shadow technique as
REOPEN-RESTORES-DURABLE-INDEX-AND-ENFORCES (unique-constraint-tests.lisp)
that reopen restores the persisted skip-list and never calls
REBUILD-SECONDARY-INDEXES (#107)."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (let ((g (make-graph *ix-graph-name* path :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* g))
               (with-transaction ()
                 (make-ix-person :name "a" :age 30)
                 (make-ix-person :name "b" :age 30)))
          (close-graph g)))
      (let ((file (graph-db::secondary-index-root-file path)))
        (is-true (probe-file file)
                  "close-graph saved the secondary-index sidecar")
        ;; Downgrade every single-slot record's slot field from a 1-list back
        ;; to the bare symbol pre-Task-3 code wrote -- multi-slot lists did
        ;; not exist yet, so a genuine legacy file has only this shape.
        (let ((records (cl-store:restore file)))
          (graph-db::%atomic-cl-store
           (mapcar (lambda (r)
                     (destructuring-bind (owner slot-names address
                                          &optional (backend :skip-list)) r
                       (if (= 1 (length slot-names))
                           (list owner (first slot-names) address backend)
                           r)))
                   records)
           file)))
      (let ((rebuilt nil)
            (orig (fdefinition 'graph-db::rebuild-secondary-indexes)))
        (unwind-protect
             (progn
               (setf (fdefinition 'graph-db::rebuild-secondary-indexes)
                     (lambda (gr) (setf rebuilt t) (funcall orig gr)))
               (let ((g2 (open-graph *ix-graph-name* path
                                     :buffer-pool-size 1000)))
                 (unwind-protect
                      (progn
                        (is (null rebuilt)
                            "reopen restored the legacy sidecar, no scan")
                        (is (equal '("a")
                                   (ix-names (index-lookup g2 'ix-person
                                                            'name "a"))))
                        (is (equal '("a" "b")
                                   (ix-names (index-lookup g2 'ix-person
                                                            'age 30)))))
                   (ignore-errors (close-graph g2))
                   (collect-garbage))))
          (setf (fdefinition 'graph-db::rebuild-secondary-indexes) orig))))))

(test secondary-sidecar-torn-write-falls-back-to-rebuild
  "GH #63: a truncated secondary-index sidecar must not prevent the graph from
opening.  Before the fix, CL-STORE:RESTORE's error propagated straight out of
OPEN-GRAPH (via RESTORE-SECONDARY-INDEX-ROOTS) and the open itself failed; now
it falls back to REBUILD-SECONDARY-INDEXES, exactly as the spatial sidecar
already does."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (let ((g (make-graph *ix-graph-name* path :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* g))
               (with-transaction ()
                 (make-ix-person :name "a" :age 30)
                 (make-ix-person :name "b" :age 30)))
          (close-graph g)))
      ;; Truncate the sidecar mid-record, as an interrupted write would.
      (let* ((file (graph-db::secondary-index-root-file path))
             (bytes (with-open-file (in file :element-type '(unsigned-byte 8))
                      (let ((b (make-array (file-length in)
                                           :element-type '(unsigned-byte 8))))
                        (read-sequence b in)
                        b))))
        (with-open-file (out file :direction :output :element-type '(unsigned-byte 8)
                                  :if-exists :supersede)
          (write-sequence bytes out :end (floor (length bytes) 2))))
      (handler-bind ((warning #'muffle-warning))    ; the torn-sidecar warning
        (let ((g (open-graph *ix-graph-name* path :buffer-pool-size 1000)))
          (unwind-protect
               (is (equal '("a" "b") (ix-names (index-lookup g 'ix-person 'age 30)))
                   "the index was rebuilt from the still-intact nodes")
            (ignore-errors (close-graph g))
            (collect-garbage)))))))

(test secondary-sidecar-unknown-record-shape-falls-back-to-rebuild
  "GH #107 (whole-branch review): the sidecar's record shape changed on this
branch (the slot field became a list), so a record shape THIS build does not
know must degrade to rebuild exactly as a torn write does.  The HANDLER-CASE
covered only CL-STORE:RESTORE, leaving the per-record DESTRUCTURING-BIND to
fail OPEN-GRAPH outright on a sidecar that deserialized perfectly well."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (let ((g (make-graph *ix-graph-name* path :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* g))
               (with-transaction ()
                 (make-ix-person :name "a" :age 30)
                 (make-ix-person :name "b" :age 30)))
          (close-graph g)))
      ;; A record from no era at all: too few fields for any DESTRUCTURING-BIND
      ;; this file has ever had.  First in the list, so it is hit before any
      ;; real record is consumed.
      (let ((file (graph-db::secondary-index-root-file path)))
        (graph-db::%atomic-cl-store (cons '(:from-the-future)
                                          (cl-store:restore file))
                                    file))
      (handler-bind ((warning #'muffle-warning))    ; the bad-sidecar warning
        (let ((g (open-graph *ix-graph-name* path :buffer-pool-size 1000)))
          (unwind-protect
               (is (equal '("a" "b")
                          (ix-names (index-lookup g 'ix-person 'age 30)))
                   "open survived and rebuilt from the still-intact nodes")
            (ignore-errors (close-graph g))
            (collect-garbage)))))))

;;; --- dual backend -----------------------------------------------------------

(test bplus-backend-equality-and-range
  "The index works identically on the B+ tree backend."
  (with-ix-graph (g :backend :bplus-tree)
    (with-transaction ()
      (dolist (a '(10 20 20 30))
        (make-ix-person :name (format nil "n~D" a) :age a)))
    (is (= 2 (length (index-lookup g 'ix-person 'age 20))))
    (is (equal '(10 20 20)
               (mapcar #'ix-age (index-range g 'ix-person 'age :end 20))))))

;;; --- wrong-graph discipline -------------------------------------------------

(test index-resolves-in-passed-graph
  "index-lookup / index-range resolve ids in the GRAPH argument, not the ambient
*graph* (the wrong-graph audit discipline)."
  (with-ix-graph (b)
    (with-transaction ()
      (make-ix-person :name "a" :age 30)
      (make-ix-person :name "b" :age 30))
    (with-temp-directory (dir-a)
      (let ((a (make-graph :ix-decoy (namestring dir-a) :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* a))            ; ambient graph is the WRONG one
               (is (equal '("a" "b") (ix-names (index-lookup b 'ix-person 'age 30))))
               (is (= 2 (length (index-range b 'ix-person 'age :start 30 :end 30)))))
          (ignore-errors (close-graph a :snapshot-p nil))
          (collect-garbage))))))

;;; --- memory backend ---------------------------------------------------------

;;; --- arity-aware skip-list construction (GH #107) ---------------------------

;; Runs on the memory-graph mem-skip-list, not WITH-IX-GRAPH's on-disk
;; :skip-list.  MEM-SKIP-LIST stores keys as plain Lisp objects with no
;; serialization step, so it proves the head/tail-arity property with no
;; codec involved at all.  The on-disk equivalent -- which DOES need a codec
;; that can serialize a 4-element key, the gap Task 4 found and Task 4b
;; closed -- is ON-DISK-ARITY-3-INDEX-CONSTRUCTS-AND-ROUND-TRIPS, below.
(test secondary-skip-list-head-tail-match-arity
  "Head/tail sentinel keys must have arity+1 elements, or a multi-slot index's
bounds sort wrongly against real keys (#107).  Neither skip-list backend has a
%SL-HEAD-KEY / %SL-TAIL-KEY reader: head/tail are SKIP-NODEs, keyed via
%SN-KEY -- MEM-SKIP-LIST-HEAD / MEM-SKIP-LIST-TAIL on the in-RAM backend used
here."
  (with-ix-memory-graph (g)
    (let* ((sl (graph-db::make-secondary-skip-list g 3))
           (head (graph-db::mem-skip-list-head sl))
           (tail (graph-db::mem-skip-list-tail sl)))
      (is (= 4 (length (graph-db::%sn-key head))))
      (is (= 4 (length (graph-db::%sn-key tail)))))))

;;; --- index key codec (GH #107) ------------------------------------------

;; VIEW-KEY-SERIALIZE (views.lisp) does (concatenate 'vector (second key)
;; payload) -- it assumes SECOND is the node id, true only at arity 1.  At
;; arity > 1 SECOND is a value component, not the id, and the CONCATENATE
;; signals a TYPE-ERROR: an on-disk multi-slot index could not be
;; constructed at all (Task 4 could only exercise the in-RAM MEM-SKIP-LIST,
;; above).  %INDEX-KEY-SERIALIZE / %INDEX-KEY-DESERIALIZE (index.lisp) are
;; the index's own codec -- VIEW-KEY-SERIALIZE / VIEW-KEY-DESERIALIZE stay
;; untouched (they are shared with views and :UNIQUE).
;;
;; NOTE ON THE COMPARATOR: EQUAL, not EQUALP, would be the natural choice for
;; comparing two deserialized keys, but EQUAL on a general (non-string,
;; non-bit-vector) array is EQ, not elementwise -- it would report the id
;; byte-array mismatched even when its 16 bytes match, since deserialize
;; always allocates a fresh array.  EQUALP compares array elements, which is
;; what "the same key came back" actually means here.
(test index-key-codec-round-trips-and-matches-at-arity-1
  "Arity 1 must be byte-identical to the view codec (no rebuild), and every
arity must round-trip -- including a single component that is itself a list."
  (let ((id (uuid:uuid-to-byte-array (uuid:make-v4-uuid))))
    ;; requirement 1: byte-identical at arity 1
    (is (equalp (graph-db::view-key-serialize (list "alice" id))
                (graph-db::%index-key-serialize (list "alice" id))))
    (is (equalp (graph-db::view-key-serialize (list 42 id))
                (graph-db::%index-key-serialize (list 42 id))))
    ;; requirement 2: round-trip at several arities
    (dolist (key (list (list "alice" id)
                       (list '("a" "b") id)   ; list-valued single component
                       (list "ops" "e1" id)
                       (list "ops" "e1" "at" id)))
      (is (equalp key (graph-db::%index-key-deserialize
                       (graph-db::%index-key-serialize key)))))))

;; The assertion Task 4 could not make: an on-disk arity-3 index that
;; actually constructs (VIEW-KEY-SERIALIZE would TYPE-ERROR on the first
;; write -- the 4-element head/tail key alone) and round-trips a lookup
;; through real mmap-backed serialize/deserialize, not MEM-SKIP-LIST's plain
;; Lisp objects.
(test on-disk-arity-3-index-constructs-and-round-trips
  "An on-disk (:skip-list) secondary index of arity 3 constructs, and a
range-cursor lookup by its full (v1 v2 v3) prefix returns the id inserted
under it."
  (with-ix-graph (g)
    (let* ((sl (graph-db::make-secondary-skip-list g 3))
           (id (uuid:uuid-to-byte-array (uuid:make-v4-uuid))))
      (add-to-skip-list sl (list "ops" "e1" "at" id) nil)
      (let* ((cur (make-range-cursor
                   sl
                   (list "ops" "e1" "at" graph-db::+null-key+)
                   (list "ops" "e1" "at" graph-db::+max-key+)))
             (node (cursor-next cur :eoc)))
        (is (not (eql node :eoc)))
        (is (equalp id (fourth (graph-db::%sn-key node))))
        (is (eql :eoc (cursor-next cur :eoc)))))))

(test memory-backend-equality-and-range
  "The index works on a memory-graph (mem-skip-list backing), :index t and def-index."
  (with-ix-memory-graph (g)
    (with-transaction ()
      (make-ix-person :name "a" :age 30 :note "Hi")
      (make-ix-person :name "b" :age 30)
      (make-ix-person :name "c" :age 40))
    (is (equal '("a" "b") (ix-names (index-lookup g 'ix-person 'age 30))))
    (is (equal '(30 30 40) (mapcar #'ix-age (index-range g 'ix-person 'age))))
    (is (equal '("a") (ix-names (index-lookup g 'ix-person 'note "HI"))))))

(test memory-backend-reopen-rebuilds
  "A memory-graph rebuilds its indexes on reopen from the restored nodes."
  (with-temp-directory (dir)
    (let ((g (graph-db::make-memory-graph *ix-graph-name* (namestring dir))))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction ()
               (make-ix-person :name "a" :age 30 :note "Hi")
               (make-ix-person :name "b" :age 30)))
        (close-graph g)))            ; checkpoint image + journal
    (let ((g (graph-db::open-memory-graph *ix-graph-name* (namestring dir))))
      (unwind-protect
           (progn
             (is (equal '("a" "b") (ix-names (index-lookup g 'ix-person 'age 30))))
             (is (equal '("a") (ix-names (index-lookup g 'ix-person 'note "HI")))))
        (ignore-errors (close-graph g))
        (collect-garbage)))))

(test a-withdrawn-index-s-pages-are-reclaimed-at-open
  "GH #147: the open that drops a withdrawn declaration's sidecar record
also frees the structure it built -- observed through the DELETE-VIEW-INDEX
seam -- and a re-shaped record takes the same path."
  (with-temp-directory (dir)
    ;; A dedicated class with NO :index slot options: the declared-p
    ;; predicate's class arm is graph-agnostic by design, so a shared
    ;; class would keep the record alive past the undef.
    (def-vertex ix-reclaim-item ()
      ((tag :type string))
      :ix-reclaim-graph)
    (let ((g (make-graph :ix-reclaim-graph (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (let ((*graph* g))
             (graph-db:def-index ix-reclaim-item tag :ix-reclaim-graph
                                 :name reclaim-probe)
             (with-transaction ()
               (make-ix-reclaim-item :tag "a" :graph g)))
        (close-graph g :snapshot-p nil)))
    (graph-db::undef-index ix-reclaim-item :ix-reclaim-graph
                           :name reclaim-probe)
    (let ((freed 0)
          (orig (fdefinition 'graph-db::delete-view-index)))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::delete-view-index)
                   (lambda (idx) (incf freed) (funcall orig idx)))
             (let ((g (open-graph :ix-reclaim-graph (namestring dir)
                                  :buffer-pool-size 1000)))
               (close-graph g :snapshot-p nil)))
        (setf (fdefinition 'graph-db::delete-view-index) orig))
      (is (plusp freed)
          "the dropped record's pages were stranded, not reclaimed"))))

;;; ---------------------------------------------------------------------------
;;; GH #520: a root sidecar names only what is live
;;; ---------------------------------------------------------------------------

;; No :index slot options: the declared-p predicate's class arm would
;; keep a record alive past the undef (see the #147 test above).
(def-vertex ix-kept-item () ((tag :type string)) :ix-twice-graph)
(def-vertex ix-gone-item () ((tag :type string)) :ix-twice-graph)

(defun %ix-root-owners (file)
  "The owners the root sidecar FILE names, as it is on disk now."
  (mapcar #'first (cl-store:restore file)))

(defun %ix-twice-declare ()
  (graph-db:ensure-index 'ix-kept-item 'tag :ix-twice-graph
                         :name 'twice-kept)
  (graph-db:ensure-index 'ix-gone-item 'tag :ix-twice-graph
                         :name 'twice-gone))

(defun %ix-twice-undeclare ()
  "Silent cleanup: UNDEF-INDEX warns when nothing matches (#152)."
  (graph-db:unregister-index-spec 'ix-kept-item :ix-twice-graph
                                  :name 'twice-kept)
  (graph-db:unregister-index-spec 'ix-gone-item :ix-twice-graph
                                  :name 'twice-gone))

(defun %ix-twice-fill (g maker prefix count)
  "COUNT nodes made by MAKER in G, tagged PREFIX and four digits."
  (let ((*graph* g))
    (with-transaction ()
      (dotimes (i count)
        (funcall maker :tag (format nil "~A~4,'0D" prefix i) :graph g)))))

(defun %ix-twice-store (path)
  "A closed store at PATH, both indexes declared: 200 nodes under the
one to be withdrawn, 5 under the one kept."
  (%ix-twice-declare)
  (let ((g (make-graph :ix-twice-graph path :buffer-pool-size 1000)))
    (unwind-protect
         (progn (%ix-twice-fill g #'make-ix-gone-item "g" 200)
                (%ix-twice-fill g #'make-ix-kept-item "a" 5))
      (close-graph g :snapshot-p nil))))

(defun %ix-twice-missing (g prefix count)
  "The tags of PREFIX the kept index does not answer with one node."
  (loop for i below count
        for tag = (format nil "~A~4,'0D" prefix i)
        unless (= 1 (length (index-lookup g 'ix-kept-item 'tag tag)))
          collect tag))

(test a-reclaimed-record-leaves-the-sidecar-before-its-pages-go
  "GH #520: the open that reclaims a withdrawn index rewrites the
sidecar without its record before it frees a page.  The file is read
through the DELETE-VIEW-INDEX seam, at the moment of the free."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (file (graph-db::secondary-index-root-file path))
           (at-free '())
           (orig (fdefinition 'graph-db::delete-view-index)))
      (unwind-protect
           (progn
             (%ix-twice-store path)
             (is (member 'ix-gone-item (%ix-root-owners file))
                 "control: the clean close recorded it")
             (graph-db:unregister-index-spec 'ix-gone-item :ix-twice-graph
                                             :name 'twice-gone)
             (setf (fdefinition 'graph-db::delete-view-index)
                   (lambda (idx)
                     (push (%ix-root-owners file) at-free)
                     (funcall orig idx)))
             (let ((g (open-graph :ix-twice-graph path
                                  :buffer-pool-size 1000)))
               (close-graph g :snapshot-p nil))
             (is (= 1 (length at-free)) "control: one index was freed")
             (is (not (member 'ix-gone-item (first at-free)))
                 "the file still named the index while it was freed")
             (is (member 'ix-kept-item (first at-free))
                 "the kept index's record went with it"))
        (setf (fdefinition 'graph-db::delete-view-index) orig)
        (%ix-twice-undeclare)
        (collect-garbage)))))

(def-vertex ix-late-item () ((tag :type string)) :ix-twice-graph)

(defun %ix-freed-addresses (thunk)
  "The root addresses of the indexes THUNK frees, through the
DELETE-VIEW-INDEX seam."
  (let ((freed '())
        (orig (fdefinition 'graph-db::delete-view-index)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::delete-view-index)
                 (lambda (idx)
                   (push (graph-db::view-index-address idx) freed)
                   (funcall orig idx)))
           (funcall thunk))
      (setf (fdefinition 'graph-db::delete-view-index) orig))
    (reverse freed)))

(defun %ix-root-address (file owner)
  "The address the root sidecar FILE gives OWNER's index."
  (third (find owner (cl-store:restore file) :key #'first)))

(test the-open-after-an-unclean-close-frees-the-index-that-was-live
  "GH #520: an open reclaims a withdrawn index, the index is declared
and built again, as a run-time declaration is at every start, and the
process dies -- here the root file is put back as it was then.  The
next open frees the index that was live, and not the address the first
open freed: another index's head is there by then."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (file (graph-db::secondary-index-root-file path))
           (first-address nil) (live-address nil) (at-crash nil))
      (flet ((withdraw ()
               (graph-db:unregister-index-spec
                'ix-gone-item :ix-twice-graph :name 'twice-gone)))
        (unwind-protect
             (progn
               (%ix-twice-store path)
               (setf first-address (%ix-root-address file 'ix-gone-item))
               (withdraw)
               (let (g)
                 (is (equal (list first-address)
                            (%ix-freed-addresses
                             (lambda ()
                               (setf g (open-graph
                                        :ix-twice-graph path
                                        :buffer-pool-size 1000)))))
                     "control: the first open reclaimed it")
                 (unwind-protect
                      (progn
                        ;; Another index takes the freed head first.
                        (graph-db:ensure-index 'ix-late-item 'tag
                                               :ix-twice-graph
                                               :name 'twice-late)
                        (%ix-twice-declare)
                        (setf live-address
                              (graph-db::view-index-address
                               (graph-db::slot-index-skip-list
                                (gethash '(ix-gone-item tag)
                                         (graph-db::secondary-indexes
                                          g))))
                              at-crash
                              (alexandria:read-file-into-byte-vector
                               file)))
                   (close-graph g :snapshot-p nil)))
               (is (/= first-address live-address)
                   "control: the index was built again elsewhere")
               (alexandria:write-byte-vector-into-file
                at-crash file :if-exists :supersede)
               (withdraw)
               (let (g)
                 (unwind-protect
                      (progn
                        (is (equal (list live-address)
                                   (%ix-freed-addresses
                                    (lambda ()
                                      (setf g (open-graph
                                               :ix-twice-graph path
                                               :buffer-pool-size
                                               1000)))))
                            "it did not free the index that was live")
                        (%ix-twice-fill g #'make-ix-kept-item "m" 300)
                        (is (null (%ix-twice-missing g "a" 5)))
                        (is (null (%ix-twice-missing g "m" 300))))
                   (when g (close-graph g :snapshot-p nil)))))
          (%ix-twice-undeclare)
          (graph-db:unregister-index-spec 'ix-late-item :ix-twice-graph
                                          :name 'twice-late)
          (collect-garbage))))))

(test an-index-built-after-open-is-in-the-sidecar-at-once
  "GH #520: ENSURE-INDEX on an open graph records the index's root when
it is built, not at the close: after an unclean close its root is
known, and it is neither lost nor built again beside itself."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (file (graph-db::secondary-index-root-file path))
           (g (make-graph :ix-twice-graph path :buffer-pool-size 1000)))
      (unwind-protect
           (progn
             (%ix-twice-fill g #'make-ix-kept-item "a" 5)
             (%ix-twice-declare)
             (is-true (probe-file file) "no root file before the close")
             (when (probe-file file)
               (let ((owners (%ix-root-owners file)))
                 (is (member 'ix-kept-item owners))
                 (is (member 'ix-gone-item owners)))))
        (close-graph g :snapshot-p nil)
        (%ix-twice-undeclare)
        (collect-garbage)))))

(defun %ix-twice-unique-undeclare ()
  (graph-db:unregister-unique-tuple-spec 'ix-gone-item :ix-twice-graph
                                         :name 'twice-gone-u))

(test a-reclaimed-unique-record-leaves-the-sidecar-before-its-pages-go
  "GH #520, the unique sidecar: as the secondary one."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (file (graph-db::unique-index-root-file path))
           (at-free '())
           (orig (fdefinition 'graph-db::delete-view-index)))
      (unwind-protect
           (progn
             (let ((g (make-graph :ix-twice-graph path
                                  :buffer-pool-size 1000)))
               (unwind-protect
                    (progn
                      (graph-db:ensure-unique 'ix-gone-item '(tag)
                                              :ix-twice-graph
                                              :name 'twice-gone-u)
                      (is-true (probe-file file)
                               "built after open: no root file yet")
                      (when (probe-file file)
                        (is (member 'ix-gone-item (%ix-root-owners file))
                            "built after open, and not in the file"))
                      (%ix-twice-fill g #'make-ix-gone-item "g" 20))
                 (close-graph g :snapshot-p nil)))
             (is (member 'ix-gone-item (%ix-root-owners file))
                 "control: the clean close recorded it")
             (%ix-twice-unique-undeclare)
             (setf (fdefinition 'graph-db::delete-view-index)
                   (lambda (idx)
                     (push (%ix-root-owners file) at-free)
                     (funcall orig idx)))
             (let ((g (open-graph :ix-twice-graph path
                                  :buffer-pool-size 1000)))
               (close-graph g :snapshot-p nil))
             (is (= 1 (length at-free)) "control: one index was freed")
             (is (not (member 'ix-gone-item (first at-free)))
                 "the file still named the index while it was freed"))
        (setf (fdefinition 'graph-db::delete-view-index) orig)
        (%ix-twice-unique-undeclare)
        (collect-garbage)))))

(test an-open-that-rebuilds-for-want-of-a-root-file-writes-one
  "GH #520: with no root file an open rebuilds the indexes by scan, and
writes the file then.  Left to the close, an unclean close finds none
again, and the next open builds a second copy beside the first."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (ordered (graph-db::secondary-index-root-file path))
           (unique (graph-db::unique-index-root-file path)))
      (unwind-protect
           (progn
             (%ix-twice-declare)
             (graph-db:ensure-unique 'ix-gone-item '(tag) :ix-twice-graph
                                     :name 'twice-gone-u)
             (let ((g (make-graph :ix-twice-graph path
                                  :buffer-pool-size 1000)))
               (unwind-protect
                    (progn
                      (%ix-twice-fill g #'make-ix-gone-item "g" 20)
                      (%ix-twice-fill g #'make-ix-kept-item "a" 5))
                 (close-graph g :snapshot-p nil)))
             (delete-file ordered)
             (delete-file unique)
             (let ((g (open-graph :ix-twice-graph path
                                  :buffer-pool-size 1000)))
               (unwind-protect
                    (progn
                      (is-true (probe-file ordered))
                      (is-true (probe-file unique))
                      (when (probe-file ordered)
                        (is (member 'ix-kept-item
                                    (%ix-root-owners ordered))))
                      (when (probe-file unique)
                        (is (member 'ix-gone-item
                                    (%ix-root-owners unique)))))
                 (close-graph g :snapshot-p nil))))
        (%ix-twice-undeclare)
        (%ix-twice-unique-undeclare)
        (collect-garbage)))))

(defun %ix-leave-one-transaction-to-replay (g)
  "Rename G's one kept .committed file to .txn, for the next open to
replay (the shape of %OH-LEAKY-STORE).  Call it after the close."
  (let ((files (directory
                (merge-pathnames
                 "*.committed"
                 (graph-db::persistent-transaction-directory g)))))
    (assert (= 1 (length files)))
    (rename-file (first files)
                 (make-pathname :type "txn" :defaults (first files)))))

(test a-replayed-write-is-in-the-index-the-root-file-names
  "GH #520: a transaction that was in the log and not yet in the index
when the process died is replayed into the index the root file names.
The entry is taken out by hand to stand for the crash."
  (with-temp-directory (dir)
    (let* ((path (namestring dir)) (g nil))
      (unwind-protect
           (progn
             (%ix-twice-declare)
             (setf g (make-graph :ix-twice-graph path
                                 :buffer-pool-size 1000))
             (%ix-twice-fill g #'make-ix-kept-item "a" 5)
             (let* ((graph-db::*delete-committed-transaction-files* nil)
                    (*graph* g)
                    (node (with-transaction ()
                            (make-ix-kept-item :tag "late" :graph g)))
                    (six (gethash '(ix-kept-item tag)
                                  (graph-db::secondary-indexes g))))
               (graph-db::ix-remove
                six (graph-db::%index-tuple-key six node) (id node))
               (is (null (index-lookup g 'ix-kept-item 'tag "late"))
                   "control: the entry is out of the index"))
             (close-graph g :snapshot-p nil)
             (%ix-leave-one-transaction-to-replay g)
             (setf g (open-graph :ix-twice-graph path
                                 :buffer-pool-size 1000))
             (is (= 1 (length (index-lookup g 'ix-kept-item 'tag "late")))
                 "the replayed write is not in the index")
             (is (null (%ix-twice-missing g "a" 5))))
        (when g (ignore-errors (close-graph g :snapshot-p nil)))
        (%ix-twice-undeclare)
        (collect-garbage)))))

(def-vertex ix-lazy-item ()
  ((tag :type string :index t))
  :ix-twice-graph)

(def-vertex ix-lazy-unique ()
  ((tag :type string :unique t))
  :ix-twice-graph)

(test an-index-a-first-write-creates-is-in-the-sidecar-at-once
  "GH #520: a slot's :INDEX and :UNIQUE indexes are created by the
first write of the class, on the commit path.  The root files name
them then: named only at the close, they are missing from the file an
unclean close leaves, and the next open starts them empty."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (ordered (graph-db::secondary-index-root-file path))
           (unique (graph-db::unique-index-root-file path))
           (g (make-graph :ix-twice-graph path :buffer-pool-size 1000)))
      (unwind-protect
           (progn
             (%ix-twice-fill g #'make-ix-lazy-item "l" 3)
             (%ix-twice-fill g #'make-ix-lazy-unique "u" 3)
             (is-true (probe-file ordered))
             (is-true (probe-file unique))
             (when (probe-file ordered)
               (is (member 'ix-lazy-item (%ix-root-owners ordered))))
             (when (probe-file unique)
               (is (member 'ix-lazy-unique (%ix-root-owners unique)))))
        (close-graph g :snapshot-p nil)
        (collect-garbage)))))

(test a-first-write-s-index-survives-an-unclean-close
  "GH #520: a root file exists, a first write then creates another
index, more writes follow, and the process dies -- the file is put
back as it was then.  The next open answers for every write."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (file (graph-db::secondary-index-root-file path))
           (at-crash nil) (g nil))
      (flet ((missing (count)
               (loop for i below count
                     for tag = (format nil "l~4,'0D" i)
                     unless (= 1 (length (index-lookup g 'ix-lazy-item
                                                       'tag tag)))
                       collect tag)))
        (unwind-protect
             (progn
               (%ix-twice-declare)
               (setf g (make-graph :ix-twice-graph path
                                   :buffer-pool-size 1000))
               (%ix-twice-fill g #'make-ix-kept-item "a" 5)
               (%ix-twice-fill g #'make-ix-lazy-item "l" 40)
               (setf at-crash (alexandria:read-file-into-byte-vector file))
               (close-graph g :snapshot-p nil)
               (alexandria:write-byte-vector-into-file
                at-crash file :if-exists :supersede)
               (setf g (open-graph :ix-twice-graph path
                                   :buffer-pool-size 1000))
               (is (null (missing 40))))
          (when g (ignore-errors (close-graph g :snapshot-p nil)))
          (%ix-twice-undeclare)
          (collect-garbage))))))

(test a-replayed-write-keeps-its-unique-key
  "GH #520, the unique index: a transaction replayed from the log
claims its key in the index the root file names, so a second node of
that key is still refused.  The key is released by hand to stand for
the crash."
  (with-temp-directory (dir)
    (let* ((path (namestring dir)) (g nil))
      (unwind-protect
           (progn
             (setf g (make-graph :ix-twice-graph path
                                 :buffer-pool-size 1000))
             (%ix-twice-fill g #'make-ix-lazy-unique "u" 3)
             (let* ((graph-db::*delete-committed-transaction-files* nil)
                    (*graph* g)
                    (node (with-transaction ()
                            (make-ix-lazy-unique :tag "late" :graph g))))
               (graph-db::%uix-release node g)
               (is (null (graph-db:unique-lookup g 'ix-lazy-unique 'tag
                                                 "late"))
                   "control: the key is released"))
             (close-graph g :snapshot-p nil)
             (%ix-leave-one-transaction-to-replay g)
             (setf g (open-graph :ix-twice-graph path
                                 :buffer-pool-size 1000))
             (signals unique-constraint-violation
               (let ((*graph* g))
                 (with-transaction ()
                   (make-ix-lazy-unique :tag "late" :graph g))))
             (is-true (graph-db:unique-lookup g 'ix-lazy-unique 'tag
                                              "u0000")
                      "the keys claimed before it are gone"))
        (when g (ignore-errors (close-graph g :snapshot-p nil)))
        (collect-garbage)))))

;;; ---------------------------------------------------------------------------
;;; GH #350: distinct-prefix walk and counts (spec 2026-09-07 §2)
;;; ---------------------------------------------------------------------------

(defvar *ix-seeks* nil
  "Seek counter for %COUNT-SEEKS; NIL when not counting.")

(defun %count-seeks (thunk)
  "Run THUNK counting MAKE-RANGE-CURSOR calls -- the one seek each hop
of the prefix walk makes -- through an :AROUND method removed afterwards.
Returns the count.  Callers prove the probe live with a control."
  (let* ((gf #'make-range-cursor)
         (method (eval '(defmethod make-range-cursor :around
                            ((index t) start end &key &allow-other-keys)
                          (declare (ignore start end))
                          (when *ix-seeks* (incf *ix-seeks*))
                          (call-next-method)))))
    (unwind-protect
         (let ((*ix-seeks* 0))
           (funcall thunk)
           *ix-seeks*)
      (remove-method gf method))))

(defun %ix-prefix-walk-assertions (g)
  "The prefix-walk assertions of spec §2 over G, whichever backend: each
distinct leading prefix once, in index order, at arity 1 and 2; :START
begins at the first prefix at or after it.  The hop depends on
range-cursor start inclusivity, one implementation per backend
(GH #359)."
  (with-transaction ()
    (dolist (row '(("ops" "e1" "at") ("ops" "e1" "by") ("ops" "e2" "at")
                   ("hr" "p1" "at") ("hr" "p1" "at") ("zz" "q" "at")))
      (make-ix-claim :ns (first row) :key (second row)
                     :rel (third row))))
  (flet ((walk (arity &optional start)
           (let ((out '()))
             (map-index-prefixes (lambda (p) (push p out)) g 'ix-claim
                                 '(ns key rel) :arity arity :start start)
             (nreverse out))))
    (is (equal '(("hr") ("ops") ("zz")) (walk 1)))
    (is (equal '(("hr" "p1") ("ops" "e1") ("ops" "e2") ("zz" "q"))
               (walk 2))
        "two claims share (hr p1): one prefix")
    (is (equal '(("hr" "p1" "at") ("ops" "e1" "at") ("ops" "e1" "by")
                 ("ops" "e2" "at") ("zz" "q" "at"))
               (walk 3))
        "full arity: the +max-key+ hop collapses duplicate tuples")
    (is (equal '(("ops") ("zz")) (walk 1 '("ops"))) ":start inclusive")
    (is (equal '(("ops" "e1") ("ops" "e2") ("zz" "q"))
               (walk 2 '("ops")))
        "a :start shorter than the arity starts at its first prefix")
    (is (null (walk 1 '("zzz"))) "past the last prefix: nothing")
    (signals query-precondition-error (walk 4))
    (signals query-precondition-error (walk 1 '("a" "b")))))

(test map-index-prefixes-reports-each-distinct-prefix-once-in-order
  "Spec §2 on the heap skip-list backend."
  (with-ix-graph (g) (%ix-prefix-walk-assertions g)))

(test map-index-prefixes-walks-the-bplus-tree-backend
  "GH #359: the same walk on the B+ tree backend, whose range cursor is
its own implementation (%BPT-LEAF-AT)."
  (with-ix-graph (g :backend :bplus-tree) (%ix-prefix-walk-assertions g)))

(test map-index-prefixes-walks-a-memory-graph
  "GH #359: the same walk on a memory graph (mem-skip-list.lisp)."
  (with-ix-memory-graph (g) (%ix-prefix-walk-assertions g)))

(test map-index-prefixes-checks-arity-and-start-before-reading
  "GH #359: a bad :ARITY or an over-long :START on a declared index with
no entries signals the same QUERY-PRECONDITION-ERROR it signals once an
entry exists, instead of answering NIL; the arity comes from the slot
designator, not from the data."
  (with-ix-graph (g)
    (flet ((walk (arity &optional start)
             (map-index-prefixes #'identity g 'ix-claim '(ns key rel)
                                 :arity arity :start start)))
      (is (null (walk 1)) "declared, empty: no prefixes")
      (signals query-precondition-error (walk 4))
      (signals query-precondition-error (walk 0))
      (signals query-precondition-error (walk 1 '("a" "b")))
      (signals query-precondition-error
        (map-index-prefixes #'identity g 'ix-claim '(ns key rel)
                            :arity 2 :start '("a" "b" "c"))))))

(test map-index-prefixes-seeks-once-per-prefix
  "Spec §2.1: seek-and-skip -- K distinct prefixes cost K+1 seeks
whatever N is.  Control: one prefix INDEX-LOOKUP is one seek, so the
probe fires.  Ablation, recorded in the task report: a linear hop makes
the walk cost N+1 seeks and turns the second check red."
  (with-ix-graph (g)
    (with-transaction ()
      (dotimes (i 30)
        (make-ix-claim :ns (nth (mod i 3) '("a" "b" "c"))
                       :key (format nil "k~D" i) :rel "r")))
    (is (= 1 (%count-seeks
              (lambda ()
                (index-lookup g 'ix-claim '(ns key rel) '("a")
                              :prefix t))))
        "control: one range lookup is one seek")
    (is (= 4 (%count-seeks
              (lambda ()
                (map-index-prefixes #'identity g 'ix-claim
                                    '(ns key rel)))))
        "3 prefixes over 30 entries: 3 hops plus the terminating seek")))

(test map-index-prefixes-reports-a-null-component-as-nil
  "Spec §2.2: a stored null (+NULL-COMPONENT+) reads back as NIL and
sorts first; a NIL in :START maps the other way."
  (with-ix-graph (g)
    (with-transaction ()
      (make-ix-claim :ns "ops" :key nil :rel "at")
      (make-ix-claim :ns "ops" :key "e1" :rel "at"))
    (flet ((walk (&optional start)
             (let ((out '()))
               (map-index-prefixes (lambda (p) (push p out)) g 'ix-claim
                                   '(ns key rel) :arity 2 :start start)
               (nreverse out))))
      (is (equal '(("ops" nil) ("ops" "e1")) (walk)))
      (is (equal '(("ops" nil) ("ops" "e1")) (walk '("ops" nil)))))))

(test index-count-is-the-range-size
  "Spec §2: INDEX-COUNT counts entries under a full tuple or, with
:PREFIX T, under a prefix; 0 for an absent prefix and for a declared
index with no entries; a short tuple without :PREFIX signals as
INDEX-LOOKUP does."
  (with-ix-graph (g)
    (is (= 0 (index-count g 'ix-claim '(ns key rel) '("ops") :prefix t))
        "declared, empty")
    (with-transaction ()
      (make-ix-claim :ns "ops" :key "e1" :rel "at")
      (make-ix-claim :ns "ops" :key "e1" :rel "by")
      (make-ix-claim :ns "ops" :key "e2" :rel "at")
      (make-ix-claim :ns "hr" :key "p1" :rel "at"))
    (is (= 3 (index-count g 'ix-claim '(ns key rel) '("ops") :prefix t)))
    (is (= 2 (index-count g 'ix-claim '(ns key rel) '("ops" "e1")
                          :prefix t)))
    (is (= 1 (index-count g 'ix-claim '(ns key rel) '("ops" "e1" "at"))))
    (is (= 0 (index-count g 'ix-claim '(ns key rel) '("none")
                          :prefix t)))
    (signals query-precondition-error
      (index-count g 'ix-claim '(ns key rel) '("ops")))))

(test def-index-declared-on-an-open-graph-indexes-existing-instances
  "GH #350 spec §3: a DEF-INDEX evaluated while the graph is open builds
over the instances already stored -- the relation index's no-migration
contract."
  (with-ix-graph (g)
    (with-transaction () (make-ix-claim :ns "ops" :key "e1" :rel "late"))
    (def-index ix-claim (rel) :graph-db-index-test :name ix-late-rel)
    (unwind-protect
         (is (= 1 (length (index-lookup g 'ix-claim '(rel) "late"))))
      (undef-index ix-claim :graph-db-index-test :name ix-late-rel))))

;;; ENSURE-INDEX / ENSURE-UNIQUE: the runtime twins of DEF-INDEX and
;;; DEF-UNIQUE (GH #378), on a class of their own so the unique constraint
;;; cannot touch the duplicates other tests write on purpose.

(def-vertex ix-rt ()
  ((a :initarg :a :accessor ix-rt-a)
   (b :initarg :b :accessor ix-rt-b))
  :graph-db-index-test)

(test ensure-index-and-ensure-unique-are-the-runtime-twins
  "GH #378: a consumer replaying runtime types declares indexes and
uniqueness from data.  ENSURE-INDEX builds the index on an open graph
and is idempotent; ENSURE-UNIQUE enforces at commit under its :NAME."
  (with-ix-graph (g)
    (is-true (graph-db:ensure-index 'ix-rt '(a) *ix-graph-name*))
    (is-true (graph-db:ensure-index 'ix-rt '(a) *ix-graph-name*))
    (is-true (graph-db:ensure-unique 'ix-rt '(b) *ix-graph-name*
                                     :name 'ix-rt-b-unique))
    (with-transaction ()
      (make-ix-rt :a "x" :b 1)
      (make-ix-rt :a "y" :b 2))
    (is (= 1 (length (graph-db:index-lookup g 'ix-rt '(a) "x"))))
    (signals graph-db:unique-constraint-violation
      (with-transaction () (make-ix-rt :a "z" :b 1)))))

;;; ---------------------------------------------------------------------------
;;; GH #345: index membership is live, versions are not.
;;;
;;; %IX-RELEASE removes an entry when the delete (or the update's old value)
;;; is applied, not when the version it indexed is reaped.  A read snapshot
;;; opened before that write resolves the node at its own epoch, so an
;;; index-backed read used to answer the node under its NEW value with its
;;; OLD version's slot.  %INDEX-HIT-P now checks the resolved version still
;;; carries the key.  The other half -- the old value no longer finds the
;;; node at the snapshot, because its entry is gone -- is documented, and
;;; is MVCC phase C-1's versioned membership (#113).
;;; ---------------------------------------------------------------------------

(defun %ix-write-in-another-thread (graph thunk)
  "Run THUNK in a fresh thread with *GRAPH* bound to GRAPH, and wait: a
write that commits while the calling thread holds a read snapshot."
  (let ((err nil))
    (bt:join-thread
     (bt:make-thread (lambda ()
                       (let ((*graph* graph))
                         (handler-case (funcall thunk)
                           (error (e) (setq err e)))))
                     :name "ix-snapshot-writer"))
    (when err (error err))))

(test index-reads-under-a-snapshot-never-answer-a-key-the-version-lacks
  "GH #345: a node re-indexed under a new value after the snapshot is
not found under that value at the snapshot, by INDEX-LOOKUP or
MAP-INDEX, although its id sits under it.  Control: the point lookup
and the committed view both answer as expected."
  (with-ix-graph (g)
    (let (id)
      (with-transaction ()
        (setq id (id (make-ix-person :name "before" :age 1))))
      (graph-db:with-read-snapshot (g)
        (%ix-write-in-another-thread
         g (lambda ()
             (with-transaction ()
               (let ((c (copy (lookup-vertex id))))
                 (setf (ix-name c) "after")
                 (save c)))))
        (is (string= "before" (ix-name (lookup-vertex id)))
            "control: the point lookup answers the snapshot's version")
        (is (null (index-lookup g 'ix-person 'name "after"))
            "INDEX-LOOKUP found the node under a value its version lacks")
        (let ((hits '()))
          (map-index (lambda (n) (push n hits)) g 'ix-person 'name
                     :start "after" :end "after")
          (is (null hits)
              "MAP-INDEX emitted the node under a value its version lacks"))
        ;; The documented gap: the old value's entry was released at
        ;; apply, so nothing finds the node at the snapshot (#113).
        (is (null (index-lookup g 'ix-person 'name "before"))))
      (is (equal '("after") (ix-names (index-lookup g 'ix-person 'name
                                                    "after")))
          "outside the snapshot the update is visible"))))

;;; --- An :INDEX slot declared after its type's nodes were stored (GH #600)

(defun %ix-define-late (name indexed-p &optional (kind :vertex))
  "Define NAME, a vertex (or with KIND :EDGE an edge) with a SERIAL slot,
:INDEX T when INDEXED-P: a program's two releases (GH #600)."
  (eval `(,(if (eq kind :edge) 'def-edge 'def-vertex) ,name ()
           ((serial :initarg :serial ,@(when indexed-p '(:index t))))
           :graph-db-index-test)))

(defmacro %ix-recording-builds ((built) &body body)
  "Run BODY with (BUILT) the owners of the ordered indexes built in it,
latest first; (SETF (BUILT) NIL) forgets them."
  (let ((log (gensym "LOG")) (original (gensym "ORIGINAL")))
    `(let ((,log (list nil))
           (,original (fdefinition 'graph-db::%build-index-for-spec)))
       (setf (fdefinition 'graph-db::%build-index-for-spec)
             (lambda (g s)
               (push (graph-db::index-spec-owner-name s) (first ,log))
               (funcall ,original g s)))
       (unwind-protect
            (flet ((,built () (first ,log))
                   ((setf ,built) (v) (setf (first ,log) v)))
              ,@body)
         (setf (fdefinition 'graph-db::%build-index-for-spec) ,original)))))

(defun %ix-late-index (kind)
  "A NAME of KIND stored, made :INDEX, reopened twice: the first open
builds the missing index, the second restores every one and builds none.
A geometry slot gets no ordered index there: it is the spatial
index's."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (name (intern (symbol-name (gensym "IX-LATE-")) :graph-db/test))
           (place (intern (symbol-name (gensym "IX-PLACE-")) :graph-db/test))
           (make (intern (format nil "MAKE-~A" (symbol-name name))
                         :graph-db/test)))
      (eval `(def-vertex ,place () ((spot :type geometry :index t))
               :graph-db-index-test))
      (%ix-define-late name nil kind)
      (let ((g (make-graph *ix-graph-name* path :buffer-pool-size 1000)))
        (let ((*graph* g))
          (with-transaction ()
            (let ((a (make-ix-person :name "root" :age 1)))
              (if (eq kind :edge)
                  (funcall make :from a
                                :to (make-ix-person :name "b" :age 2)
                                :serial "s1")
                  (funcall make :serial "s1")))))
        (close-graph g))
      (is (probe-file (graph-db::secondary-index-root-file path)))
      (%ix-define-late name t kind)
      (%ix-recording-builds (built)
        (let ((g (open-graph *ix-graph-name* path :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g))
                 (is (member name (built)) "the new index was built")
                 (is (find name (cl-store:restore
                                 (graph-db::secondary-index-root-file path))
                           :key #'first)
                     "its root is in the sidecar before the close")
                 (is (= 1 (length (index-lookup g name 'serial "s1")))
                     "the open built the new index from the stored node")
                 (is (null (graph-db::%secondary-index-lookup
                            g place '(spot)))
                     "a geometry slot has no ordered index"))
            (ignore-errors (close-graph g))))
        (setf (built) nil)
        (let ((g (open-graph *ix-graph-name* path :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g))
                 (is (null (built)) "a reopen restored all, built none")
                 (is (= 1 (length (index-lookup g name 'serial "s1")))))
            (ignore-errors (close-graph g))
            (collect-garbage)))))))

(test open-builds-an-index-slot-added-to-a-stored-type
  "An :INDEX slot added to a type whose nodes are stored is built at the
open from those nodes, though the store's secondary-index sidecar names
other indexes and not this one; the next reopen restores it (GH #600)."
  (%ix-late-index :vertex))

(test open-builds-an-index-slot-added-to-a-stored-edge-type
  "The same for an edge type (GH #600)."
  (%ix-late-index :edge))
