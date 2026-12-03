;;;; Tests for the persistent skip list (skip-list.lisp).
;;;;
;;;; Each test builds an integer-keyed skip list over a temp heap via the
;;;; MAKE-INTEGER-SKIP-LIST fixture in suite.lisp.

(in-package #:graph-db/test)

(def-suite skip-list-suite
  :description "skip list add / find / remove / ordering / count."
  :in graph-db-suite)

(in-suite skip-list-suite)

(defun sl-find-value (sl key)
  "Return the value stored under KEY in SL, or NIL if absent."
  (let ((node (find-in-skip-list sl key)))
    (and node (%sn-value node))))

(test list-comparators-are-a-strict-total-order
  "LESS-THAN / GREATER-THAN order LISTS lexicographically -- and a list is NOT
strictly ordered against an EQUAL list.  Regression: the recursion once bottomed
out at (less-than NIL NIL) -> T, so an equal (or prefix) list compared as strictly
less than itself, corrupting any skip list keyed by composite (list ...) keys (the
:ORIGIN unique key (origin value), map-reduce views with list keys)."
  (flet ((lt (a b) (graph-db::less-than a b))
         (gt (a b) (graph-db::greater-than a b)))
    ;; equal lists: neither precedes, in either direction
    (is (not (lt '("o" "v") '("o" "v"))) "equal 2-lists are not <")
    (is (not (gt '("o" "v") '("o" "v"))) "equal 2-lists are not >")
    (is (not (lt '() '())) "equal empty lists are not <")
    ;; strict ordering by first then second element
    (is (lt '("o" "a") '("o" "b")) "same head, a<b")
    (is (gt '("o" "b") '("o" "a")) "same head, b>a")
    (is (lt '("a" "z") '("b" "a")) "head dominates")
    ;; prefix: shorter precedes longer
    (is (lt '("o") '("o" "v")) "a proper prefix precedes the longer list")
    (is (not (lt '("o" "v") '("o"))) "the longer list does not precede its prefix")
    (is (gt '("o" "v") '("o")) "the longer list follows its prefix")
    ;; antisymmetry on a handful of distinct pairs
    (dolist (pair '((("a") . ("a" "a")) (("a" "a") . ("a" "b")) (("a") . ("b"))))
      (is (eq t (and (lt (car pair) (cdr pair)) (not (lt (cdr pair) (car pair)))))
          "exactly one direction is < for distinct keys"))))

(defun sl-live-count (sl)
  "Number of live entries, counted by walking the level-0 chain.
NB: we deliberately do NOT use graph-db's SKIP-LIST-COUNT here -- it has an
infinite loop (it never advances its cursor).  SKIP-LIST-TO-LIST walks the
chain correctly, and %SL-LENGTH is the maintained counter."
  (length (skip-list-to-list sl)))

(test add-and-find
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (add-to-skip-list sl 5 "five")
      (add-to-skip-list sl 1 "one")
      (add-to-skip-list sl 9 "nine")
      (is (string= "five" (sl-find-value sl 5)))
      (is (string= "one" (sl-find-value sl 1)))
      (is (string= "nine" (sl-find-value sl 9))))))

(test find-missing-returns-nil
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (add-to-skip-list sl 5 "five")
      (is (null (find-in-skip-list sl 6))))))

(test maintains-sorted-order
  "Keys inserted in random order are returned in ascending order."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap))
          (keys (alexandria:shuffle (loop for i below 100 collect i))))
      (dolist (k keys) (add-to-skip-list sl k (* k k)))
      (let ((dumped (skip-list-to-list sl)))
        (is (equal (loop for i below 100 collect i)
                   (mapcar #'car dumped)))
        ;; values came back attached to the right keys
        (is (every (lambda (pair) (= (cdr pair) (* (car pair) (car pair))))
                   dumped))))))

(test count-matches-inserts
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (dotimes (i 50) (add-to-skip-list sl i i))
      (is (= 50 (sl-live-count sl)))
      (is (= 50 (%sl-length sl))))))

(test remove-deletes-key
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (dotimes (i 10) (add-to-skip-list sl i (* 10 i)))
      (remove-from-skip-list sl 5)
      (is (null (find-in-skip-list sl 5)))
      (is (= 9 (sl-live-count sl)))
      ;; neighbours survive and the order is still intact
      (is (= 40 (sl-find-value sl 4)))
      (is (= 60 (sl-find-value sl 6)))
      (is (equal '(0 1 2 3 4 6 7 8 9) (mapcar #'car (skip-list-to-list sl)))))))

(test skip-list-disallows-duplicates
  "With duplicates disallowed, re-adding an existing key is a no-op: the
count and the original value are unchanged, and add-to-skip-list returns NIL."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (is-true (add-to-skip-list sl 7 "first"))
      (is (null (add-to-skip-list sl 7 "second")))
      (is (= 1 (sl-live-count sl)))
      (is (= 1 (%sl-length sl)))
      (is (string= "first" (sl-find-value sl 7))))))

(test skip-list-count-terminates
  "Regression: skip-list-count used to loop forever because it never
advanced its cursor.  It must now return the live element count."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (dotimes (i 25) (add-to-skip-list sl i i))
      (is (= 25 (skip-list-count sl)))
      (is (= (sl-live-count sl) (skip-list-count sl))))))

(test bulk-insert-all-retrievable
  "A larger shuffled load stays fully retrievable and correctly counted."
  (with-temp-memory (heap :size (* 1024 1024 128))
    (let ((sl (make-integer-skip-list heap))
          (keys (alexandria:shuffle (loop for i below 1000 collect i))))
      (dolist (k keys) (add-to-skip-list sl k (- k)))
      (is (= 1000 (sl-live-count sl)))
      (dolist (k '(0 1 250 499 500 999))
        (is (= (- k) (sl-find-value sl k)))))))

;;; ---------------------------------------------------------------------------
;;; Cursors (skip-list-cursors.lisp): keys/values cursors, map helpers, ranges.
;;; ---------------------------------------------------------------------------

(test cursor-walks-keys-and-values-in-order
  "map-skip-list / -keys / -values and the keys/values cursors all walk the list
in sorted key order."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (dolist (k '(5 1 9 3 7))
        (add-to-skip-list sl k (* k 10)))
      ;; map-skip-list (over nodes) visits in key order
      (is (equal '(1 3 5 7 9)
                 (map-skip-list (lambda (n) (%sn-key n)) sl :collect-p t)))
      ;; map-skip-list-keys
      (is (equal '(1 3 5 7 9)
                 (map-skip-list-keys #'identity sl :collect-p t)))
      ;; a keys cursor yields the same, one advance at a time
      (let ((c (make-keys-cursor sl)) (got nil))
        (do ((k (cursor-next c) (cursor-next c))) ((null k))
          (push k got))
        (is (equal '(1 3 5 7 9) (nreverse got))))
      ;; a values cursor yields the values in key order
      (let ((c (make-values-cursor sl)) (got nil))
        (do ((v (cursor-next c) (cursor-next c))) ((null v))
          (push v got))
        (is (equal '(10 30 50 70 90) (nreverse got))))
      ;; map-skip-list-values calls fn on each value in key order
      (let ((vs nil))
        (map-skip-list-values (lambda (v) (push v vs)) sl)
        (is (equal '(10 30 50 70 90) (nreverse vs)))))))

(test range-cursor-restricts-to-bounds
  "make-range-cursor + cursor-next yields exactly the keys within [lo, hi], in
ascending order."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (dolist (k (loop for i from 1 to 10 collect i))
        (add-to-skip-list sl k k))
      (let ((c (make-range-cursor sl 3 7)) (got nil))
        (do ((node (cursor-next c) (cursor-next c))) ((null node))
          (push (%sn-key node) got))
        (is (equal '(3 4 5 6 7) (nreverse got))
            "range [3,7] should yield exactly keys 3..7")))))

(test fetch-all-returns-every-value-for-a-key
  "On a duplicates-allowed skip list, skip-list-fetch-all returns every value
stored under a key; a key with one value returns a single-element list and an
absent key returns nil."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap :duplicates-allowed-p t)))
      (add-to-skip-list sl 1 :a)
      (add-to-skip-list sl 2 :b)
      (add-to-skip-list sl 2 :c)
      (add-to-skip-list sl 2 :d)
      (add-to-skip-list sl 3 :e)
      ;; all three values for key 2 come back (order-independent)
      (let ((vals (skip-list-fetch-all sl 2)))
        (is (= 3 (length vals)) "expected 3 values for key 2; got ~S" vals)
        (is (null (set-difference '(:b :c :d) vals))
            "expected {:b :c :d} for key 2; got ~S" vals))
      ;; a singleton key
      (is (equal '(:a) (skip-list-fetch-all sl 1)))
      ;; an absent key
      (is (null (skip-list-fetch-all sl 99))))))

;;; ---------------------------------------------------------------------------
;;; update / find-kv / duplicate-aware remove / node-list / empty edge cases
;;; ---------------------------------------------------------------------------

(test update-changes-existing-value
  "update-in-skip-list replaces the value for an existing key."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (add-to-skip-list sl 1 10)
      (add-to-skip-list sl 2 20)
      (update-in-skip-list sl 2 222 20)   ; pass old-value to hit the in-place path
      (is (= 222 (sl-find-value sl 2)))
      (is (= 10 (sl-find-value sl 1)) "other keys untouched")
      (is (= 2 (sl-live-count sl)) "update must not change the count"))))

(test update-missing-key-inserts
  "update-in-skip-list on an absent key upserts it."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (is (null (find-in-skip-list sl 7)))
      (update-in-skip-list sl 7 70)
      (is (= 70 (sl-find-value sl 7)))
      (is (= 1 (sl-live-count sl))))))

(test find-kv-matches-key-and-value
  "find-kv-in-skip-list locates the node with a given key AND value among
duplicates, and returns nil when no such pair exists."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap :duplicates-allowed-p t)))
      (add-to-skip-list sl 2 :a)
      (add-to-skip-list sl 2 :b)
      (add-to-skip-list sl 2 :c)
      (let ((n (find-kv-in-skip-list sl 2 :b)))
        (is-true n "should find the (2,:b) pair")
        (when n (is (eql :b (%sn-value n)))))
      (is (null (find-kv-in-skip-list sl 2 :z)) "absent value -> nil"))))

(test remove-one-duplicate-key-is-consistent
  "Removing one of several duplicate-key entries removes exactly one occurrence
and leaves the rest correctly linked: count, fetch-all and the level-0 node list
all agree, and neighbouring keys are intact.  Repeated across random tower
layouts to guard the (formerly nondeterministic) duplicate-splice corruption."
  (dotimes (trial 12)
    (with-temp-memory (heap)
      (let ((sl (make-integer-skip-list heap :duplicates-allowed-p t)))
        (dolist (v '(:a :b :c)) (add-to-skip-list sl 2 v))
        (add-to-skip-list sl 1 :x)
        (add-to-skip-list sl 3 :y)
        (remove-from-skip-list sl 2)
        (is (= 4 (skip-list-count sl))
            "trial ~D: one of three key-2 dups removed (5 -> 4)" trial)
        (is (= 2 (length (skip-list-fetch-all sl 2)))
            "trial ~D: two key-2 values remain" trial)
        (is (= 4 (length (skip-list-to-node-list sl)))
            "trial ~D: level-0 list agrees with count" trial)
        (is-true (find-in-skip-list sl 1) "neighbour key 1 intact")
        (is-true (find-in-skip-list sl 3) "neighbour key 3 intact")))))

(test remove-specific-value-among-duplicates
  "remove-from-skip-list with a value removes exactly that key/value pair,
leaving the other duplicates."
  (dotimes (trial 12)
    (with-temp-memory (heap)
      (let ((sl (make-integer-skip-list heap :duplicates-allowed-p t)))
        (dolist (v '(:a :b :c)) (add-to-skip-list sl 2 v))
        (is-true (remove-from-skip-list sl 2 :b))
        (let ((vals (skip-list-fetch-all sl 2)))
          (is (= 2 (length vals)) "trial ~D: got ~S" trial vals)
          (is (null (set-difference '(:a :c) vals))
              "trial ~D: expected {:a :c}, got ~S" trial vals))))))

(test remove-all-duplicates-empties-key
  "Removing each duplicate of a key in turn leaves the key absent."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap :duplicates-allowed-p t)))
      (dolist (v '(:a :b :c :d)) (add-to-skip-list sl 2 v))
      (dotimes (k 4) (remove-from-skip-list sl 2))
      (is (= 0 (skip-list-count sl)))
      (is (null (find-in-skip-list sl 2)))
      (is (null (skip-list-fetch-all sl 2))))))

(test remove-with-value-on-unique-list
  "The value arg works on a unique-key list, and removing a non-matching value
is a no-op that returns nil."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (add-to-skip-list sl 1 10)
      (add-to-skip-list sl 2 20)
      (is-true (remove-from-skip-list sl 2 20))
      (is (= 1 (skip-list-count sl)))
      (is (null (find-in-skip-list sl 2)) "key 2 gone")
      (is (= 10 (sl-find-value sl 1)) "key 1 untouched")
      (is (null (remove-from-skip-list sl 1 999)) "wrong value -> no-op")
      (is (= 1 (skip-list-count sl)) "count unchanged after no-op remove"))))

(test to-node-list-returns-nodes-in-order
  "skip-list-to-node-list returns the nodes in ascending key order."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (dolist (k '(3 1 2)) (add-to-skip-list sl k (* k 10)))
      (let ((nodes (skip-list-to-node-list sl)))
        (is (equal '(1 2 3) (mapcar #'%sn-key nodes)))
        (is (equal '(10 20 30) (mapcar #'%sn-value nodes)))))))

(test empty-skip-list-edge-cases
  "An empty skip list: find -> nil, count -> 0, to-list -> nil, removing a
missing key is a no-op."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (is (null (find-in-skip-list sl 42)))
      (is (= 0 (sl-live-count sl)))
      (is (null (skip-list-to-list sl)))
      (remove-from-skip-list sl 42)            ; must not error
      (is (= 0 (sl-live-count sl))))))

(test analyze-heights-runs-on-populated-list
  "analyze-sl-heights runs and reports per-level node counts on a populated list."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (dotimes (i 50) (add-to-skip-list sl i i))
      (let ((heights (analyze-sl-heights sl)))
        (is-true heights "analyze-sl-heights should return a non-nil report")))))

(test delete-skip-list-runs-clean
  "delete-skip-list tears down a populated list without error."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (dotimes (i 20) (add-to-skip-list sl i i))
      (finishes (delete-skip-list sl)))))

;;; ---- node-cache coherence (GH #83 regression) --------------------------
;;;
;;; READ-SKIP-NODE consults NODE-CACHE-VEC, a direct-mapped array cache added
;;; by cab4c9a.  It is keyed AND validated by heap address, so it is only sound
;;; if an address is evicted before it is freed: otherwise the allocator hands
;;; the same address to a new node, the (%SN-ADDR CACHED) guard matches, and the
;;; read returns the PREVIOUS node's key, value and pointers.

(test removing-a-node-evicts-its-address-from-the-node-cache
  "THE INVARIANT that makes the direct-mapped NODE-CACHE-VEC sound: an address
must not remain in it once REMOVE-FROM-SKIP-LIST hands that address back to the
allocator.

That cache is validated by address -- (= (%SN-ADDR CACHED) ADDR) -- so a stale
entry for a freed address becomes indistinguishable from a live one the moment
the allocator reissues the address, and READ-SKIP-NODE then returns the previous
node's key, value and POINTERS: wrong reads, and traversal cycles where the
stale pointers loop.  GH #83 (cab4c9a) added the cache without this eviction.

Note the CLRHASH below.  ADD-TO-SKIP-LIST populates only the weak hash cache, so
an immediate read is served from there and never touches the direct-mapped one;
the vec is filled only by a genuinely cold read, i.e. after GC has dropped the
weak entry.  Clearing the hash makes that cold read -- and hence this invariant
-- deterministic instead of dependent on when a GC happens to run."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (add-to-skip-list sl 42 "forty-two")
      ;; stand in for the weak cache having been collected
      (clrhash (graph-db::%sl-node-cache sl))
      (let* ((node (find-in-skip-list sl 42))
             (addr (graph-db::%sn-addr node))
             (idx (graph-db::%node-cache-vec-index addr)))
        (is (eq node (aref (graph-db::%sl-node-cache-vec sl) idx))
            "precondition: a cold read must populate the direct-mapped cache")
        (remove-from-skip-list sl 42)
        ;; NB: compute the boolean OUTSIDE the IS.  FiveAM destructures
        ;; (is (not (f ...))) and evaluates the inner forms separately to build
        ;; its failure message, which defeats AND's short-circuit -- so an
        ;; (is (not (and cached ...))) would call %SN-ADDR on NIL.
        (let* ((cached (aref (graph-db::%sl-node-cache-vec sl) idx))
               (stale-p (and cached (= (graph-db::%sn-addr cached) addr))))
          (is (null stale-p)
              "address ~D was freed but is still in the direct-mapped cache; a ~
node later allocated at that address would read back this stale entry" addr))
        (is (null (sl-find-value sl 42)) "the removed key must be gone")))))

(test cache-enabled-nil-forces-a-fresh-read
  "Binding *CACHE-ENABLED* to NIL must bypass BOTH node caches.  The
direct-mapped cache added by cab4c9a was consulted before the flag was tested
and written unconditionally, so the flag silently stopped disabling skip-list
node caching -- which the profiler's cold-read workloads rely on."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (add-to-skip-list sl 7 "seven")
      (is (string= "seven" (sl-find-value sl 7)))
      (let ((graph-db::*cache-enabled* nil))
        (is (string= "seven" (sl-find-value sl 7))
            "a read with caching disabled must still return the right value")
        ;; and it must not have been served from, or written to, the vec cache
        (is (null (aref (graph-db::%sl-node-cache-vec sl)
                        (graph-db::%node-cache-vec-index
                         (graph-db::%sn-addr (find-in-skip-list sl 7)))))
            "a read with caching disabled populated the direct-mapped cache")))))

;;; ---------------------------------------------------------------------------
;;; GH #406: a stale cached predecessor must not livelock a writer.
;;;
;;; Concurrent cache misses once made two objects for one address (the race
;;; itself is tests/concurrency/data-structure-tests.lisp).  These tests
;;; build that outcome by hand -- one object in the hash cache, another in
;;; the direct-mapped vector -- splice through one, then write through the
;;; other.  Before the fix ADD found the removed node through the stale
;;; pointers, failed validation and retried the same walk forever; REMOVE
;;; found it marked and looped without ever re-reading.
;;; ---------------------------------------------------------------------------

(defun %sl-finishes-within (seconds thunk)
  "Run THUNK in a thread.  Return its value and T when it finishes within
SECONDS; otherwise kill the thread and return NIL and NIL."
  (let* ((done (bt:make-semaphore))
         (result nil)
         (thread (bt:make-thread (lambda ()
                                   (unwind-protect
                                        (setq result (funcall thunk))
                                     (bt:signal-semaphore done)))
                                 :name "sl-watchdog")))
    (cond ((bt:wait-on-semaphore done :timeout seconds)
           (values result t))
          (t (ignore-errors (bt:destroy-thread thread))
             (values nil nil)))))

(defun %call-with-stale-predecessor (fn)
  "Keys 1 2 3; two objects for node 1 (A in the hash cache, B in the vector);
remove 2 through B so A still points at the removed node; evict B as a
colliding address would.  Then call FN on the list: every read of node 1
now serves the stale A."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap)))
      (dolist (k '(1 2 3)) (add-to-skip-list sl k k))
      (clrhash (graph-db::%sl-node-cache sl))
      (let* ((a (find-in-skip-list sl 1))
             (addr (graph-db::%sn-addr a))
             (idx (graph-db::%node-cache-vec-index addr))
             (b (let ((graph-db::*cache-enabled* nil))
                  (graph-db::read-skip-node sl addr)))
             (node2 (graph-db::%sn-addr (find-in-skip-list sl 2))))
        (is (eq a (gethash addr (graph-db::%sl-node-cache sl)))
            "precondition: the cold read installed A in the hash cache")
        (setf (aref (graph-db::%sl-node-cache-vec sl) idx) b)
        (is-true (remove-from-skip-list sl 2))
        (is (= node2 (aref (graph-db::%sn-pointers a) 0))
            "precondition: A still points at the removed node")
        (setf (aref (graph-db::%sl-node-cache-vec sl) idx) nil)
        (funcall fn sl)))))

(test a-stale-cached-predecessor-does-not-livelock-add
  "GH #406: adding the removed key through the stale predecessor must
finish and leave 1 2 3 in the list."
  (%call-with-stale-predecessor
   (lambda (sl)
     (multiple-value-bind (node finished)
         (%sl-finishes-within 10 (lambda () (add-to-skip-list sl 2 2)))
       (is-true finished "add-to-skip-list did not finish in 10 s")
       (is-true node "add-to-skip-list returned no node")
       (when finished
         (is (equal '((1 . 1) (2 . 2) (3 . 3)) (skip-list-to-list sl))))))))

(test a-stale-cached-predecessor-does-not-livelock-remove
  "GH #406: removing the already-removed key through the stale
predecessor must finish and answer NIL."
  (%call-with-stale-predecessor
   (lambda (sl)
     (multiple-value-bind (removed finished)
         (%sl-finishes-within 10 (lambda () (remove-from-skip-list sl 2)))
       (is-true finished "remove-from-skip-list did not finish in 10 s")
       (is (null removed) "a second remove of key 2 answered ~S" removed)
       (when finished
         (is (equal '((1 . 1) (3 . 3)) (skip-list-to-list sl))))))))

;;; ---------------------------------------------------------------------------
;;; GH #527: a splice a killed process left half-done.
;;; ---------------------------------------------------------------------------

#+sbcl
(defmacro with-sl-timeout ((seconds) &body body)
  "BODY, failing the test when it has not returned in SECONDS: the
defect under test is an endless wait."
  `(handler-case (sb-ext:with-timeout ,seconds ,@body)
     (sb-ext:timeout ()
       (fail "did not return within ~D s" ,seconds)
       :timed-out)))
#-sbcl
(defmacro with-sl-timeout ((seconds) &body body)
  (declare (ignore seconds))
  `(progn ,@body))

(defmacro as-sole-writer (&body body)
  "BODY as the replay of a recovering open runs it, under a timeout."
  `(let ((graph-db::*skip-list-sole-writer-p* t))
     (with-sl-timeout (20) ,@body)))

(defun sl-half-add (sl key value &key (level 1) (linked level))
  "Leave KEY in SL as a killed ADD-TO-SKIP-LIST leaves it: a node of
LEVEL levels, linked at its lowest LINKED, never marked whole.  => the
node."
  (let* ((levels (graph-db::%sl-max-level sl))
         (preds (make-array levels))
         (succs (make-array levels)))
    (graph-db::%find-in-skip-list sl key preds succs)
    (let ((node (graph-db::make-skip-node sl key value level)))
      (dotimes (l linked)
        (graph-db::set-node-pointer
         sl node l (graph-db::%sn-addr (aref succs l)))
        (graph-db::set-node-pointer
         sl (aref preds l) l (graph-db::%sn-addr node)))
      node)))

(defun sl-whole-add (sl key value level)
  "Add KEY as a node of exactly LEVEL levels, whole and counted."
  (let ((node (sl-half-add sl key value :level level)))
    (graph-db::set-node-fully-linked sl node)
    (graph-db::incf-skip-list-count sl)
    node))

(defun sl-half-remove (sl node &key (unlinked 0))
  "Leave NODE as a killed REMOVE-FROM-SKIP-LIST leaves it: marked, its
top UNLINKED levels already unlinked, the rest still linked."
  (let* ((levels (graph-db::%sl-max-level sl))
         (preds (make-array levels))
         (succs (make-array levels))
         (top (graph-db::%sn-level node)))
    (graph-db::%find-in-skip-list sl (graph-db::%sn-key node) preds succs)
    (graph-db::mark-node sl node)
    (loop for l from (1- top) downto (- top unlinked)
          do (graph-db::set-node-pointer
              sl (aref preds l) l
              (graph-db::get-node-pointer sl node l)))
    node))

(defun sl-addresses-at (sl level)
  "The addresses of SL's nodes along LEVEL, head and tail left out."
  (let ((tail (graph-db::%sn-addr (graph-db::%sl-tail sl)))
        (out '()))
    (loop for addr = (graph-db::get-node-pointer
                      sl (graph-db::%sl-head sl) level)
            then (graph-db::get-node-pointer
                  sl (graph-db::read-skip-node sl addr) level)
          until (= addr tail)
          do (push addr out))
    (nreverse out)))

(defun sl-linked-anywhere-p (sl node)
  (loop for level from 0 below (graph-db::%sl-max-level sl)
        thereis (member (graph-db::%sn-addr node)
                        (sl-addresses-at sl level))))

(defun sl-three (heap &rest make-args)
  "A skip list holding 1, 3 and 5."
  (let ((sl (apply #'make-integer-skip-list heap make-args)))
    (add-to-skip-list sl 1 "one")
    (add-to-skip-list sl 3 "three")
    (add-to-skip-list sl 5 "five")
    sl))

(test a-half-spliced-node-is-left-alone-among-live-writers
  "GH #527: outside a replay the two states mean another thread is
mid-splice.  A find still answers the node, as it always did."
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (sl-half-add sl 2 "torn")))
      (is (eq node (find-in-skip-list sl 2)))
      (is-true (sl-linked-anywhere-p sl node)))))

(test a-half-added-key-reads-as-absent-to-the-sole-writer
  "GH #527: linked at the base level and never marked whole.  The
replay unlinks it; the key is absent, the list whole and its count
what it was, and the key can be added and removed again."
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (sl-half-add sl 2 "torn")))
      (is (null (as-sole-writer (find-in-skip-list sl 2))))
      (is-false (sl-linked-anywhere-p sl node))
      (is (equal '(1 3 5) (mapcar #'car (skip-list-to-list sl))))
      (is (= 3 (graph-db::%sl-length sl)))
      (is-true (as-sole-writer (add-to-skip-list sl 2 "two")))
      (is (string= "two" (sl-find-value sl 2)))
      (is (= 4 (graph-db::%sl-length sl)))
      (is-true (remove-from-skip-list sl 2))
      (is (equal '(1 3 5) (mapcar #'car (skip-list-to-list sl)))))))

(test an-add-over-a-half-added-key-does-not-wait
  "GH #527: the add itself meets the node.  It used to wait for the
dead writer to mark it whole."
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (sl-half-add sl 2 "torn")))
      (is-true (as-sole-writer (add-to-skip-list sl 2 "two")))
      (is-false (sl-linked-anywhere-p sl node))
      (is (string= "two" (sl-find-value sl 2)))
      (is (equal '(1 2 3 5) (mapcar #'car (skip-list-to-list sl)))))))

(test a-tall-half-added-node-is-unlinked-at-every-level
  "GH #527: a node of four levels linked at two of them."
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (sl-half-add sl 4 "torn" :level 4 :linked 2)))
      (is-true (member (graph-db::%sn-addr node) (sl-addresses-at sl 1)))
      (is (null (as-sole-writer (find-in-skip-list sl 4))))
      (is-false (sl-linked-anywhere-p sl node))
      (is (equal '(1 3 5) (mapcar #'car (skip-list-to-list sl)))))))

(test a-half-removed-key-is-unlinked-and-uncounted
  "GH #527: marked and still linked, at every level or at the lower
ones.  The replay finishes the removal: the key is absent, the count
one less, and a remove of it answers that there is nothing to remove."
  (dolist (unlinked '(0 2))
    (with-temp-memory (heap)
      (let* ((sl (sl-three heap))
             (node (sl-whole-add sl 4 "four" 3)))
        (is (= 4 (graph-db::%sl-length sl)))
        (sl-half-remove sl node :unlinked unlinked)
        (is (eq nil (as-sole-writer (remove-from-skip-list sl 4)))
            "~D levels unlinked" unlinked)
        (is-false (sl-linked-anywhere-p sl node))
        (is (= 3 (graph-db::%sl-length sl)))
        (is (equal '(1 3 5) (mapcar #'car (skip-list-to-list sl))))
        (is-true (as-sole-writer (add-to-skip-list sl 4 "again")))
        (is (string= "again" (sl-find-value sl 4)))))))

(test an-update-over-a-half-spliced-key-inserts
  "GH #527: UPDATE-IN-SKIP-LIST is an upsert; over a dead writer's node
it inserts, as over no node.  With the old value passed it would
otherwise write the new one into the dead node, in place."
  (dolist (old '(() ("torn")))
    (with-temp-memory (heap)
      (let* ((sl (sl-three heap))
             (node (sl-half-add sl 2 "torn")))
        (as-sole-writer (apply #'update-in-skip-list sl 2 "two" old))
        (is-false (sl-linked-anywhere-p sl node)
                  "old value ~S" old)
        (is (string= "two" (sl-find-value sl 2)))
        (is (equal '(1 2 3 5)
                   (mapcar #'car (skip-list-to-list sl))))))))

(test a-half-spliced-neighbour-does-not-hold-up-another-key
  "GH #527: an add or a remove validates the nodes it splices
between, and refuses a marked one.  Such a neighbour is the dead
writer's, so it is unlinked and the operation goes on.  A dead node
the operation does not splice against stays until its own key is
touched, which the replay of its transaction does."
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (sl-whole-add sl 4 "four" 1)))
      (sl-half-remove sl node)
      ;; 4 sits between 3 and 5: it precedes 5.
      (is-true (as-sole-writer (remove-from-skip-list sl 5)))
      (is-false (sl-linked-anywhere-p sl node))
      (is (equal '(1 3) (mapcar #'car (skip-list-to-list sl))))))
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (sl-whole-add sl 4 "four" 1)))
      (sl-half-remove sl node)
      ;; It follows 3, whose removal splices nothing against it.
      (is-true (as-sole-writer (remove-from-skip-list sl 3)))
      (is (null (as-sole-writer (find-in-skip-list sl 4))))
      (is-false (sl-linked-anywhere-p sl node))
      (is (equal '(1 5) (mapcar #'car (skip-list-to-list sl))))))
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (sl-whole-add sl 4 "four" 1)))
      (sl-half-remove sl node)
      (is-true (as-sole-writer (add-to-skip-list sl 6 "six")))
      (is-true (as-sole-writer (add-to-skip-list sl 2 "two")))
      (is-true (as-sole-writer (remove-from-skip-list sl 5)))
      (is-false (sl-linked-anywhere-p sl node))
      (is (equal '(1 2 3 6) (mapcar #'car (skip-list-to-list sl)))))))

(test a-half-spliced-duplicate-leaves-the-others-of-its-key
  "GH #527: in a list that allows duplicates the dead node is one of
several of its key, here the middle one of three, each one level
tall, so no search for the key stops beside it.  It is unlinked, the
others stay, and another of the key can be added."
  (with-temp-memory (heap)
    (let ((sl (make-integer-skip-list heap :duplicates-allowed-p t)))
      (add-to-skip-list sl 1 :x)
      (add-to-skip-list sl 3 :y)
      ;; Each lands before the last: the base level reads c, b, a.
      (sl-whole-add sl 2 :a 1)
      (let ((middle (sl-whole-add sl 2 :b 1)))
        (sl-whole-add sl 2 :c 1)
        (sl-half-remove sl middle)
        (is-true (as-sole-writer (add-to-skip-list sl 2 :d)))
        (is-false (sl-linked-anywhere-p sl middle)))
      (is (equal '(:a :c :d)
                 (sort (copy-list (skip-list-fetch-all sl 2))
                       #'string<)))
      (is (= 5 (length (skip-list-to-node-list sl))))
      (is (= 5 (graph-db::%sl-length sl))))))

(test a-node-pointer-is-one-word
  "GH #527: SET-NODE-POINTER stores the pointer SET-WORD's way and it
reads back, byte for byte, as the byte loop wrote it."
  (with-temp-memory (heap)
    (let* ((sl (sl-three heap))
           (node (find-in-skip-list sl 3))
           (address #x0123456789ABCDEF)
           (offset (+ (graph-db::%sn-addr node) 10))
           (was (graph-db::get-node-pointer sl node 0)))
      (graph-db::set-node-pointer sl node 0 address)
      (is (= address (graph-db::get-node-pointer sl node 0)))
      (is (equal '(#xEF #xCD #xAB #x89 #x67 #x45 #x23 #x01)
                 (loop for i below 8
                       collect (graph-db::get-byte heap (+ offset i)))))
      (graph-db::set-node-pointer sl node 0 was))))
