;;;; Keys of every type in one order (GH #571, #576).
;;;;
;;;; NIL and T are symbols and lists too, so LESS-THAN placed them both
;;;; before and after other symbols; a number and a list the same.  Keys
;;;; equal in value but not under EQUAL, such as timestamps read back from
;;;; an index, were neither equal nor before each other, and characters had
;;;; no place.  A view or index holding such keys was in no order, and a
;;;; search went past them.  Everything that could hang runs under a time
;;;; limit.

(in-package #:graph-db/test)

(def-suite key-order-suite
  :description "One order for view and index keys of every type."
  :in graph-db-suite)

(in-suite key-order-suite)

(defparameter *korder-limit* 20 "Seconds until a commit counts as hung.")

(defparameter *korder-rounds* 4
  "Graphs per case: where a key lands depends on the nodes' random ids.")

(defun korder-keys ()
  "A key of each kind a view may yield, none equal to another."
  (list nil t 0 -1 2.5 1/3 :a :nil :zz 'korder-symbol :korder-symbol :gagg
        "a" "NIL" "" #\a #\b '(1) '(nil) '(:a 1) '(t 2) (local-time:now)
        (uuid:make-v4-uuid) (vector) (vector 1) (vector 1 "a") (vector "a")
        (vector nil 1) (vector '(1)) (vector (vector 1)) (korder-octets 1 2)
        (korder-octets 1 3) (korder-octets 1 3 0) (korder-octets 0 9 9)))

(defun korder-octets (&rest octets)
  (coerce octets '(simple-array (unsigned-byte 8) (*))))

(defun korder-stamp (text)
  (local-time:parse-timestring text))

(defun korder-copy (uuid)
  "UUID as another object, as it is read back."
  (uuid:make-uuid-from-string (princ-to-string uuid)))

(test keys-equal-in-value-are-one-key
  "Of two keys equal in value, neither is before the other, and they are
KEY-EQUAL: the order's equality."
  (let* ((uuid (uuid:make-v4-uuid))
         (pairs (list (list 1 1.0)
                      (list (korder-stamp "2026-12-09T10:00:00Z")
                            (korder-stamp "2026-12-09T10:00:00Z"))
                      (list uuid (korder-copy uuid))
                      (list (vector 1 "a") (vector 1.0 (copy-seq "a")))
                      (list (vector 1 2) (korder-octets 1 2))
                      (list (vector 0.5 1.0)
                            (coerce '(0.5 1.0) '(vector single-float)))
                      (list (vector (list (vector uuid)))
                            (vector (list (vector (korder-copy uuid)))))
                      (list (vector) (vector))
                      (list (list (korder-stamp "2026-12-09T10:00:00Z") 1)
                            (list (korder-stamp "2026-12-09T10:00:00Z") 1.0)))))
    (dolist (pair pairs)
      (destructuring-bind (x y) pair
        (is-true (graph-db::key-equal x y) "~S, ~S: not KEY-EQUAL" x y)
        (is (equal (graph-db::key-hash-form x) (graph-db::key-hash-form y))
            "~S, ~S: two hash forms" x y)
        (is-false (or (less-than x y) (less-than y x)
                      (graph-db::greater-than x y)
                      (graph-db::greater-than y x))
                  "~S, ~S: one is before the other" x y)))))

(test unequal-keys-stay-apart
  "Unlike keys are not KEY-EQUAL and have unlike hash forms, and the form
of a form is itself."
  (let ((keys (append (korder-keys)
                      (list '(1 "a") '("a") "ab" (vector #\a #\b)
                            (vector "A")))))
    (loop for (x . rest) on keys
          for form = (graph-db::key-hash-form x)
          do (is (equal form (graph-db::key-hash-form form)))
             (dolist (y rest)
               (is-false (graph-db::key-equal x y) "~S, ~S" x y)
               (is-false (graph-db::key-equal y x) "~S, ~S" y x)
               (is-false (equal form (graph-db::key-hash-form y))
                         "~S, ~S: one form" x y)))))

(test key-order-is-one-order
  "Of two keys exactly one is less, the order is transitive, no key is
less than itself, and GREATER-THAN is the order turned round."
  (let ((keys (korder-keys))
        (faults '()))
    (flet ((lt (x y) (and (less-than x y) t))
           (gt (x y) (and (graph-db::greater-than x y) t)))
      (dolist (x keys)
        (when (lt x x)
          (push (list :less-than-itself x) faults))
        (dolist (y keys)
          (unless (eq x y)
            (unless (eq (lt x y) (not (lt y x)))
              (push (list :both-or-neither x y) faults))
            (unless (eq (gt x y) (lt y x))
              (push (list :greater-than x y) faults)))
          (dolist (z keys)
            (when (and (lt x y) (lt y z) (not (lt x z)))
              (push (list :not-transitive x y z) faults))))))
    (is (null faults) "~D faults, first ~S" (length faults)
        (first (last faults)))))

(test a-vector-lies-between-the-bounds
  "A search's bounds, and the mark of an unset slot in a composite key."
  (dolist (key (list (vector) (vector 1 "a") (korder-octets 1 2)))
    (dolist (pair (list (list graph-db::+min-sentinel+ key)
                        (list graph-db::+null-component+ key)
                        (list key graph-db::+max-sentinel+)))
      (destructuring-bind (low high) pair
        (is-true (less-than low high) "~S" pair)
        (is-false (less-than high low) "~S" pair)
        (is-true (graph-db::greater-than high low) "~S" pair)
        (is-false (graph-db::greater-than low high) "~S" pair)))))

(test key-order-is-this-order
  "The order itself, which indexes on disk are sorted by: NIL, T, numbers,
lists, vectors, timestamps, uuids, other symbols by name and then package,
characters, strings.  Each pair of kinds that had one order before GH #571
keeps it."
  (let* ((now (local-time:now))
         (uuid (uuid:make-v4-uuid))
         (expected (list nil t -1 0 1/3 2.5 '(nil) '(t 2) '(1) '(:a 1)
                         (vector) (vector 0 5) (korder-octets 1)
                         (vector 1 0) (korder-octets 1 2) (vector "a")
                         now uuid :a :gagg 'korder-symbol :korder-symbol
                         :nil :zz #\a #\b "" "NIL" "a"))
         (shuffled (append (reverse (subseq expected 10))
                           (subseq expected 0 10))))
    (is (equal expected (sort (copy-list shuffled) #'less-than)))
    (is (equal (reverse expected)
               (sort (copy-list shuffled) #'graph-db::greater-than)))))

(defun korder-views ()
  "Views of g-person by age, each way, plain and counted."
  (def-view korder-up :lessp (g-person :graph-db-integration-test)
    (:map (lambda (p) (yield (slot-value p 'age) nil))))
  (def-view korder-down :greaterp (g-person :graph-db-integration-test)
    (:map (lambda (p) (yield (slot-value p 'age) nil))))
  (def-view korder-count-up :lessp (g-person :graph-db-integration-test)
    (:map (lambda (p) (yield (slot-value p 'age) 1)))
    (:reduce (lambda (keys values)
               (declare (ignore keys))
               (reduce #'+ values))))
  (def-view korder-count-down :greaterp (g-person :graph-db-integration-test)
    (:map (lambda (p) (yield (slot-value p 'age) 1)))
    (:reduce (lambda (keys values)
               (declare (ignore keys))
               (reduce #'+ values)))))

(defmacro korder-faults ((g name backend &key views) &body body)
  "The faults BODY returns, from a new graph NAME on BACKEND, with the
views if VIEWS.  The graph is closed unless one is :HUNG: a hung commit can
hold its lock past the end of its thread, so then it only gives up its
store's slot, which a later graph of this name needs.  The view
definitions go with the graph: the registry is the image's."
  (let ((dir (gensym "DIR")) (specs (gensym "SPECS"))
        (faults (gensym "FAULTS")))
    `(let ((,specs (gethash ,name graph-db::*schema-view-metadata*))
           (,faults (list :unfinished)))
       (unwind-protect
            (with-temp-directory (,dir)
              (let ((,g (make-graph ,name (namestring ,dir)
                                    :buffer-pool-size 1000
                                    :index-backend ,backend)))
                (unwind-protect
                     (let ((*graph* ,g))
                       (when ,views
                         (korder-views))
                       (setf ,faults (progn ,@body)))
                  (cond ((member :hung ,faults)
                         (graph-db::%unregister-open-store ,g))
                        (t
                         (ignore-errors (close-graph ,g :snapshot-p nil))
                         (collect-garbage))))))
         (setf (gethash ,name graph-db::*schema-view-metadata*) ,specs))
       ,faults)))

(defun korder-in-time (graph thunk)
  "Call THUNK on GRAPH in a thread; it returns a list of faults.  A hang
past *KORDER-LIMIT* seconds, or an error, is a fault of its own.  With the
keys out of order a commit could hang, and a search go on for good."
  (multiple-value-bind (faults finished-p)
      (%sl-finishes-within *korder-limit*
                           (lambda ()
                             (handler-case
                                 (let ((*graph* graph))
                                   (funcall thunk))
                               (error (c)
                                 (list (format nil "~A" c))))))
    (if finished-p faults (list :hung))))

(defun korder-commit-ages (ages)
  "A person of each of AGES, a commit each."
  (dolist (age ages)
    (with-transaction ()
      (make-g-person :name "k" :age age))))

(defun korder-tally (ages)
  "An alist of each distinct age in AGES and how often it occurs."
  (let ((tally '()))
    (dolist (age ages tally)
      (let ((cell (assoc age tally :test #'graph-db::key-equal)))
        (if cell
            (incf (cdr cell))
            (push (cons age 1) tally))))))

(defun korder-sorted-p (keys view)
  "True when KEYS, in walk order, are in VIEW's order."
  (let ((before (if (member view '(korder-down korder-count-down))
                    #'graph-db::greater-than
                    #'less-than)))
    ;; Not (A B) ON KEYS WHILE B: a NIL key would end the check.
    (loop for (a . rest) on keys
          while rest
          never (funcall before (first rest) a))))

(defun korder-lookup-faults (ages)
  "Commit AGES; then each non-NIL age is found by key as often as it was
given, in both views, and a whole walk has every node, in order."
  (korder-commit-ages ages)
  (let ((faults '()))
    (dolist (view '(korder-up korder-down) faults)
      (dolist (cell (korder-tally ages))
        ;; :KEY NIL is no key at all, so NIL is checked by the walk.
        (when (car cell)
          (let ((found (length (invoke-graph-view 'g-person view
                                                  :key (car cell)))))
            (unless (= (cdr cell) found)
              (push (list view (car cell) :found found :of (cdr cell))
                    faults)))))
      (let ((keys (map-view (lambda (key id value)
                              (declare (ignore id value))
                              key)
                            'g-person view :collect-p t)))
        (unless (= (length ages) (length keys))
          (push (list view :walked (length keys) :of (length ages)) faults))
        (unless (korder-sorted-p keys view)
          (push (list view :out-of-order keys) faults))))))

(defun korder-count-faults (ages)
  "Commit AGES; then the counted views have one group for each distinct
age, with its count."
  (korder-commit-ages ages)
  (let ((tally (korder-tally ages))
        (faults '()))
    (dolist (view '(korder-count-up korder-count-down) faults)
      (let ((groups (map-reduced-view (lambda (key id value)
                                        (declare (ignore id))
                                        (cons key value))
                                      'g-person view :collect-p t)))
        (unless (and (= (length tally) (length groups))
                     (every (lambda (cell)
                              (find-if (lambda (group)
                                         (and (graph-db::key-equal
                                               (car group) (car cell))
                                              (= (cdr group) (cdr cell))))
                                       groups))
                            tally))
          (push (list view :groups groups :not tally) faults))
        (unless (korder-sorted-p (mapcar #'car groups) view)
          (push (list view :groups-out-of-order groups) faults))))))

(defun korder-check (check ages backend)
  "CHECK of AGES in *KORDER-ROUNDS* new graphs on BACKEND."
  (dotimes (round *korder-rounds*)
    (let ((faults (korder-faults (g *integration-graph-name* backend
                                    :views t)
                    (korder-in-time g (lambda () (funcall check ages))))))
      (is (null faults) "~A round ~D, ~S: ~S" backend round ages faults))))

(defparameter *korder-symbol-ages*
  '(:active :active :active :done :done nil nil nil nil nil t t))

(test nil-t-and-symbol-keys-found-on-the-skip-list
  (korder-check #'korder-lookup-faults *korder-symbol-ages* :skip-list))

(test nil-t-and-symbol-keys-found-on-the-bplus-tree
  (korder-check #'korder-lookup-faults *korder-symbol-ages* :bplus-tree))

(test number-and-list-keys-found
  (dolist (backend '(:skip-list :bplus-tree))
    (korder-check #'korder-lookup-faults '(1 2 (1) (1) (2 :a) 3 t nil)
                  backend)))

(test nil-keys-counted-on-the-skip-list
  "GH #571's commit that never ended was among these."
  (dolist (ages '((nil nil) (3 nil nil 1) (3 3 1 nil nil nil nil)))
    (korder-check #'korder-count-faults ages :skip-list)))

(test nil-t-and-symbol-keys-counted
  (dolist (backend '(:skip-list :bplus-tree))
    (korder-check #'korder-count-faults *korder-symbol-ages* backend)))

(defun korder-index-faults (names)
  "Commit an ix-person of each of NAMES; then each non-NIL name is found
in the index as often as it was given."
  (dolist (name names)
    (with-transaction ()
      (make-ix-person :name name :age 1)))
  (loop for (name . count) in (korder-tally names)
        for found = (and name
                         (length (index-lookup *graph* 'ix-person 'name
                                               name)))
        when (and name (/= count found))
          collect (list name :found found :of count)))

(defun korder-value-ages ()
  "Keys equal in value as separate objects, among others."
  (let ((uuid (uuid:make-v4-uuid)))
    (list (korder-stamp "2026-12-09T10:00:00Z")
          (korder-stamp "2026-12-09T10:00:00Z")
          (korder-stamp "2026-12-09T10:00:00Z")
          (korder-stamp "2026-12-10T10:00:00Z")
          uuid (korder-copy uuid) 1 1.0 #\a #\a #\b nil)))

(test value-equal-keys-found
  "A B+ tree walk over such keys never ended (GH #576)."
  (dolist (backend '(:skip-list :bplus-tree))
    (korder-check #'korder-lookup-faults (korder-value-ages) backend)))

(test value-equal-keys-counted
  (dolist (backend '(:skip-list :bplus-tree))
    (korder-check #'korder-count-faults (korder-value-ages) backend)))

(defun korder-vector-ages ()
  "Vector keys, equal ones as separate objects, among others."
  (list (korder-octets 1 2 3) (korder-octets 1 2 3) (korder-octets 1 2)
        (vector "a" 1) (vector "a" 1) (vector "a" 2) (vector)
        5 "a" nil '(1) (korder-stamp "2026-12-09T10:00:00Z") #\a :a))

(test vector-keys-found-in-a-view
  (dolist (backend '(:skip-list :bplus-tree))
    (korder-check #'korder-lookup-faults (korder-vector-ages) backend)))

(test vector-keys-counted-in-a-view
  (dolist (backend '(:skip-list :bplus-tree))
    (korder-check #'korder-count-faults (korder-vector-ages) backend)))

(test vector-values-found-in-an-index
  "The second commit of a vector signalled after it was durable (GH #657)."
  (dolist (backend '(:skip-list :bplus-tree))
    (let ((faults (korder-faults (g *ix-graph-name* backend)
                    (korder-in-time
                     g (lambda ()
                         (korder-index-faults (korder-vector-ages)))))))
      (is (null faults) "~A: ~S" backend faults)))
  (with-ix-memory-graph (g)
    (is (null (korder-index-faults (korder-vector-ages))))))

(test t-and-symbol-values-found-in-an-index
  "An :INDEX slot keeps NIL apart, but T and the other symbols it compared
both ways, and two timestamps of one moment neither way."
  (dolist (backend '(:skip-list :bplus-tree))
    (dotimes (round *korder-rounds*)
      (let ((faults (korder-faults (g *ix-graph-name* backend)
                      (korder-in-time
                       g (lambda ()
                           (korder-index-faults
                            (list t :a :zz t :a nil 'korder-symbol t
                                  (korder-stamp "2026-12-09T10:00:00Z")
                                  (korder-stamp "2026-12-09T10:00:00Z")
                                  #\a #\a)))))))
        (is (null faults) "~A round ~D: ~S" backend round faults)))))

(test value-equal-values-counted-in-a-count-index
  "Timestamps of one moment, committed apart, are one count (GH #576).
IX-COUNT-REL is count-index-tests.lisp's."
  (dolist (backend '(:skip-list :bplus-tree))
    (with-ix-graph (g :backend backend)
      (dotimes (i 3)
        (with-transaction ()
          (make-ix-claim :ns "n" :key "k"
                         :rel (korder-stamp "2026-12-09T10:00:00Z"))))
      (is (eql 3 (count-index-lookup g 'ix-claim '(rel)
                                     (korder-stamp "2026-12-09T10:00:00Z")))
          "~A: the count of one moment" backend))))

;;; Hash tables that tally keys (GH #577).  A hash table cannot take
;;; KEY-EQUAL as its test; these key by KEY-HASH-FORM.

(defparameter *korder-moment* "2026-12-09T10:00:00Z")

(test value-equal-values-counted-inside-a-transaction
  "Two writes of one open transaction with one moment, as two timestamp
objects, are one entry of the count it will commit."
  (with-ix-graph (g)
    (with-transaction ()
      (dotimes (i 2)
        (make-ix-claim :ns "n" :key "k"
                       :rel (korder-stamp *korder-moment*)))
      (is (eql 2 (count-index-lookup g 'ix-claim '(rel)
                                     (korder-stamp *korder-moment*))))
      (let ((entries '()))
        (map-count-index (lambda (components all current)
                           (declare (ignore current))
                           (push (cons components all) entries))
                         g 'ix-claim '(rel))
        (is (equal '(2) (mapcar #'cdr entries)) "entries ~S" entries)))))

(test value-equal-values-counted-by-a-rebuild
  (with-ix-graph (g)
    (dotimes (i 3)
      (with-transaction ()
        (make-ix-claim :ns "n" :key "k"
                       :rel (korder-stamp *korder-moment*))))
    (graph-db::rebuild-count-indexes g)
    (is (eql 3 (count-index-lookup g 'ix-claim '(rel)
                                   (korder-stamp *korder-moment*))))))

(test value-equal-unique-values-in-one-transaction-refused
  (dolist (values (list (list (korder-stamp *korder-moment*)
                              (korder-stamp *korder-moment*))
                        (list 1 1.0)))
    (with-uq-graph (g)
      (signals unique-constraint-violation
        (with-transaction ()
          (make-uq-user :uname (first values) :email "a@x.com")
          (make-uq-user :uname (second values) :email "b@x.com"))))))

(defun korder-memory-uq (dir opener)
  (funcall opener *uq-graph-name* dir))

(test value-equal-unique-values-refused-in-a-memory-graph
  "A memory graph's unique index is a hash table; on disk it was right."
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (korder-memory-uq dir #'graph-db::make-memory-graph)))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction ()
               (make-uq-user :uname (korder-stamp *korder-moment*)
                             :email "a@x.com"))
             (signals unique-constraint-violation
               (with-transaction ()
                 (make-uq-user :uname (korder-stamp *korder-moment*)
                               :email "b@x.com"))))
        (ignore-errors (close-graph g :snapshot-p nil))))))

(test value-equal-unique-values-refused-after-a-checkpoint
  "The table goes into the image and comes back from it."
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (korder-memory-uq dir #'graph-db::make-memory-graph)))
      (unwind-protect
           (progn
             (let ((*graph* g))
               (with-transaction ()
                 (make-uq-user :uname (korder-stamp *korder-moment*)
                               :email "a@x.com")))
             (close-graph g)
             (setf g (korder-memory-uq dir #'graph-db::open-memory-graph))
             (let ((*graph* g))
               (signals unique-constraint-violation
                 (with-transaction ()
                   (make-uq-user :uname (korder-stamp *korder-moment*)
                                 :email "b@x.com")))))
        (ignore-errors (close-graph g :snapshot-p nil))))))

(test key-hash-forms-are-equal-just-when-keys-are
  "Two keys have EQUAL forms exactly when they are KEY-EQUAL, and the form
of a form is itself, for an image's keys read back (GH #577)."
  (let* ((uuid (uuid:make-v4-uuid))
         (keys (list 1 1.0 1.0d0 1/2 0.5 0.5d0 0 -0.0 0.0d0 1/3 0.1 0.1d0
                     (expt 2 60) (1+ (expt 2 60))
                     (korder-stamp *korder-moment*)
                     (korder-stamp *korder-moment*)
                     (korder-stamp "2026-12-10T10:00:00Z")
                     uuid (korder-copy uuid) (uuid:make-v4-uuid)
                     (list 1 :a) (list 1.0 :a) (list 2 :a)
                     (list :key-hash-timestamp 9779 36000 0)
                     (list :key-hash-uuid (princ-to-string uuid))
                     "a" "A" :a 'a
                     #+sbcl sb-ext:single-float-positive-infinity
                     #+sbcl sb-ext:double-float-positive-infinity))
         (faults '()))
    (dolist (x keys)
      (let ((form (graph-db::key-hash-form x)))
        (unless (equal form (graph-db::key-hash-form form))
          (push (list :form-of-form x) faults)))
      (dolist (y keys)
        (unless (eq (and (graph-db::key-equal x y) t)
                    (equal (graph-db::key-hash-form x)
                           (graph-db::key-hash-form y)))
          (push (list x y) faults))))
    (is (null faults) "~D faults, first ~S" (length faults)
        (first (last faults)))))

(test a-lazy-memory-image-keeps-a-float-unique-value
  "A lazy image writes its unique tables with its own codec, which has no
ratio; a float's form is a double-float."
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (graph-db::make-memory-graph *uq-graph-name* dir :lazy t)))
      (unwind-protect
           (progn
             (let ((*graph* g))
               (with-transaction ()
                 (make-uq-user :uname 0.5 :email "a@x.com"))
               (finishes (graph-db::checkpoint-memory-graph g)))
             (close-graph g :snapshot-p nil)
             (setf g (graph-db::open-memory-graph *uq-graph-name* dir
                                                  :lazy t))
             (let ((*graph* g))
               (signals unique-constraint-violation
                 (with-transaction ()
                   (make-uq-user :uname 0.5d0 :email "b@x.com")))))
        (ignore-errors (close-graph g :snapshot-p nil))))))

;;; Vectors as unique keys, in every backend, and over an open (GH #657).

(defun korder-check-unique-vectors ()
  "On *GRAPH*: a second vector equal to a stored one is refused, and in
one transaction; another vector is not; a deleted node's is free again.
For :UNIQUE and for DEF-UNIQUE."
  (flet ((user (name)
           (make-uq-user :uname name :email (prin1-to-string name)))
         (claim (key) (make-uq-claim :ns "n" :ky key)))
    (dolist (make (list #'user #'claim))
      (let (a)
        (with-transaction ()
          (setq a (id (funcall make (korder-octets 1 2)))))
        (signals unique-constraint-violation
          (with-transaction () (funcall make (korder-octets 1 2))))
        (signals unique-constraint-violation
          (with-transaction () (funcall make (vector 1 2))))
        (finishes (with-transaction () (funcall make (korder-octets 1 3))))
        (finishes (with-transaction () (funcall make (vector "a" 1))))
        (signals unique-constraint-violation
          (with-transaction ()
            (funcall make (vector "b" 1))
            (funcall make (vector "b" 1))))
        (with-transaction () (mark-deleted (lookup-vertex a)))
        (finishes
          (with-transaction () (funcall make (korder-octets 1 2))))))))

(test vector-values-are-unique-on-disk
  (dolist (backend '(:skip-list :bplus-tree))
    (let ((faults (korder-faults (g *uq-graph-name* backend)
                    (korder-check-unique-vectors)
                    '())))
      (is (null faults)))))

(test vector-values-are-unique-in-memory
  "A duplicate was accepted: the table compares vectors by identity."
  (with-temp-directory (temp)
    (let ((g (korder-memory-uq (namestring temp)
                               #'graph-db::make-memory-graph)))
      (unwind-protect
           (let ((*graph* g)) (korder-check-unique-vectors))
        (ignore-errors (close-graph g :snapshot-p nil))))))

(test vector-values-survive-an-open
  "An index on disk is reopened, and one rebuilt; both find each vector,
through an update too, which left a store that could not be opened."
  (dolist (backend '(:skip-list :bplus-tree))
    (with-temp-directory (temp)
      (let ((dir (namestring temp))
            (key (korder-octets 9 8 7))
            id)
        (flet ((held (g key)
                 (mapcar #'id (index-lookup g 'ix-person 'name key))))
          (let* ((g (make-graph *ix-graph-name* dir :buffer-pool-size 1000
                                                    :index-backend backend))
                 (*graph* g))
            (unwind-protect
                 (progn
                   (with-transaction ()
                     (make-ix-person :name (vector "a" 1) :age 1)
                     (setq id (id (make-ix-person :name 5 :age 2))))
                   (with-transaction ()
                     (let ((copy (copy (lookup-vertex id))))
                       (setf (slot-value copy 'name) key)
                       (save copy))))
              (close-graph g :snapshot-p nil)))
          (let* ((g (open-graph *ix-graph-name* dir :buffer-pool-size 1000))
                 (*graph* g))
            (unwind-protect
                 (progn
                   (is (equalp (list id) (held g (copy-seq key))))
                   (is (null (held g 5)))
                   (graph-db::rebuild-secondary-indexes g)
                   (is (equalp (list id) (held g (copy-seq key))))
                   (is (= 1 (length (held g (vector "a" 1))))))
              (close-graph g :snapshot-p nil))))))))

(test vector-values-counted-in-a-count-index
  (dolist (backend '(:skip-list :bplus-tree))
    (with-ix-graph (g :backend backend)
      (dotimes (i 3)
        (with-transaction ()
          (make-ix-claim :ns "n" :key "k" :rel (korder-octets 1 2))))
      (is (eql 3 (count-index-lookup g 'ix-claim '(rel)
                                     (korder-octets 1 2))))
      (with-transaction ()
        (dotimes (i 2)
          (make-ix-claim :ns "n" :key "k" :rel (korder-octets 1 2)))
        (is (eql 5 (count-index-lookup g 'ix-claim '(rel)
                                       (korder-octets 1 2)))))
      (graph-db::rebuild-count-indexes g)
      (is (eql 5 (count-index-lookup g 'ix-claim '(rel)
                                     (korder-octets 1 2)))))))
