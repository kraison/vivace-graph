;;;; Direct tests for the B+ tree (bplus-tree.lisp), the opt-in index
;;;; backend.  Until GH #404/#405 the tree was tested only through the
;;;; graph indexes; vivace-cabinet copied it and gave it this suite, which
;;;; is where both defects were found.

(in-package #:graph-db/test)

(def-suite bplus-tree-suite
  :description "B+ tree insert / find / remove / cursors / splits."
  :in graph-db-suite)

(in-suite bplus-tree-suite)

(defun make-integer-bplus-tree (heap &key (page-size 4096))
  "An integer-keyed, string-valued B+ tree over HEAP."
  (graph-db::make-bplus-tree :heap heap :page-size page-size
                             :key-comparison '< :key-equal '=
                             :value-equal 'equal
                             :key-serializer 'graph-db::serialize
                             :key-deserializer 'graph-db::deserialize
                             :value-serializer 'graph-db::serialize
                             :value-deserializer 'graph-db::deserialize))

(defun bpt-value (tree key)
  "KEY's value in TREE, or NIL."
  (let ((node (find-in-skip-list tree key)))
    (and node (graph-db::%sn-value node))))

(defun bpt-cursor-keys (cursor)
  (loop for node = (graph-db::cursor-next cursor :eoc)
        until (eq node :eoc)
        collect (graph-db::%sn-key node)))

(test bplus-insert-find
  "Inserted keys are found with their values; a duplicate key is refused."
  (with-temp-memory (heap)
    (let ((tree (make-integer-bplus-tree heap))
          (keys (alexandria:shuffle (loop for i from 1 to 200 collect i))))
      (dolist (k keys)
        (is-true (add-to-skip-list tree k (format nil "v~A" k))))
      (is (= 200 (graph-db::bplus-tree-count tree)))
      (dolist (k keys)
        (is (equal (format nil "v~A" k) (bpt-value tree k))))
      (is (null (add-to-skip-list tree 7 "again")))
      (is (equal "v7" (bpt-value tree 7)))
      (is (null (bpt-value tree 1000))))))

(test bplus-cursors-are-ordered
  "A full cursor yields every key in order; a range cursor is inclusive."
  (with-temp-memory (heap)
    (let ((tree (make-integer-bplus-tree heap))
          ;; Both bounds are keys, and 101 (a range start below) is not.
          (keys (adjoin 100
                        (adjoin 20000
                                (remove 101
                                        (remove-duplicates
                                         (loop repeat 5000
                                               collect (random 100000))))))))
      (dolist (k keys)
        (add-to-skip-list tree k "x"))
      (let ((sorted (sort (copy-list keys) #'<)))
        (flet ((within (lo hi)
                 (remove-if-not (lambda (k) (<= lo k hi)) sorted)))
          (is (equal sorted (bpt-cursor-keys (graph-db::make-cursor tree))))
          (is (equal (within 100 20000)
                     (bpt-cursor-keys
                      (graph-db::make-range-cursor tree 100 20000))))
          (is (equal (within 101 20000)
                     (bpt-cursor-keys
                      (graph-db::make-range-cursor tree 101 20000)))))))))

(test bplus-remove-half-then-all
  "Removing half the keys, then the rest, merges pages and collapses the
root; the tree stays correct and usable throughout."
  (with-temp-memory (heap)
    ;; Small pages, so internal nodes split and merge too.
    (let* ((tree (make-integer-bplus-tree heap :page-size 256))
           (keys (alexandria:shuffle (loop for i below 20000 collect i)))
           (gone (remove-if-not #'evenp keys))
           (kept (sort (copy-list (remove-if #'evenp keys)) #'<)))
      (dolist (k keys)
        (add-to-skip-list tree k (format nil "v~A" k)))
      (is (< 2 (graph-db::%bpt-height tree)))
      (dolist (k gone)
        (is-true (remove-from-skip-list tree k)))
      (is (= 10000 (graph-db::bplus-tree-count tree)))
      (is (equal kept (bpt-cursor-keys (graph-db::make-cursor tree))))
      (is (null (bpt-value tree 4)))
      (is (equal "v5" (bpt-value tree 5)))
      (dolist (k kept)
        (remove-from-skip-list tree k))
      (is (= 0 (graph-db::bplus-tree-count tree)))
      (is (= 1 (graph-db::%bpt-height tree)))
      (is (null (bpt-cursor-keys (graph-db::make-cursor tree))))
      (is-true (add-to-skip-list tree 1 "again"))
      (is (equal "again" (bpt-value tree 1))))))

(test bplus-update
  "update-in-skip-list replaces a key's value."
  (with-temp-memory (heap)
    (let ((tree (make-integer-bplus-tree heap)))
      (add-to-skip-list tree 3 "old")
      (graph-db::update-in-skip-list tree 3 "new")
      (is (equal "new" (bpt-value tree 3)))
      (is (= 1 (graph-db::bplus-tree-count tree))))))

(test bplus-split-by-bytes
  "GH #404: a page of small entries splits by bytes, so it still takes
large ones.  Split at the middle ENTRY, 300-, 400- and 600-byte values
failed after 12, 9 and 6 inserts on a 4096-byte page and leaked a page."
  (dolist (size '(300 400 600 1000))
    (with-temp-memory (heap)
      (let ((tree (make-integer-bplus-tree heap))
            (big (make-string size :initial-element #\v)))
        (loop for k from 1 to 12
              do (add-to-skip-list tree k "x"))
        (loop for k from 13 to 60
              do (is-true (add-to-skip-list tree k big)
                          "insert ~D of a ~D-byte value failed" k size))
        (is (= 60 (graph-db::bplus-tree-count tree)))
        (is (equal big (bpt-value tree 60)))
        (is (equal (loop for k from 1 to 60 collect k)
                   (bpt-cursor-keys (graph-db::make-cursor tree))))))))

(defun %bpt-numbers (seed)
  "A function of N: the next number below N of a sequence SEED fixes."
  (let ((state seed))
    (lambda (n)
      (setf state (mod (+ (* state 1103515245) 12345) (expt 2 31)))
      (mod (ash state -8) n))))

(defun %bpt-random-entry (next limit)
  "A string key and an octet value whose entry is of 30 octets to LIMIT;
one in four is of LIMIT itself, and one in four has nearly all in the key."
  (let* ((size (if (zerop (funcall next 4))
                   limit
                   (+ 30 (funcall next (- limit 29)))))
         (key (format nil "~8,'0D" (funcall next 100000000)))
         (short (length (serialize key))))
    (when (zerop (funcall next 4))
      ;; As a separator an entry is its key and 12 octets.  A longer text
      ;; may take an octet or two more to say how long it is.
      (setf key (concatenate 'string key
                             (make-string (max 0 (- size 12 short 4))
                                          :initial-element #\x))))
    (values key (make-array (max 0 (- size 6 (length (serialize key))))
                            :element-type '(unsigned-byte 8)
                            :initial-element 7))))

(defun %bpt-fill-at-random (seed count)
  "Insert COUNT entries of up to the limit, and remove one for each three.
=> how many calls signalled, and when none did, whether the tree then holds
each key once, in order, with its value.  One that signalled on an inner
page left its leaf split, and a scan of that never ends."
  (with-temp-memory (heap)
    (let* ((tree (graph-db::make-bplus-tree
                  :heap heap :key-comparison 'string< :key-equal 'string=
                  :value-equal 'equalp
                  :key-serializer 'graph-db::serialize
                  :key-deserializer 'graph-db::deserialize))
           (next (%bpt-numbers seed))
           (limit (graph-db::bpt-entry-limit tree))
           (stored (make-hash-table :test 'equal))
           (keys (make-array 0 :adjustable t :fill-pointer t))
           (signalled 0))
      (flet ((add (key value)
               (unless (gethash key stored)
                 (add-to-skip-list tree key value)
                 (vector-push-extend key keys)
                 (setf (gethash key stored) value)))
             (take-out ()
               (let ((i (funcall next (length keys))))
                 (rotatef (aref keys i) (aref keys (1- (length keys))))
                 (let ((key (vector-pop keys)))
                   (remove-from-skip-list tree key)
                   (remhash key stored)))))
        (dotimes (i count)
          (handler-case
              (progn (multiple-value-call #'add
                       (%bpt-random-entry next limit))
                     (when (zerop (funcall next 3))
                       (take-out)))
            (error () (incf signalled))))
        (values signalled
                (and (zerop signalled)
                     (equal (sort (coerce keys 'list) #'string<)
                            (bpt-cursor-keys (graph-db::make-cursor tree)))
                     (loop for key across keys
                           always (equalp (gethash key stored)
                                          (bpt-value tree key)))))))))

(test entries-of-up-to-a-page-always-fit
  "An overfull page was split at half its octets, which could leave too
much on one side; and a large entry between others may need a page of its
own (GH #10043)."
  (with-temp-memory (heap)
    (is (= 4080 (graph-db::bpt-entry-limit (make-integer-bplus-tree heap)))))
  (loop for seed from 1 to 30
        do (multiple-value-bind (signalled whole-p)
               (%bpt-fill-at-random seed 500)
             (is (zerop signalled) "seed ~D: ~D signalled" seed signalled)
             (is-true whole-p "seed ~D" seed))))

(test an-entry-larger-than-a-page-changes-nothing
  (with-temp-memory (heap)
    (let ((tree (graph-db::make-bplus-tree
                 :heap heap :key-comparison 'string< :key-equal 'string=
                 :value-equal 'equalp
                 :key-serializer 'graph-db::serialize
                 :key-deserializer 'graph-db::deserialize)))
      (flet ((octets (n)
               (make-array n :element-type '(unsigned-byte 8)
                             :initial-element 7)))
        (add-to-skip-list tree "a" (octets 2000))
        (add-to-skip-list tree "c" (octets 2000))
        (signals error (add-to-skip-list tree "b" (octets 4100)))
        ;; Within a leaf's page, but not between two pages.
        (let* ((over (- (length (graph-db::serialize (make-string 4000)))
                        4000))
               (key (make-string (- 4070 over) :initial-element #\b)))
          (is (= 4070 (length (graph-db::serialize key))))
          (signals error (add-to-skip-list tree key nil)))
        (is (equal '("a" "c")
                   (bpt-cursor-keys (graph-db::make-cursor tree))))))))

(test bplus-remove-by-value
  "GH #405: removing with a value removes only when the stored value
matches.  The stored value was compared serialized with EQUAL, which
never matches two octet vectors, so the value-qualified remove was a
no-op."
  (with-temp-memory (heap)
    (let ((tree (make-integer-bplus-tree heap)))
      (add-to-skip-list tree 9 "v")
      (is (null (remove-from-skip-list tree 9 "w"))
          "a wrong value must not remove")
      (is (equal "v" (bpt-value tree 9)))
      (is-true (remove-from-skip-list tree 9 "v")
               "the right value must remove")
      (is (null (bpt-value tree 9)))
      (add-to-skip-list tree 9 "v")
      (is-true (remove-from-skip-list tree 9) "no value: remove by key"))))

;;; ---------------------------------------------------------------------------
;;; GH #319: what a cursor's leaf snapshot and stale sibling link survive.
;;; A writer may run between two CURSOR-NEXT calls (each takes the read
;;; lock on its own), so these interleave the writes by hand.
;;; ---------------------------------------------------------------------------

(defun %bpt-drain (cursor)
  (bpt-cursor-keys cursor))

(test bplus-cursor-survives-a-split-of-its-own-leaf
  "GH #319 (2): the cursor's leaf splits after it was copied.  Every key
that existed when the cursor started is still visited, once, in order."
  (with-temp-memory (heap)
    (let* ((tree (make-integer-bplus-tree heap :page-size 256))
           (keys (loop for k from 0 below 400 by 10 collect k)))
      (dolist (k keys) (add-to-skip-list tree k "x"))
      (let ((cursor (graph-db::make-cursor tree))
            (seen '()))
        ;; Read two entries from the first leaf, then split it.
        (dotimes (i 2)
          (push (graph-db::%sn-key (graph-db::cursor-next cursor :eoc))
                seen))
        (loop for k from 21 to 29 do (add-to-skip-list tree k "new"))
        (loop for k from 31 to 39 do (add-to-skip-list tree k "new"))
        (let ((rest (%bpt-drain cursor)))
          (setq seen (append (nreverse seen) rest)))
        (let ((old-seen (remove-if-not (lambda (k) (member k keys)) seen)))
          (is (equal keys old-seen)
              "pre-existing keys visited: ~S" old-seen))))))

(test bplus-cursor-survives-the-next-leaf-being-merged-and-reused
  "GH #319 (2), the stale-link hazard: the leaf the cursor's copied link
names is merged away and its page reused for new keys elsewhere.  The
cursor must stay in order, emit nothing that was never a key, and reach
every new key; keys of its own copied page may still appear."
  (with-temp-memory (heap)
    (let* ((tree (make-integer-bplus-tree heap :page-size 256))
           (keys (loop for k from 0 below 400 by 10 collect k))
           (far (loop for k from 100000 below 100400 by 10 collect k)))
      (dolist (k keys) (add-to-skip-list tree k "x"))
      (let ((cursor (graph-db::make-cursor tree))
            (seen '()))
        (push (graph-db::%sn-key (graph-db::cursor-next cursor :eoc)) seen)
        ;; Empty the tree except the first key, so every later leaf is
        ;; merged and freed, then grow a new region far away: the freed
        ;; pages come back as the new leaves.
        (dolist (k (rest keys)) (remove-from-skip-list tree k))
        (dolist (k far) (add-to-skip-list tree k "far"))
        (let* ((all (append (nreverse seen) (%bpt-drain cursor))))
          (is (equal all (sort (copy-list all) #'<)) "out of order: ~S" all)
          (is (null (set-difference all (append keys far)))
              "keys that never existed: ~S"
              (set-difference all (append keys far)))
          (is (null (set-difference far all))
              "new keys skipped: ~S" (set-difference far all)))))))

(test bplus-update-never-shows-the-key-absent
  "GH #319 (1): UPDATE-IN-SKIP-LIST is remove-then-add; under two separate
write locks a concurrent reader could find the key gone between them.
A reader hammering the key during 5000 updates must never miss it."
  (with-temp-memory (heap)
    (let ((tree (make-integer-bplus-tree heap))
          (misses 0) (done nil))
      (add-to-skip-list tree 1 "a")
      (let ((reader (bt:make-thread
                     (lambda ()
                       (loop until done
                             do (unless (find-in-skip-list tree 1)
                                  (incf misses))))
                     :name "bpt-update-reader")))
        (dotimes (i 5000)
          (graph-db::update-in-skip-list tree 1 (if (evenp i) "b" "a")))
        (setq done t)
        (bt:join-thread reader))
      (is (zerop misses) "the reader found the key absent ~D times" misses)
      (is (equal "a" (bpt-value tree 1))))))

;;; ---------------------------------------------------------------------------
;;; GH #528: the writing mark.
;;; ---------------------------------------------------------------------------

(defun bpt-writing-mark (heap tree)
  "The byte in TREE's header that is 1 while a write is changing it."
  (graph-db::get-byte heap (+ (graph-db::%bpt-address tree)
                              graph-db::+bpt-h-writing-offset+)))

(defun bpt-marks-during-writes (heap thunk)
  "The writing mark of the tree at each page write THUNK makes."
  (let ((orig (fdefinition 'graph-db::%bpt-write-page))
        (seen '()))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%bpt-write-page)
                 (lambda (tree addr buf)
                   (push (bpt-writing-mark heap tree) seen)
                   (funcall orig tree addr buf)))
           (funcall thunk))
      (setf (fdefinition 'graph-db::%bpt-write-page) orig))
    seen))

(test bplus-a-write-is-marked-while-it-runs
  "GH #528: every page an insert or a remove writes, splits, merges and
the root's growth and collapse included, is written with the header's
mark set; the mark is clear once the write has returned."
  (with-temp-memory (heap)
    (let ((tree (make-integer-bplus-tree heap)))
      (is (zerop (bpt-writing-mark heap tree)) "a new tree is unmarked")
      (let ((seen (bpt-marks-during-writes
                   heap (lambda ()
                          (dotimes (i 400)
                            (add-to-skip-list tree i "v"))))))
        (is (> (length seen) 400) "sanity: inserts split pages")
        (is (every (lambda (mark) (= 1 mark)) seen))
        (is (zerop (bpt-writing-mark heap tree))))
      (let ((seen (bpt-marks-during-writes
                   heap (lambda ()
                          (dotimes (i 400)
                            (remove-from-skip-list tree i))))))
        (is (>= (length seen) 400))
        (is (every (lambda (mark) (= 1 mark)) seen))
        (is (zerop (bpt-writing-mark heap tree)))))))

(test bplus-a-marked-tree-is-refused-at-open
  "GH #528: a tree whose mark a killed process left set is not opened;
one whose mark is clear is."
  (with-temp-memory (heap)
    (let* ((tree (make-integer-bplus-tree heap))
           (address (graph-db::%bpt-address tree))
           (mark (+ address graph-db::+bpt-h-writing-offset+)))
      (dotimes (i 50) (add-to-skip-list tree i "v"))
      (flet ((reopen ()
               (graph-db::open-bplus-tree
                :address address :heap heap
                :key-comparison '< :key-equal '=
                :value-serializer 'graph-db::serialize
                :value-deserializer 'graph-db::deserialize)))
        (graph-db::set-byte heap mark 1)
        (signals graph-db::bplus-tree-interrupted-write (reopen))
        (graph-db::set-byte heap mark 0)
        (is (string= "v" (bpt-value (reopen) 7)))))))

(test bplus-a-new-tree-on-a-reused-block-is-unmarked
  "GH #528: a header block the allocator hands out again may hold
anything where the mark lives; a new tree clears it."
  (with-temp-memory (heap)
    (let ((block (graph-db::allocate heap graph-db::+bplus-header-size+)))
      (dotimes (i graph-db::+bplus-header-size+)
        (graph-db::set-byte heap (+ block i) 1))
      (graph-db::free heap block)
      (let ((tree (make-integer-bplus-tree heap)))
        (is (= block (graph-db::%bpt-address tree))
            "sanity: the header reuses the freed block")
        (is (zerop (bpt-writing-mark heap tree)))))))

