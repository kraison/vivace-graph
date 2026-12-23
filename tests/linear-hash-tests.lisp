;;;; Tests for the on-disk linear hash table (linear-hash.lisp).
;;;;
;;;; Keys are 16-byte UUID octet vectors; values are uint64 integers.

(in-package #:graph-db/test)

(def-suite linear-hash-suite
  :description "lhash insert / get / update / remove / split."
  :in graph-db-suite)

(in-suite linear-hash-suite)

(test insert-and-get
  (with-temp-lhash (h)
    (let ((k (gen-id)))
      (lhash-insert h k 42)
      (is (= 42 (lhash-get h k))))))

(test get-missing-returns-nil
  (with-temp-lhash (h)
    (is (null (lhash-get h (gen-id))))))

(test count-after-inserts
  (with-temp-lhash (h)
    (is (= 0 (read-lhash-count h)))
    (let ((keys (loop repeat 5 collect (gen-id))))
      (loop for k in keys for v from 1 do (lhash-insert h k v))
      (is (= 5 (read-lhash-count h))))))

(test remove-deletes-data
  "After removing a key it is no longer retrievable, while the other keys
keep their values.  (Counts after multi-key removes are exercised
elsewhere; see remove-sole-key-zeroes-count.)"
  (with-temp-lhash (h)
    (let ((k1 (gen-id)) (k2 (gen-id)) (k3 (gen-id)))
      (lhash-insert h k1 1)
      (lhash-insert h k2 2)
      (lhash-insert h k3 3)
      (lhash-remove h k2)
      (is (null (lhash-get h k2)))
      (is (= 1 (lhash-get h k1)))
      (is (= 3 (lhash-get h k3))))))

(test remove-sole-key-zeroes-count
  "Removing the only key leaves its bucket empty, so the count returns to 0."
  (with-temp-lhash (h)
    (let ((k (gen-id)))
      (lhash-insert h k 1)
      (is (= 1 (read-lhash-count h)))
      (lhash-remove h k)
      (is (= 0 (read-lhash-count h)))
      (is (null (lhash-get h k))))))

(test duplicate-key-signals
  (with-temp-lhash (h)
    (let ((k (gen-id)))
      (lhash-insert h k 1)
      (signals duplicate-key-error (lhash-insert h k 2)))))

(test update-changes-value
  (with-temp-lhash (h)
    (let ((k (gen-id)))
      (lhash-insert h k 100)
      (lhash-update h k 200)
      (is (= 200 (lhash-get h k)))
      ;; update must not change the count
      (is (= 1 (read-lhash-count h))))))

(test update-missing-signals
  (with-temp-lhash (h)
    (signals nonexistent-key-error (lhash-update h (gen-id) 1))))

(test remove-missing-leaves-data-intact
  (with-temp-lhash (h)
    (let ((k (gen-id)))
      (lhash-insert h k 1)
      (finishes (lhash-remove h (gen-id)))
      (is (= 1 (lhash-get h k))))))

(test map-lhash-visits-all-pairs
  (with-temp-lhash (h)
    (let ((entries (loop repeat 20 collect (cons (gen-id) (random 1000)))))
      (loop for (k . v) in entries do (lhash-insert h k v))
      (let ((seen (make-hash-table :test 'equalp)))
        (map-lhash (lambda (pair)
                     (setf (gethash (car pair) seen) (cdr pair)))
                   h)
        (is (= 20 (hash-table-count seen)))
        (loop for (k . v) in entries
              do (is (= v (gethash k seen))))))))

(test many-inserts-survive-splits
  "Inserting well past the load-factor threshold forces bucket splits;
every key must remain retrievable with its original value and the count
must be exact."
  (with-temp-lhash (h :buckets 4)
    (let ((entries (loop repeat 500 collect (cons (gen-id) (random 100000)))))
      (loop for (k . v) in entries do (lhash-insert h k v))
      (is (= 500 (read-lhash-count h)))
      (loop for (k . v) in entries
            do (is (= v (lhash-get h k))
                   "key lost across splits")))))

(test remove-keeps-count-accurate
  "Regression: removing a key from a bucket that still holds other keys used
to inflate read-lhash-count (the survivors were re-added through the normal
counting path).  With few buckets and many keys, bucket sharing is
guaranteed; the count must still equal the number of remaining keys."
  (with-temp-lhash (h :buckets 2)
    (let ((keys (loop repeat 40 collect (gen-id))))
      (loop for k in keys for v from 1 do (lhash-insert h k v))
      (is (= 40 (read-lhash-count h)))
      (loop for k in keys repeat 15 do (lhash-remove h k))
      (is (= 25 (read-lhash-count h)))
      ;; survivors keep their values
      (loop for k in (nthcdr 15 keys) for v from 16
            do (is (= v (lhash-get h k)))))))

(test reopen-preserves-contents
  (with-temp-directory (dir)
    (let ((entries (loop repeat 30 collect (cons (gen-id) (random 1000))))
          (h (make-lhash :location dir :buckets 4)))
      (loop for (k . v) in entries do (lhash-insert h k v))
      (close-lhash h)
      (let ((h2 (open-lhash dir)))
        (is (= 30 (read-lhash-count h2)))
        (loop for (k . v) in entries
              do (is (= v (lhash-get h2 k))))
        ;; Windows deletes no file that is mapped.
        (close-lhash h2)))))

(test a-copied-lhash-deletes-its-own-files-not-the-originals
  "GH #143: STRUCT.DAT carries the LOCATION the lhash was CREATED at, and
OPEN-LHASH used to leave the restored slot alone -- so DELETE-LHASH on a
cp -a copy deleted the ORIGINAL's files while the copy stayed intact.  The
slot must describe where the lhash was OPENED from."
  (with-temp-directory (root)
    (let* ((orig (merge-pathnames "orig/" root))
           (copy (merge-pathnames "copy/" root))
           (h (make-lhash :location orig :buckets 4))
           (k (gen-id)))
      (lhash-insert h k 7)
      (close-lhash h)
      (ensure-directories-exist copy)
      (dolist (f (uiop:directory-files orig))
        (uiop:copy-file f (merge-pathnames (file-namestring f) copy)))
      (let ((h2 (open-lhash copy)))
        (is (equal (namestring copy)
                   (namestring (graph-db::%lhash-location h2)))
            "the restored struct must record where it was opened from")
        (is (= 7 (lhash-get h2 k)))
        (graph-db::delete-lhash h2))
      (is (not (probe-file (merge-pathnames "table.dat" copy)))
          "the copy's files are gone")
      (is (probe-file (merge-pathnames "table.dat" orig))
          "the original's files remain")
      (let ((h3 (open-lhash orig)))
        (is (= 7 (lhash-get h3 k)) "and the original still reads")
        (close-lhash h3)))))

(test the-raw-walk-visits-each-stored-value-once
  "GH #511: MAP-LHASH-VALUE-OFFSETS hands over the place of each stored
value, undeserialized, through splits and overflow buckets alike."
  (with-temp-lhash (h :buckets 4 :bucket-size 2)
    (let ((entries (loop for i from 1 to 600 collect (cons (gen-id) i)))
          (seen '()))
      (loop for (k . v) in entries do (lhash-insert h k v))
      ;; The fixture reaches the case: some bucket has overflowed.
      (is (> (graph-db::read-lhash-next-overflow-pointer h) 1))
      (loop for (k . nil) in (subseq entries 0 100)
            do (lhash-remove h k))
      (graph-db::map-lhash-value-offsets
       (lambda (file offset)
         (push (graph-db::deserialize-uint64 file offset) seen))
       h)
      (is (equal (loop for i from 101 to 600 collect i)
                 (sort seen #'<))))))

;;; A kill inside a split or a removal (GH #543).  A tick fires before
;;; and after each store the split or the removal makes; a snapshot
;;; copies the table's files as a process killed there would leave
;;; them, and each snapshot must open holding every entry.

(defvar *lhash-tick* nil
  "NIL, or a function of no arguments: a store of a split or a
removal is about to be made, or was just made.")

(defun lhash-tick ()
  (when (and *lhash-tick* graph-db::*rehashing-bucket*)
    (funcall *lhash-tick*)))

(defun ticking-serialize-key (file key offset)
  (lhash-tick)
  (prog1 (graph-db::serialize-key file key offset)
    (lhash-tick)))

(defun ticking-serialize-value (file value offset)
  (lhash-tick)
  (prog1 (graph-db::serialize-uint64 file value offset)
    (lhash-tick)))

(defun call-with-ticked-split-pointer (fn)
  "Call FN with a tick before each store of a table's split pointer
and of its level."
  (let ((split (fdefinition 'graph-db::set-lhash-next-split))
        (level (fdefinition 'graph-db::set-lhash-level)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::set-lhash-next-split)
                 (lambda (lhash value)
                   (lhash-tick)
                   (funcall split lhash value))
                 (fdefinition 'graph-db::set-lhash-level)
                 (lambda (lhash value)
                   (lhash-tick)
                   (funcall level lhash value)))
           (funcall fn))
      (setf (fdefinition 'graph-db::set-lhash-next-split) split
            (fdefinition 'graph-db::set-lhash-level) level))))

(defun make-ticking-lhash (dir buckets)
  "A small-bucketed table under DIR whose stores tick."
  (make-lhash :location dir :buckets buckets :bucket-size 4
              :key-serializer 'ticking-serialize-key
              :value-serializer 'ticking-serialize-value))

(defun snapshot-lhash-files (from to)
  "Copy the head of each file of the table under FROM into TO: the
bytes a kill now would leave.  The tables here are far smaller."
  (ensure-directories-exist to)
  (dolist (name '("struct.dat" "config.dat" "table.dat" "overflow.dat"))
    (with-open-file (in (merge-pathnames name from)
                        :element-type '(unsigned-byte 8))
      (let* ((buffer (make-array (min (* 256 1024) (file-length in))
                                 :element-type '(unsigned-byte 8)))
             (end (read-sequence buffer in)))
        (with-open-file (out (merge-pathnames name to)
                             :direction :output
                             :element-type '(unsigned-byte 8))
          (write-sequence buffer out :end end))))))

(defun lhash-problems (h entries &optional maybe)
  "What is wrong with H if it should hold exactly ENTRIES, conses of
key and value, and may also hold the entry MAYBE: a list of words,
NIL when nothing is."
  (let ((expected (make-hash-table :test 'equalp))
        (walked (make-hash-table :test 'equalp))
        (problems '()))
    (loop for (k . v) in entries do (setf (gethash k expected) v))
    (when maybe (setf (gethash (car maybe) expected) (cdr maybe)))
    (loop for (k . v) in entries
          unless (eql v (lhash-get h k))
            do (push (list :lost v) problems))
    (map-lhash (lambda (pair)
                 (destructuring-bind (k . v) pair
                   (cond ((gethash k walked)
                          (push (list :twice v) problems))
                         ((not (eql v (gethash k expected :none)))
                          (push (list :stray v) problems)))
                   (setf (gethash k walked) t)))
               h)
    (loop for (k . v) in entries
          unless (gethash k walked)
            do (push (list :not-walked v) problems))
    problems))

(defun lhash-test-key (i)
  "A key for the number I, the same in every run: which bucket splits
when must not be left to chance."
  (let ((key (make-array 16 :element-type '(unsigned-byte 8)))
        (x (+ 12345 (* 7919 i))))
    (dotimes (j 16 key)
      (setf x (mod (+ (* x 1103515245) 12345) 4294967296)
            (aref key j) (ldb (byte 8 16) x)))))

(defun ticked-entries (h n &optional (from 0))
  "Insert N keys into H with the values FROM upwards, each key its
value's LHASH-TEST-KEY; the entries, newest first.  Each is recorded
before its insert: a split starts with its key already in."
  (let ((entries '()))
    (dotimes (i n entries)
      (let ((k (lhash-test-key (+ from i))))
        (push (cons k (+ from i)) entries)
        (lhash-insert h k (+ from i))))))

(defun fullest-bucket-entry (h entries)
  "The oldest of ENTRIES in H's fullest bucket: a removal there has
the most survivors to write back."
  (let ((bucket (cdr (assoc :bucket
                            (first (graph-db::analyze-lhash h))))))
    (find bucket (reverse entries)
          :key (lambda (entry)
                 (graph-db::hash h (graph-db::%lhash-level h)
                                 (car entry))))))

(test a-split-killed-at-any-store-loses-nothing
  (with-temp-directory (dir)
    (with-temp-directory (shots)
      (let ((h (make-ticking-lhash dir 2))
            (entries '())
            (snapshots '()))
        (unwind-protect
             (call-with-ticked-split-pointer
              (lambda ()
                (let ((*lhash-tick*
                        (lambda ()
                          (let ((to (merge-pathnames
                                     (format nil "~D/" (length snapshots))
                                     shots)))
                            (snapshot-lhash-files dir to)
                            (push (cons to (length entries))
                                  snapshots)))))
                  (dotimes (i 40)
                    (let ((k (lhash-test-key i)))
                      (push (cons k i) entries)
                      (lhash-insert h k i))))))
          (close-lhash h))
        ;; Splits happened, the end of a level among them.
        (is (> (length snapshots) 100))
        (dolist (shot snapshots)
          (destructuring-bind (to . n) shot
            (let ((expected (last entries n))
                  (h2 (open-lhash to)))
              (unwind-protect
                   (progn
                     (is (null (lhash-problems h2 expected))
                         "a kill at store ~A of ~D entries"
                         to n)
                     (is (= n (read-lhash-count h2)))
                     ;; And the table goes on splitting.
                     (let ((more (ticked-entries h2 30 1000)))
                       (is (null (lhash-problems
                                  h2 (append more expected))))))
                (close-lhash h2)))))))))

(test a-removal-killed-at-any-store-loses-nothing
  (with-temp-directory (dir)
    (with-temp-directory (shots)
      (let* ((h (make-ticking-lhash dir 1))
             (entries (ticked-entries h 40))
             (victim (fullest-bucket-entry h entries))
             (others (remove victim entries))
             (snapshots '()))
        (unwind-protect
             (let ((*lhash-tick*
                     (lambda ()
                       (let ((to (merge-pathnames
                                  (format nil "~D/" (length snapshots))
                                  shots)))
                         (snapshot-lhash-files dir to)
                         (push to snapshots)))))
               (lhash-remove h (car victim))
               (is (null (lhash-problems h others))))
          (close-lhash h))
        (is (> (length snapshots) 2))
        (dolist (to snapshots)
          (let ((h2 (open-lhash to)))
            (unwind-protect
                 (progn
                   (is (null (lhash-problems h2 others victim))
                       "a kill at store ~A" to)
                   ;; Removing it again, or at last, leaves the rest.
                   (lhash-remove h2 (car victim))
                   (is (null (lhash-problems h2 others))))
              (close-lhash h2))))))))

(test a-split-or-removal-that-fails-is-undone-at-once
  ;; Not a kill: the process goes on, so the table must be whole
  ;; before anything else reads it.
  (loop for stop from 1 to 60 by 7
        do (with-temp-directory (dir)
             (let ((h (make-ticking-lhash dir 2))
                   (entries '())
                   (ticks 0)
                   (stopped nil))
               (unwind-protect
                    (progn
                      (catch 'stopped
                        (let ((*lhash-tick*
                                (lambda ()
                                  (when (= (incf ticks) stop)
                                    (setf stopped t)
                                    (throw 'stopped nil)))))
                          (dotimes (i 40)
                            (let ((k (lhash-test-key i)))
                              (push (cons k i) entries)
                              (lhash-insert h k i)))))
                      (is-true stopped)
                      (is (null (lhash-problems h entries))
                          "a split stopped at its store ~D" stop)
                      (is (= (length entries) (read-lhash-count h)))
                      (let ((more (ticked-entries h 30 1000)))
                        (is (null (lhash-problems
                                   h (append more entries))))))
                 (close-lhash h)))))
  ;; A removal's stores are as many as its bucket's survivors
  ;; need: stop at each until one runs to its end.
  (let ((stops 0))
    (loop for stop from 1
          for stopped = nil
          do (with-temp-directory (dir)
               (let* ((h (make-ticking-lhash dir 1))
                      (entries (ticked-entries h 40))
                      (victim (fullest-bucket-entry h entries))
                      (ticks 0))
                 (unwind-protect
                      (progn
                        (catch 'stopped
                          (let ((*lhash-tick*
                                  (lambda ()
                                    (when (= (incf ticks) stop)
                                      (setf stopped t)
                                      (throw 'stopped nil)))))
                            (lhash-remove h (car victim))))
                        (when stopped
                          (incf stops)
                          (is (null (lhash-problems h entries))
                              "a removal stopped at its store ~D" stop)
                          (is (= (length entries) (read-lhash-count h)))
                          (lhash-remove h (car victim)))
                        (is (null (lhash-problems
                                   h (remove victim entries))))
                        (is (= (1- (length entries))
                               (read-lhash-count h))))
                   (close-lhash h))))
          while stopped)
    (is (> stops 2))))

(test a-table-made-before-the-journal-gains-it-when-it-journals
  ;; GH #543: config.dat was 80 bytes long then, and the journal
  ;; lies past its first page.  An open alone changes no file.
  (with-temp-directory (dir)
    (let* ((h (make-lhash :location dir :buckets 2 :bucket-size 4))
           (old (ticked-entries h 10))
           (path (merge-pathnames "config.dat" dir))
           (head (make-array 80 :element-type '(unsigned-byte 8))))
      (close-lhash h)
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (read-sequence head in))
      (with-open-file (out path :direction :output :if-exists :supersede
                                :element-type '(unsigned-byte 8))
        (write-sequence head out))
      (close-lhash (open-lhash dir))
      (is (= 80 (with-open-file (in path :element-type '(unsigned-byte 8))
                  (file-length in))))
      (let ((h2 (open-lhash dir)))
        (unwind-protect
             (let ((entries (append (ticked-entries h2 60 1000) old)))
               ;; Splits, then a removal: both journal.
               (is (null (lhash-problems h2 entries)))
               (lhash-remove h2 (car (first entries)))
               (is (null (lhash-problems h2 (rest entries)))))
          (close-lhash h2))))))
