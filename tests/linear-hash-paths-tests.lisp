;;;; The linear hash's paths the main suite never took (GH #604): the
;;;; key comparisons, the files' growth, misses and updates (#613),
;;;; errors that must reach the caller, and refusals at make and at
;;;; open (#612).

(in-package #:graph-db/test)

(in-suite linear-hash-suite)

(defconstant +lp-mib+ (* 1024 1024))

(defun %lp-poke (dir file offset byte)
  "Write BYTE at OFFSET of the table file FILE under DIR."
  (with-open-file (s (merge-pathnames file dir) :direction :io
                                                :if-exists :overwrite
                                                :element-type
                                                '(unsigned-byte 8))
    (file-position s offset)
    (write-byte byte s)))

(defun %lp-peek (dir file offset)
  (with-open-file (s (merge-pathnames file dir)
                     :element-type '(unsigned-byte 8))
    (file-position s offset)
    (read-byte s)))

(defun %lp-poke-u64 (dir file offset n)
  (dotimes (i 8)
    (%lp-poke dir file (+ offset i) (ldb (byte 8 (* 8 i)) n))))

(defun %lp-error-text (thunk)
  "The text of the error THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (error (c) (princ-to-string c))))

(defun %lp-fd-count ()
  "This process's open fds, as %OH-FD-COUNT counts them (Linux)."
  (length (directory "/proc/self/fd/*"
                     #+ccl :follow-links #-ccl :resolve-symlinks
                     nil)))

(defun %lp-bucket-keys (h bucket n &key (level 0))
  "N keys, each an LHASH-TEST-KEY, that H puts in BUCKET at LEVEL."
  (loop for i from 0
        for k = (lhash-test-key i)
        when (= bucket (graph-db::hash0 h level k))
          collect k into keys
        until (= n (length keys))
        finally (return keys)))

(defun %lp-chain (h bucket)
  "BUCKET's overflow pointer in H's table: 0 when it has none."
  (graph-db::read-overflow-offset h (graph-db::%lhash-table h)
                                  (graph-db::bucket-offset h bucket)))

(defun %lp-file-length (h slot)
  (graph-db::mapped-file-length
   (ecase slot
     (:table (graph-db::%lhash-table h))
     (:overflow (graph-db::%lhash-overflow h)))))

;;; The key comparisons.

(test uuid-array-equal-compares-each-pair-of-forms
  "Each pair of forms a key takes: true when the 16 bytes agree, false
when the last differs."
  (with-temp-directory (dir)
    (let* ((key (lhash-test-key 1))
           (other (copy-seq key))
           (mf (graph-db::mmap-file (merge-pathnames "keys.dat" dir)
                                    :size 4096)))
      (setf (aref other 15) (logxor 1 (aref other 15)))
      (unwind-protect
           (flet ((at (offset bytes)
                    (dotimes (i 16)
                      (graph-db::set-byte mf (+ offset i) (aref bytes i)))
                    (graph-db::make-mpointer :mmap mf :loc offset))
                  (agree (x y &rest offsets)
                    (apply #'graph-db::uuid-array-equal x y offsets)))
             (let ((p (at 100 key)) (q (at 200 key)) (r (at 300 other))
                   (sv (coerce key 'simple-vector))
                   (sv-other (coerce other 'simple-vector)))
               (is-true (agree sv (copy-seq sv)))
               (is-false (agree sv sv-other))
               (is-true (agree key q))
               (is-false (agree other q))
               (is-true (agree p key))
               (is-false (agree p other))
               (is-true (agree p q))
               (is-false (agree p r))
               (is-true (agree mf key 100))
               (is-false (agree mf other 100))
               (is-true (agree mf mf 100 200))
               (is-false (agree mf mf 100 300))))
        (graph-db::munmap-file mf)))))

;;; Make.

(test making-a-table-where-one-is-is-refused
  "Any one of a table's three files refuses a make over it, and the
table there keeps its entries."
  (with-temp-directory (dir)
    (let ((h (make-lhash :location dir :buckets 4))
          (k (lhash-test-key 1)))
      (lhash-insert h k 7)
      (close-lhash h)
      (is (search "already exists"
                  (%lp-error-text (lambda () (make-lhash :location dir)))))
      (let ((h2 (open-lhash dir)))
        (unwind-protect (is (eql 7 (lhash-get h2 k)))
          (close-lhash h2)))))
  (dolist (file '("config.dat" "table.dat" "overflow.dat"))
    (with-temp-directory (dir)
      (with-open-file (s (merge-pathnames file dir) :direction :output))
      (is (search "already exists"
                  (%lp-error-text (lambda () (make-lhash :location dir))))
          "~A alone does not refuse a make" file))))

(test a-table-made-past-1000-mib-maps-all-its-buckets
  "Over 1000 MiB of buckets at make: table.dat is made long enough for
them all, and a bucket past 1000 MiB keeps its entry.  The file is
sparse."
  (with-temp-directory (dir)
    (let* ((n (/ (* 2000 +lp-mib+) 32))
           (h (make-lhash :location dir :buckets n :bucket-size 1))
           (k (loop for i from 0
                    for k = (lhash-test-key i)
                    when (> (graph-db::bucket-offset
                             h (graph-db::hash h 0 k))
                            (* 1000 +lp-mib+))
                      return k)))
      (unwind-protect
           (progn
             (is (<= (1+ (* 32 n)) (%lp-file-length h :table)))
             (lhash-insert h k 7)
             (is (eql 7 (lhash-get h k))))
        (close-lhash h))
      (let ((h2 (open-lhash dir)))
        (unwind-protect (is (eql 7 (lhash-get h2 k)))
          (close-lhash h2))))))

;;; Growth.

(test a-split-past-the-end-of-table-dat-lengthens-it
  "A table of buckets of one entry, 32 bytes each, made just short of
table.dat's 1000 MiB: the first split's image bucket lies past its end,
so the split lengthens the file first, and every entry survives."
  (with-temp-directory (dir)
    (let* ((n (1- (/ (* 1000 +lp-mib+) 32)))
           (h (make-lhash :location dir :buckets n :bucket-size 1))
           (entries '()))
      (unwind-protect
           (progn
             (is (= (* 1000 +lp-mib+) (%lp-file-length h :table)))
             (loop for i from 0 below 100000
                   for k = (lhash-test-key i)
                   do (push (cons k i) entries)
                      (lhash-insert h k i)
                   until (plusp (graph-db::%lhash-next-split h)))
             (is (= 1 (graph-db::%lhash-next-split h)))
             (is (> (%lp-file-length h :table) (* 1000 +lp-mib+)))
             (is (every (lambda (e) (eql (cdr e) (lhash-get h (car e))))
                        entries)))
        (close-lhash h))
      (let ((h2 (open-lhash dir)))
        (unwind-protect
             (is (every (lambda (e) (eql (cdr e) (lhash-get h2 (car e))))
                        entries))
          (close-lhash h2))))))

(test an-overflow-bucket-past-the-end-of-overflow-dat-lengthens-it
  "overflow.dat starts at 1000 MiB, more than a test can fill, so its
next-bucket pointer is set where a table that had used it would have
it: the next bucket lies past the file's end, and acquiring it
lengthens the file."
  (with-temp-directory (dir)
    (let* ((h (make-lhash :location dir :buckets 1 :bucket-size 2))
           (bytes (graph-db::%lhash-bucket-bytes h))
           (end (%lp-file-length h :overflow))
           (entries (loop for i below 8
                          collect (cons (lhash-test-key i) i))))
      (unwind-protect
           (progn
             (graph-db::set-lhash-next-overflow-pointer
              h (- end bytes (floor bytes 2)))
             (loop for (k . v) in entries do (lhash-insert h k v))
             (is (> (%lp-file-length h :overflow) end))
             (is (every (lambda (e) (eql (cdr e) (lhash-get h (car e))))
                        entries)))
        (close-lhash h))
      (let ((h2 (open-lhash dir)))
        (unwind-protect
             (is (every (lambda (e) (eql (cdr e) (lhash-get h2 (car e))))
                        entries))
          (close-lhash h2))))))

;;; Reads and updates.

(test a-miss-in-a-full-bucket-without-overflow-is-nil
  (with-temp-lhash (h :buckets 4 :bucket-size 2)
    (destructuring-bind (a b absent) (%lp-bucket-keys h 0 3)
      (lhash-insert h a 1)
      (lhash-insert h b 2)
      (is (zerop (%lp-chain h 0)))
      (is (null (lhash-get h absent)))
      (is (eql 1 (lhash-get h a)))
      (is (eql 2 (lhash-get h b))))))

(test a-custom-update-of-a-missing-key-is-refused
  (with-temp-lhash (h :buckets 4)
    (let ((called nil))
      (lhash-insert h (lhash-test-key 1) 1)
      (signals nonexistent-key-error
        (graph-db::lhash-custom-update
         h (lambda (file offset)
             (declare (ignore file offset))
             (setf called t))
         (lhash-test-key 2)))
      (is-false called))))

(test an-update-reaches-a-key-in-an-overflow-bucket
  "Three keys of one bucket at level 1, in buckets of two: after the
split, the third lives in the bucket's overflow.  Both forms of update
reach it, and a key in the bucket itself (GH #613's twins)."
  (with-temp-lhash (h :buckets 1 :bucket-size 2)
    (let ((keys (%lp-bucket-keys h 0 3 :level 1)))
      (loop for k in keys for v from 1 do (lhash-insert h k v))
      (is (= 1 (graph-db::%lhash-level h)))
      (let* ((pairs (graph-db::read-bucket
                     h (graph-db::%lhash-table h)
                     (graph-db::bucket-offset h 0)))
             (deep (car (third pairs)))
             (near (car (first pairs))))
        (flet ((custom (key value)
                 (graph-db::lhash-custom-update
                  h (lambda (file offset)
                      (graph-db::serialize-uint64 file value offset))
                  key)))
          (is (= 3 (length pairs)))
          (is (plusp (%lp-chain h 0)))
          (lhash-update h deep 30)
          (is (eql 30 (lhash-get h deep)))
          (custom deep 31)
          (is (eql 31 (lhash-get h deep)))
          (custom near 10)
          (is (eql 10 (lhash-get h near)))
          (is (= 3 (read-lhash-count h))))))))

(test a-failed-update-writes-nothing
  "GH #613: an update of a key that is not there, in a full bucket with
no overflow, chained a new overflow bucket before it failed."
  (dolist (how '(:update :custom-update))
    (with-temp-lhash (h :buckets 4 :bucket-size 2)
      (destructuring-bind (a b absent) (%lp-bucket-keys h 0 3)
        (lhash-insert h a 1)
        (lhash-insert h b 2)
        (let ((pointer (graph-db::read-lhash-next-overflow-pointer h)))
          (signals nonexistent-key-error
            (ecase how
              (:update (lhash-update h absent 3))
              (:custom-update
               (graph-db::lhash-custom-update
                h (lambda (file offset) (declare (ignore file offset)))
                absent))))
          (is (= pointer (graph-db::read-lhash-next-overflow-pointer h))
              "a failed ~A acquired an overflow bucket" how)
          (is (zerop (%lp-chain h 0))
              "a failed ~A chained an overflow bucket" how))))))

(defun %lp-unreadable-value (file offset)
  (declare (ignore file offset))
  (error "lp: unreadable"))

(test an-error-in-a-split-a-removal-or-a-read-reaches-the-caller
  "As itself, and a split or a removal stopped by one is undone: #543
stops them with a throw, this with an error."
  (flet ((stop-once ()
           (let ((fired nil))
             (lambda ()
               (unless fired
                 (setf fired t)
                 (error "lp: stop"))))))
    (with-temp-directory (dir)
      (let ((h (make-ticking-lhash dir 2))
            (entries '()))
        (unwind-protect
             (progn
               (is (search "lp: stop"
                           (or (%lp-error-text
                                (lambda ()
                                  (let ((*lhash-tick* (stop-once)))
                                    (dotimes (i 40)
                                      (let ((k (lhash-test-key i)))
                                        (push (cons k i) entries)
                                        (lhash-insert h k i))))))
                               "")))
               (is (null (lhash-problems h entries)))
               (is (= (length entries) (read-lhash-count h))))
          (close-lhash h))))
    (with-temp-directory (dir)
      (let* ((h (make-ticking-lhash dir 1))
             (entries (ticked-entries h 40))
             (victim (fullest-bucket-entry h entries)))
        (unwind-protect
             (progn
               (is (search "lp: stop"
                           (or (%lp-error-text
                                (lambda ()
                                  (let ((*lhash-tick* (stop-once)))
                                    (lhash-remove h (car victim)))))
                               "")))
               (is (null (lhash-problems h entries)))
               (is (= (length entries) (read-lhash-count h))))
          (close-lhash h)))))
  (with-temp-lhash (h :buckets 4 :value-deserializer '%lp-unreadable-value)
    (lhash-insert h (lhash-test-key 1) 1)
    (is (search "lp: unreadable"
                (or (%lp-error-text
                     (lambda () (lhash-get h (lhash-test-key 1))))
                    "")))))

(test map-lhash-collects-what-its-function-returns
  (with-temp-lhash (h :buckets 4)
    (loop for i below 20 do (lhash-insert h (lhash-test-key i) i))
    (let ((got (map-lhash #'cdr h :collect-p t)))
      (is (equal (loop for i below 20 collect i) (sort got #'<))))))

;;; Open: a table it cannot trust is refused, by name (GH #612).

(test an-open-refuses-a-damaged-table-by-name
  (flet ((made (dir)
           (let ((h (make-lhash :location dir :buckets 4)))
             (lhash-insert h (lhash-test-key 1) 7)
             (close-lhash h)))
         (opens (dir)
           (let ((h (open-lhash dir)))
             (unwind-protect (eql 7 (lhash-get h (lhash-test-key 1)))
               (close-lhash h)))))
    (dolist (file '("table.dat" "config.dat" "overflow.dat"))
      (with-temp-directory (dir)
        (made dir)
        (let ((magic (%lp-peek dir file 0))
              (fds (%lp-fd-count)))
          (declare (ignorable fds))
          (%lp-poke dir file 0 0)
          (dotimes (i 5)
            (is (search file (or (%lp-error-text
                                  (lambda () (open-lhash dir)))
                                 ""))
                "a wrong magic byte in ~A is not refused by name" file))
          #+linux (is (<= (%lp-fd-count) fds))
          (%lp-poke dir file 0 magic)
          (is-true (opens dir)))))
    ;; An armed journal naming bytes past table.dat's end (GH #543):
    ;; refused, and left armed: an open that refuses writes nothing.
    (with-temp-directory (dir)
      (made dir)
      (let ((at (+ graph-db::+lhash-journal-offset+
                   graph-db::+lhash-journal-header-bytes+)))
        (%lp-poke-u64 dir "config.dat"
                      (1+ graph-db::+lhash-journal-offset+) 1)
        (%lp-poke dir "config.dat" at 0)
        (%lp-poke-u64 dir "config.dat" (+ at 1) (* 2000 +lp-mib+))
        (%lp-poke-u64 dir "config.dat" (+ at 9) 16)
        (%lp-poke dir "config.dat" graph-db::+lhash-journal-offset+ 1))
      (is (search "journal"
                  (or (%lp-error-text (lambda () (open-lhash dir))) "")))
      (is (= 1 (%lp-peek dir "config.dat"
                         graph-db::+lhash-journal-offset+)))
      (%lp-poke dir "config.dat" graph-db::+lhash-journal-offset+ 0)
      (is-true (opens dir)))
    (with-temp-directory (dir)
      (made dir)
      (delete-file (merge-pathnames "table.dat" dir))
      (is (search "table.dat"
                  (or (%lp-error-text (lambda () (open-lhash dir)))
                      ""))))))

(test an-open-graph-refuses-a-damaged-table-and-writes-nothing
  "Each of a graph's five tables: the open names table.dat, leaves no
.dirty and no registered graph, and opens once the byte is put back."
  (dolist (table '("vertex" "edge" "ve-index-in" "ve-index-out"
                   "vev-index"))
    (with-temp-directory (dir)
      (let* ((path (namestring dir))
             (sub (format nil "~A/~A/" path table)))
        (close-graph (make-graph :lp-graph path :buffer-pool-size 1000)
                     :snapshot-p nil)
        (%lp-poke sub "table.dat" 0 0)
        (let ((got (handler-case
                       (open-graph :lp-graph path :buffer-pool-size 1000)
                     (error (c) (princ-to-string c)))))
          (unless (stringp got)
            (ignore-errors (close-graph got :snapshot-p nil)))
          (is-true (and (stringp got) (search "table.dat" got))
                   "a damaged ~A table is not refused by name: ~A"
                   table got))
        (is (null (probe-file (format nil "~A/.dirty" path)))
            "a refused open left .dirty (~A)" table)
        (is (null (graph-db:lookup-graph :lp-graph)))
        (%lp-poke sub "table.dat" 0 graph-db::+lhash-magic-byte+)
        (let ((g (open-graph :lp-graph path :buffer-pool-size 1000)))
          (close-graph g :snapshot-p nil))))
    (collect-garbage)))
