;;;; tests/commit-log-tests.lisp -- the commit log's files, without a
;;;; store: segments, records, the reader, the flush, and what fails
;;;; (GH #10077).  docs/superpowers/specs/
;;;; 2026-12-24-durable-commit-log-design.md, sections 4, 5 and 11.

(in-package #:graph-db/test)

(def-suite commit-log-suite
  :description "The commit log's files: append, read, cut, flush, stop."
  :in graph-db-suite)

(in-suite commit-log-suite)

(defun %lg-body (length)
  (let ((body (graph-db::make-byte-vector length)))
    (dotimes (i length body)
      (setf (aref body i) (random 256)))))

(defun %lg-call-with-directory (function)
  (let ((dir (make-temp-directory)))
    (unwind-protect (funcall function dir)
      (uiop:delete-directory-tree dir :validate t
                                      :if-does-not-exist :ignore))))

(defmacro %lg-with-directory ((dir) &body body)
  `(%lg-call-with-directory (lambda (,dir) ,@body)))

(defun %lg-append (log id body)
  (graph-db::commit-log-append log id body (graph-db::crc32c body)))

(defun %lg-records (log &key (above 0))
  "The records of LOG above ABOVE, each (id . body), in order."
  (let ((records '()))
    (graph-db::map-commit-log
     (lambda (id kind body)
       (declare (ignore kind))
       (push (cons id body) records))
     log :above above)
    (nreverse records)))

(defun %lg-ids (log &key (above 0))
  (mapcar #'car (%lg-records log :above above)))

(defun %lg-files (dir)
  "The segments in DIR, the oldest first."
  (sort (directory (merge-pathnames "*.vgl" dir)) #'string<
        :key #'file-namestring))

(defun %lg-fill (dir records)
  "Append RECORDS, each (id . body), to the log in DIR, and close it."
  (let ((log (graph-db::open-commit-log dir)))
    (loop for (id . body) in records do (%lg-append log id body))
    (graph-db::close-commit-log log)))

(defun %lg-some (ids &optional (most 40))
  (loop for id in ids collect (cons id (%lg-body (random most)))))

(defun %lg-read (dir &rest keys)
  "Open the log in DIR, read it, close it.  => its records."
  (let ((log (apply #'graph-db::open-commit-log dir keys)))
    (unwind-protect (%lg-records log)
      (graph-db::close-commit-log log))))

(defun %lg-copy (from)
  "A copy of the log's directory FROM, beside it.  => the copy."
  (let ((to (make-temp-directory)))
    (dolist (file (uiop:directory-files from) to)
      (uiop:copy-file file (merge-pathnames (file-namestring file) to)))))

(defun %lg-size (file)
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (file-length in)))

(defun %lg-same (records others)
  (and (= (length records) (length others))
       (every (lambda (a b)
                (and (= (car a) (car b)) (equalp (cdr a) (cdr b))))
              records others)))

;;; --- Segments, records, the reader ----------------------------------------

(test the-log-reads-what-was-appended
  (%lg-with-directory (dir)
    (let ((records (loop for id = 3 then (+ id 1 (random 4))
                         repeat 50
                         collect (cons id (%lg-body (random 3001)))))
          (log (graph-db::open-commit-log dir))
          (positions '()))
      (is (zerop (graph-db::commit-log-highest-id log)))
      (loop for (id . body) in records
            do (push (%lg-append log id body) positions))
      (is (apply #'> positions))
      (is (= (first positions) (graph-db::commit-log-position log)))
      (is (%lg-same records (%lg-records log)))
      (graph-db::close-commit-log log)
      ;; A second close does nothing.
      (finishes (graph-db::close-commit-log log))
      (setf log (graph-db::open-commit-log dir))
      (unwind-protect
           (let ((tenth (car (nth 9 records))))
             (is (%lg-same records (%lg-records log)))
             (is (%lg-same (nthcdr 10 records)
                           (%lg-records log :above tenth)))
             (is (= (car (first (last records)))
                    (graph-db::commit-log-highest-id log)))
             (is (= (loop for (nil . body) in (nthcdr 10 records)
                          sum (+ 21 (length body)))
                    (graph-db::commit-log-octets-above log tenth)))
             ;; Ids only rise.
             (signals error (%lg-append log tenth (%lg-body 3))))
        (graph-db::close-commit-log log)))))

(defun %lg-ends (records)
  "Where each of RECORDS ends in a segment that holds them alone."
  (let ((end 40))
    (loop for (nil . body) in records
          collect (incf end (+ 21 (length body))))))

(defun %lg-opens-cut-p (dir file octets whole records)
  "Does a copy of DIR, with OCTETS as its FILE, open with the first WHOLE
of RECORDS and no other, FILE cut to their end?"
  (let* ((copy (%lg-copy dir))
         (place (merge-pathnames (file-namestring file) copy)))
    (unwind-protect
         (progn
           (%lg-write octets place)
           (and (%lg-same (subseq records 0 whole) (%lg-read copy))
                (= (nth (1- whole) (%lg-ends records))
                   (with-open-file (in place
                                       :element-type '(unsigned-byte 8))
                     (file-length in)))))
      (uiop:delete-directory-tree copy :validate t))))

(defun %lg-write (octets file)
  (with-open-file (out file :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

(test the-log-is-cut-at-its-first-record-that-is-not-whole
  (%lg-with-directory (dir)
    (let ((records (%lg-some (loop for id from 1 to 13 collect id) 30)))
      (%lg-fill dir records)
      (let* ((file (first (%lg-files dir)))
             (octets (%rl-octets file))
             (ends (%lg-ends records))
             (wrong '()))
        (is (= (length octets) (nth 12 ends)))
        ;; Every length from the start of the third last record on.
        (loop for length from (nth 9 ends) below (length octets)
              for whole = (count-if (lambda (end) (<= end length)) ends)
              unless (%lg-opens-cut-p dir file (subseq octets 0 length)
                                      whole records)
                do (push length wrong))
        (is (null wrong) "cut to each of ~S octets" wrong)
        ;; One octet changed, anywhere in one of the last three.
        (setf wrong '())
        (loop for at from (nth 9 ends) below (length octets)
              for whole = (count-if (lambda (end) (<= end at)) ends)
              for changed = (copy-seq octets)
              do (setf (aref changed at) (logxor 1 (aref changed at)))
                 (unless (%lg-opens-cut-p dir file changed whole records)
                   (push at wrong)))
        (is (null wrong) "octet ~S changed" wrong)))))

(defun %lg-two-segments (dir)
  "Records 1 to 3 in one segment of DIR and 4 and 5 in the next.  => the
records."
  (let ((first (%lg-some '(1 2 3))) (second (%lg-some '(4 5))))
    (%lg-fill dir first)
    (%lg-fill dir second)
    (append first second)))

(test a-damaged-earlier-segment-refuses
  (%lg-with-directory (dir)
    (let* ((records (%lg-two-segments dir))
           (files (%lg-files dir))
           (octets (%rl-octets (first files))))
      (is (= 2 (length files)))
      (is (%lg-same records (%lg-read dir)))
      ;; In the second record's body, or its head when that is empty.
      (let ((at (1- (second (%lg-ends records)))))
        (setf (aref octets at) (logxor 1 (aref octets at))))
      (%lg-write octets (first files))
      (handler-case (progn (%lg-read dir) (fail "it opened"))
        (graph-db:commit-log-damaged-error (c)
          (is (equal (file-namestring (first files))
                     (file-namestring
                      (graph-db::commit-log-damaged-file c)))))))))

(test nothing-is-read-beyond-the-end-a-successor-names
  (%lg-with-directory (dir)
    (let* ((records (%lg-two-segments dir))
           (file (first (%lg-files dir)))
           (octets (%rl-octets file))
           (ends (%lg-ends records)))
      ;; Its third record once more, whole, and then a piece of one.
      (%lg-write
       (concatenate '(vector (unsigned-byte 8)) octets
                    (subseq octets (second ends) (third ends))
                    (subseq octets 40 50))
       file)
      (is (%lg-same records (%lg-read dir))))))

(test a-missing-segment-refuses
  "Of the same length as the one before it: only its number tells."
  (%lg-with-directory (dir)
    (flet ((fill (&rest ids)
             (%lg-fill dir (loop for id in ids
                                 collect (cons id (%lg-body 10))))))
      (fill 1 2)
      (fill 3 4)
      (fill 5))
    (let ((files (%lg-files dir)))
      (is (= 3 (length files)))
      (is (= (%lg-size (first files)) (%lg-size (second files))))
      (delete-file (second files))
      (signals graph-db:commit-log-damaged-error (%lg-read dir)))))

(test an-open-begins-a-segment-and-an-empty-one-is-used-again
  (%lg-with-directory (dir)
    (dotimes (i 3) (%lg-read dir))
    (is (= 1 (length (%lg-files dir))))
    (%lg-fill dir (%lg-some '(7)))
    (is (= 1 (length (%lg-files dir))))
    (dotimes (i 3) (%lg-read dir))
    (is (= 2 (length (%lg-files dir))))
    (is (equal '(7) (mapcar #'car (%lg-read dir))))))

(test a-segment-whose-header-is-not-whole-is-made-again
  "A kill while the open made it."
  (%lg-with-directory (dir)
    (let ((records (%lg-some '(1 2))))
      (%lg-fill dir records)
      (%lg-read dir)
      (let ((files (%lg-files dir)))
        (is (= 2 (length files)))
        (%lg-write (subseq (%rl-octets (second files)) 0 10)
                             (second files)))
      (is (%lg-same records (%lg-read dir)))
      (let ((more (%lg-some '(3))))
        (%lg-fill dir more)
        (is (%lg-same (append records more) (%lg-read dir)))))))

(test a-record-larger-than-a-segment-is-one-record
  (%lg-with-directory (dir)
    (let* ((graph-db::*log-segment-size* 4096)
           (records (list (cons 1 (%lg-body 100))
                          (cons 2 (%lg-body 10000))
                          (cons 3 (%lg-body 100))
                          (cons 4 (%lg-body 5000))
                          (cons 5 (%lg-body 0))))
           (log (graph-db::open-commit-log dir)))
      (loop for (id . body) in records do (%lg-append log id body))
      (is (%lg-same records (%lg-records log)))
      (graph-db::close-commit-log log)
      ;; 1 and 2; 3 and 4; 5.
      (is (= 3 (length (%lg-files dir))))
      (is (%lg-same records (%lg-read dir))))))

(test segments-below-the-mark-go-but-the-last
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(1 2)))
    (%lg-fill dir (%lg-some '(3 4)))
    (%lg-fill dir (%lg-some '(5 6)))
    (is (= 3 (length (%lg-files dir))))
    ;; The second holds 4: it stays, and so does all after it.
    (is (equal '(3 4 5 6) (mapcar #'car (%lg-read dir :mark 3))))
    ;; The open's new segment is the last now.
    (is (= 3 (length (%lg-files dir))))
    (is (equal '(5 6) (mapcar #'car (%lg-read dir :mark 4))))
    (is (null (%lg-read dir :mark 6)))
    (is (= 1 (length (%lg-files dir))))
    ;; A close retires too.
    (%lg-fill dir (%lg-some '(7)))
    (let ((log (graph-db::open-commit-log dir)))
      (%lg-append log 8 (%lg-body 5))
      (graph-db::close-commit-log log :mark 7))
    (is (equal '(8) (mapcar #'car (%lg-read dir))))))

(test a-log-in-doubt-does-not-open
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(1)))
    (with-open-file (out (merge-pathnames "log-in-doubt" dir)
                         :direction :output)
      (declare (ignorable out)))
    (signals graph-db:log-behind-data-error
      (graph-db::open-commit-log dir))))
