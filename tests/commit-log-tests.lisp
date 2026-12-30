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

(defun %lg-cut-everywhere (records)
  "A log of RECORDS, thirteen, cut at each octet of its last three, and
with each of their octets changed: does it open at the record before?"
  (%lg-with-directory (dir)
    (progn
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

(test the-log-is-cut-at-its-first-record-that-is-not-whole
  (%lg-cut-everywhere (%lg-some (loop for id from 1 to 13 collect id) 30)))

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
    (flet ((put (&rest ids)
             (%lg-fill dir (loop for id in ids
                                 collect (cons id (%lg-body 10))))))
      (put 1 2)
      (put 3 4)
      (put 5))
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

;;; Another program with a segment open, a virus scanner or a backup: only
;;; Windows refuses what the log does then (GH #10091).

#+win32
(defun %lg-hold-for-a-moment (file share)
  "Hold FILE, as %W32-HOLD does with SHARE, for 0.3 s.  => the thread that
lets it go."
  (let ((handle (%w32-hold file share)))
    (assert (/= -1 handle))
    (bt:make-thread (lambda ()
                      (sleep 0.3)
                      (graph-db::%posix-close handle)))))

#+win32
(test w32-an-open-waits-for-a-segment-in-use
  (%lg-with-directory (dir)
    (let ((records (%lg-some '(1 2 3))))
      (%lg-fill dir (subseq records 0 2))
      (%lg-fill dir (subseq records 2))
      (dolist (file (%lg-files dir))
        (let ((thread (%lg-hold-for-a-moment file 0)))
          (is (%lg-same records (%lg-read dir)) "~A" file)
          (bt:join-thread thread))))))

#+win32
(test w32-a-new-segment-in-use-is-waited-for
  "Held as soon as it is written, before the log opens it to go on there."
  (%lg-with-directory (dir)
    (let* ((graph-db::*log-segment-size* 100)
           ;; Of 61 octets each: the third begins a segment.
           (records (loop for id from 1 to 3
                          collect (cons id (%lg-body 40))))
           (log (graph-db::open-commit-log dir))
           (threads '()))
      (unwind-protect
           (%af-call-swapping
            'graph-db::%posix-fsync-directory
            (lambda (old)
              (lambda (path)
                (push (%lg-hold-for-a-moment
                       (first (last (%lg-files dir))) 1)
                      threads)
                (funcall old path)))
            (lambda ()
              (loop for (id . body) in records
                    do (finishes (%lg-append log id body)))))
        (mapc #'bt:join-thread threads)
        (graph-db::close-commit-log log))
      (is (plusp (length threads)))
      (is (%lg-same records (%lg-read dir))))))

#+win32
(test w32-a-segment-made-again-while-in-use-is-waited-for
  "One of its name is there, from a commit that was refused."
  (%lg-with-directory (dir)
    (let* ((graph-db::*log-segment-size* 100)
           (log (graph-db::open-commit-log dir))
           (file (graph-db::%log-segment-path dir 2)))
      (%lg-append log 1 (%lg-body 100))
      (%lg-write (%lg-body 40) file)
      (let ((thread (%lg-hold-for-a-moment file 1)))
        (finishes (%lg-append log 2 (%lg-body 10)))
        (bt:join-thread thread))
      (graph-db::close-commit-log log)
      (is (equal '(1 2) (mapcar #'car (%lg-read dir)))))))

#+win32
(test w32-an-old-segment-in-use-goes-later
  "Neither an open nor a close fails on it, and what follows it stays too.
One whose holder lets others delete it is gone at once: the next open does
not meet it."
  (loop for (share files ids) in '((3 3 (1 2 3 4)) (7 1 ()))
        do (%lg-with-directory (dir)
             (%lg-fill dir (%lg-some '(1 2)))
             (%lg-fill dir (%lg-some '(3 4)))
             (%lg-read dir)             ; the last one is always kept
             (let ((handle (%w32-hold (first (%lg-files dir)) share)))
               (is (/= -1 handle))
               (unwind-protect
                    (progn
                      (graph-db::close-commit-log
                       (graph-db::open-commit-log dir) :mark 4)
                      (is (= files (length (%lg-files dir)))
                          "~D segments after a close, share ~D"
                          (length (%lg-files dir)) share)
                      (is (equal ids (mapcar #'car (%lg-read dir :mark 4))))
                      (is (= files (length (%lg-files dir)))
                          "~D segments after an open, share ~D"
                          (length (%lg-files dir)) share))
                 (graph-db::%posix-close handle)))
             (is (null (%lg-read dir :mark 4)))
             (is (= 1 (length (%lg-files dir))) "share ~D" share))))

(test a-log-in-doubt-does-not-open
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(1)))
    (with-open-file (out (merge-pathnames "log-in-doubt" dir)
                         :direction :output)
      (declare (ignorable out)))
    (signals graph-db:log-behind-data-error
      (graph-db::open-commit-log dir))))

;;; --- The flush, and what fails --------------------------------------------

(defvar *lg-appends* (bt:make-lock "commit-log tests' appends")
  "What the manager lock is to a store: one append at a time.")

(defun %lg-append-locked (log id body)
  (bt:with-lock-held (*lg-appends*) (%lg-append log id body)))

(defun %lg-append-next (log body)
  "Append BODY under the id after LOG's highest.  The id is taken and
the record appended in one hold, as a store does: threads that bring
their own ids can come in another order, which the log refuses
\(GH #10096)."
  (bt:with-lock-held (*lg-appends*)
    (%lg-append log (1+ (graph-db::commit-log-highest-id log)) body)))

(defun %lg-call-with-flushes (during function)
  "Call FUNCTION while each %POSIX-FDATASYNC first calls DURING with its
descriptor: that may wait, or signal.  => how many there were."
  (let ((calls 0) (lock (bt:make-lock)))
    (%af-call-swapping
     'graph-db::%posix-fdatasync
     (lambda (old)
       (lambda (fd)
         (bt:with-lock-held (lock) (incf calls))
         (funcall during fd)
         (funcall old fd)))
     function)
    calls))

(defvar *lg-thread-error* nil
  "The last error that ended a thread of %LG-THREAD.")

(defun %lg-thread (function)
  "Call FUNCTION in a thread of its own, whose error ends only it."
  (bt:make-thread (lambda ()
                    (handler-case (funcall function)
                      (error (c) (setf *lg-thread-error* c))))
                  :name "commit-log test"))

(define-condition lg-time-limit (error) ())

(defun %lg-wait-until (predicate &optional (seconds 30))
  (loop repeat (* seconds 200)
        until (funcall predicate)
        do (sleep 0.005)
        finally (return (funcall predicate))))

(defun %lg-not-durable-p (thunk)
  (handler-case (progn (funcall thunk) nil)
    (graph-db:commit-not-durable () t)))

(test a-flush-on-request-and-one-when-it-is-due
  (%lg-with-directory (dir)
    (let ((log (graph-db::open-commit-log dir)))
      (unwind-protect
           (progn
             (is (zerop (%lg-call-with-flushes
                         #'identity
                         (lambda ()
                           (graph-db::commit-log-flush-due log)))))
             (let ((position (%lg-append log 1 (%lg-body 10))))
               (is (= 1 (length (graph-db::commit-log-kept log))))
               (is (= 1 (%lg-call-with-flushes
                         #'identity
                         (lambda ()
                           (graph-db::commit-log-flush-due log)
                           (graph-db::commit-log-flush-due log)))))
               (is (= position (graph-db::commit-log-flushed log)))
               ;; Its octets are let go of.
               (is (null (graph-db::commit-log-kept log)))
               ;; Flushed already: no call.
               (is (zerop (%lg-call-with-flushes
                           #'identity
                           (lambda ()
                             (graph-db::commit-log-await log position))))))
             (let ((position (%lg-append log 2 (%lg-body 10))))
               (is (= 1 (%lg-call-with-flushes
                         #'identity
                         (lambda () (graph-db::commit-log-flush log)))))
               (is (= position (graph-db::commit-log-flushed log)))))
        (graph-db::close-commit-log log)))))

(test one-flush-serves-those-who-wait
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (gate (bt:make-semaphore))
           (inside 0)
           (appended 0)
           (back nil)
           (calls
             (%lg-call-with-flushes
              (lambda (fd)
                (declare (ignore fd))
                (when (= 1 (incf inside))
                  (bt:wait-on-semaphore gate :timeout 30)))
              (lambda ()
                (flet ((commit ()
                         (let ((position (%lg-append-next
                                          log (%lg-body 20))))
                           (bt:with-lock-held (*lg-appends*)
                             (incf appended))
                           (graph-db::commit-log-await log position))))
                  ;; One is in its flush; seven more append meanwhile.
                  (%lg-thread #'commit)
                  (is (%lg-wait-until (lambda () (= 1 inside))))
                  (%lg-thread
                   (lambda ()
                     (setf back (%tl-threads 7 (lambda (i)
                                                 (declare (ignore i))
                                                 (commit))))))
                  (is (%lg-wait-until (lambda () (= 8 appended))))
                  (sleep 0.1)
                  (bt:signal-semaphore gate)
                  (is (%lg-wait-until (lambda () back)))))))
           (position (graph-db::commit-log-position log)))
      ;; Two; a third when a waiter was between its look and its turn.
      (is (<= 2 calls 3))
      (is (= position (graph-db::commit-log-flushed log)))
      (graph-db::close-commit-log log)
      (is (equal '(1 2 3 4 5 6 7 8) (sort (mapcar #'car (%lg-read dir))
                                          #'<))))))

(test a-flush-counts-what-was-appended-when-it-began
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (gate (bt:make-semaphore))
           (inside 0)
           (first-back nil)
           (second nil)
           (flushed-between nil)
           (calls
             (%lg-call-with-flushes
              (lambda (fd)
                (declare (ignore fd))
                (when (= 1 (incf inside))
                  (bt:wait-on-semaphore gate :timeout 30)))
              (lambda ()
                (let ((first (%lg-append-locked log 1 (%lg-body 20))))
                  (%lg-thread
                   (lambda ()
                     (graph-db::commit-log-await log first)
                     (setf first-back t)))
                  (is (%lg-wait-until (lambda () (= 1 inside))))
                  (setf second (%lg-append-locked log 2 (%lg-body 20)))
                  (bt:signal-semaphore gate)
                  (is (%lg-wait-until (lambda () first-back)))
                  (setf flushed-between (graph-db::commit-log-flushed log))
                  (graph-db::commit-log-await log second))))))
      (is (< flushed-between second))
      (is (= 2 calls))
      (is (= second (graph-db::commit-log-flushed log)))
      (graph-db::close-commit-log log))))

(defun %lg-call-with-writes (during function)
  "Call FUNCTION while each %POSIX-PWRITE-OCTETS is (DURING old fd octets
offset)."
  (%af-call-swapping
   'graph-db::%posix-pwrite-octets
   (lambda (old)
     (lambda (fd octets offset) (funcall during old fd octets offset)))
   function))

(defun %lg-failing-write (how)
  "A DURING for %LG-CALL-WITH-WRITES whose first call fails: with :HALF of
its octets written, or, with :WHOLE, with all of the record, whose head
it lets through."
  (let ((calls 0))
    (lambda (old fd octets offset)
      (incf calls)
      (cond ((and (eq how :half) (= calls 1))
             (funcall old fd (subseq octets 0 (floor (length octets) 2))
                      offset)
             (error "no room"))
            ((and (eq how :whole) (= calls 2))
             (funcall old fd octets offset)
             (error "written, and failed"))
            (t (funcall old fd octets offset))))))

(test a-full-disk-refuses-and-leaves-the-log-as-it-was
  (%lg-with-directory (dir)
    (dolist (how '(:half :whole))
      (let* ((stopped nil)
             (log (graph-db::open-commit-log
                   dir :on-stop (lambda (c) (setf stopped c))))
             (id (1+ (graph-db::commit-log-highest-id log)))
             (file (first (last (%lg-files dir)))))
        (%lg-append log id (%lg-body 30))
        ;; The cut takes the segment's room with the record (GH #10090).
        (let ((end (graph-db::log-segment-end
                    (first (last (graph-db::commit-log-segments log)))))
              (position (graph-db::commit-log-position log))
              (flushes
                (%lg-call-with-flushes
                 #'identity
                 (lambda ()
                   (%lg-call-with-writes
                    (%lg-failing-write how)
                    (lambda ()
                      (signals graph-db:log-append-error
                        (%lg-append log (+ id 1) (%lg-body 30)))))))))
          (is (= end (%lg-size file)))
          (is (= position (graph-db::commit-log-position log)))
          ;; The cut is flushed before the commit is refused.
          (is (= 1 flushes))
          (is (null stopped))
          (is (null (graph-db::commit-log-stopped-p log))))
        ;; And on, with the id that was refused.
        (%lg-append log (+ id 1) (%lg-body 30))
        (graph-db::close-commit-log log)
        (is (equal (list id (+ id 1))
                   (last (mapcar #'car (%lg-read dir)) 2)))))))

(defun %lg-call-with-failing-cuts (function)
  (%af-call-swapping 'graph-db::%posix-ftruncate
                     (lambda (old)
                       (declare (ignore old))
                       (lambda (fd length)
                         (declare (ignore fd length))
                         (error "cannot be cut")))
                     function))

(test a-cut-that-fails-stops-the-log
  (dolist (how '(:half :whole))
    (%lg-with-directory (dir)
      (let* ((stops '())
             (log (graph-db::open-commit-log
                   dir :on-stop (lambda (c) (push c stops)))))
        (%lg-append log 1 (%lg-body 30))
        (%lg-call-with-failing-cuts
         (lambda ()
           (%lg-call-with-writes
            (%lg-failing-write how)
            (lambda ()
              (is (%lg-not-durable-p
                   (lambda () (%lg-append log 2 (%lg-body 30)))))))))
        (is (= 1 (length stops)))
        (is (graph-db::commit-log-stopped-p log))
        (signals graph-db:log-append-error
          (%lg-append log 3 (%lg-body 30)))
        (is (= 1 (length stops)))
        ;; What was appended before it is flushed all the same.
        (finishes (graph-db::commit-log-await
                   log (graph-db::commit-log-position log)))
        (graph-db::close-commit-log log)
        (is (not (probe-file (merge-pathnames "log-in-doubt" dir))))
        ;; The open applies the record if it is whole, and cuts it off.
        (is (equal (if (eq how :whole) '(1 2) '(1))
                   (mapcar #'car (%lg-read dir))))))))

(defun %lg-failing-flush-of (fds)
  "A DURING for %LG-CALL-WITH-FLUSHES that fails for the descriptors that
the function FDS gives, and counts those calls in its second value."
  (let ((calls (list 0)))
    (values (lambda (fd)
              (when (member fd (funcall fds))
                (incf (car calls))
                (error "the disk does not answer")))
            calls)))

(test a-flush-that-fails-stops-the-log-and-writes-a-new-segment
  (%lg-with-directory (dir)
    (let* ((stops '())
           (note (merge-pathnames "log-in-doubt" dir))
           (note-seen nil)
           (log (graph-db::open-commit-log
                 dir
                 :on-stop (lambda (c) (push c stops))
                 :with-lock (lambda (function)
                              (setf note-seen (probe-file note))
                              (bt:with-lock-held (*lg-appends*)
                                (funcall function)))))
           (old (list (graph-db::commit-log-flush-fd log)
                      (graph-db::commit-log-fd log)))
           (unsure 0)
           (positions (loop for id from 1 to 3
                            collect (%lg-append-locked log id
                                                       (%lg-body 30)))))
      (multiple-value-bind (during calls)
          (%lg-failing-flush-of (lambda () old))
        (%lg-call-with-flushes
         during
         (lambda ()
           (is (%tl-threads
                3 (lambda (i)
                    (handler-case (graph-db::commit-log-await
                                   log (nth i positions))
                      (graph-db:commit-not-durable (c)
                        ;; And it is told why.
                        (when (graph-db:commit-not-durable-cause c)
                          (bt:with-lock-held (*lg-appends*)
                            (incf unsure))))))))))
        ;; Not tried again on that descriptor.
        (is (= 1 (car calls))))
      (is (= 3 unsure))
      (is (= 1 (length stops)))
      (is (graph-db::commit-log-stopped-p log))
      (is (not (null note-seen)))
      (is (not (probe-file note)))
      (is (= 2 (length (%lg-files dir))))
      (signals graph-db:log-append-error
        (%lg-append-locked log 4 (%lg-body 30)))
      (graph-db::close-commit-log log)
      (is (equal '(1 2 3) (mapcar #'car (%lg-read dir)))))))

(test a-flush-that-fails-keeps-what-was-flushed-where-it-was
  "The new segment begins where the old one's flushed records end."
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (old (list (graph-db::commit-log-flush-fd log)))
           (records (%lg-some '(1 2 3 4))))
      (loop for (id . body) in (subseq records 0 2)
            do (%lg-append log id body))
      (graph-db::commit-log-flush log)
      (loop for (id . body) in (subseq records 2)
            do (%lg-append log id body))
      (%lg-call-with-flushes
       (%lg-failing-flush-of (lambda () old))
       (lambda ()
         (is (%lg-not-durable-p
              (lambda () (graph-db::commit-log-flush log))))))
      (graph-db::close-commit-log log)
      ;; The old segment still holds all four, and the room it had
      ;; (GH #10090); two are read from it, whatever the system kept of
      ;; the others.
      (let* ((files (%lg-files dir))
             (octets (%rl-octets (first files)))
             (ends (%lg-ends records)))
        (is (= 2 (length files)))
        (is (= graph-db::*log-room-first* (length octets)))
        (is (every #'zerop (subseq octets (fourth ends))))
        (is (loop for (nil . body) in records
                  for end in ends
                  always (equalp body
                                 (subseq octets (- end (length body)) end))))
        (fill octets 0 :start (second ends))
        (%lg-write octets (first files)))
      (is (%lg-same records (%lg-read dir))))))

(test a-new-segment-that-fails-leaves-the-log-in-doubt
  (%lg-with-directory (dir)
    (let* ((stops '())
           (log (graph-db::open-commit-log
                 dir :on-stop (lambda (c) (push c stops))))
           (position (%lg-append log 1 (%lg-body 30))))
      (%lg-call-with-flushes
       (lambda (fd) (declare (ignore fd)) (error "the disk is gone"))
       (lambda ()
         (is (%lg-not-durable-p
              (lambda () (graph-db::commit-log-await log position))))))
      (is (= 1 (length stops)))
      (is (probe-file (merge-pathnames "log-in-doubt" dir)))
      ;; No flush is tried again, by the store's thread or by a close.
      (is (zerop (%lg-call-with-flushes
                  #'identity
                  (lambda ()
                    (graph-db::commit-log-flush-due log)
                    (graph-db::close-commit-log log)))))
      (signals graph-db:log-behind-data-error
        (graph-db::open-commit-log dir)))))

(defun %lg-fail-the-first-flush (log position)
  "Wait for LOG to be flushed to POSITION, and have that flush alone fail."
  (let ((flushes 0))
    (%lg-call-with-flushes
     (lambda (fd)
       (declare (ignore fd))
       (when (= 1 (incf flushes)) (error "the flush failed")))
     (lambda ()
       (is (%lg-not-durable-p
            (lambda () (graph-db::commit-log-await log position))))))))

(test a-segment-that-is-written-needs-no-note
  "The unflushed records are on the disk again; that the stopped log cannot
open their segment, which a virus scanner has open on Windows, does not
make the store one whose log is behind (GH #10091)."
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (position (%lg-append log 1 (%lg-body 30))))
      (is-true
       (%lg-call-failing-once
        'graph-db::%posix-reopen
        (lambda (path flags)
          (declare (ignore path))
          (= flags graph-db::+o-rdwr+))
        (lambda () (%lg-fail-the-first-flush log position))))
      (is (not (probe-file (merge-pathnames "log-in-doubt" dir))))
      (graph-db::close-commit-log log)
      (is (equal '(1) (mapcar #'car (%lg-read dir)))))))

(test the-note-of-a-failed-flush-is-flushed-itself
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (position (%lg-append log 1 (%lg-body 30)))
           (flushed '()))
      (%af-call-swapping
       'graph-db::%posix-fsync-file
       (lambda (old)
         (lambda (path)
           (push (file-namestring path) flushed)
           (funcall old path)))
       (lambda () (%lg-fail-the-first-flush log position)))
      (graph-db::close-commit-log log)
      (is (equal '("log-in-doubt") flushed)))))

(test the-note-s-directory-is-flushed-whatever-the-note-s-flush-did
  "On POSIX that is what makes the note's name last."
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (position (%lg-append log 1 (%lg-body 30)))
           (calls '()))
      (%af-call-swapping
       'graph-db::%posix-fsync-directory
       (lambda (old)
         (lambda (path) (push :directory calls) (funcall old path)))
       (lambda ()
         (%af-call-swapping
          'graph-db::%posix-fsync-file
          (lambda (old)
            (declare (ignore old))
            (lambda (path)
              (declare (ignore path))
              (push :note calls)
              (error "the disk is gone")))
          (lambda () (%lg-fail-the-first-flush log position)))))
      (graph-db::close-commit-log log)
      ;; Then the new segment's directory, and the note's again.
      (is (equal '(:note :directory :directory :directory)
                 (reverse calls))))))

(test a-log-works-in-an-oddly-named-folder
  "A [ is a wildcard to Lisp and a ^ an escape on Windows (GH #10091)."
  (%lg-with-directory (top)
    (let* ((dir (graph-db::%native-directory
                 (concatenate 'string (graph-db::%native-path top)
                              "a^b [1]")))
           (graph-db::*log-segment-size* 100)
           (records (loop for id from 1 to 3
                          collect (cons id (%lg-body 40)))))
      (ensure-directories-exist dir)
      (let ((log (graph-db::open-commit-log dir)))
        (loop for (id . body) in records do (%lg-append log id body))
        (graph-db::close-commit-log log))
      (is (< 1 (length (%lg-files dir))))
      (is (%lg-same records (%lg-read dir))))))

(test a-waiter-that-leaves-holds-nobody-up
  "One thread is in the flush; another, waiting for it, is told to
leave.  The flush itself is not cut: it ends with the disk's answer."
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (gate (bt:make-semaphore))
           (inside 0)
           (left nil)
           (first (%lg-append log 1 (%lg-body 20)))
           (second nil)
           (waiter nil))
      (setf *lg-thread-error* nil)
      (%lg-call-with-flushes
       (lambda (fd)
         (declare (ignore fd))
         (when (= 1 (incf inside))
           (bt:wait-on-semaphore gate :timeout 30)))
       (lambda ()
         (%lg-thread (lambda () (graph-db::commit-log-await log first)))
         (is (%lg-wait-until (lambda () (= 1 inside))))
         (setf second (%lg-append log 2 (%lg-body 20))
               waiter (%lg-thread
                       (lambda ()
                         (handler-case
                             (graph-db::commit-log-await log second)
                           (lg-time-limit () (setf left t))))))
         (sleep 0.2)
         (bt:interrupt-thread waiter (lambda () (error 'lg-time-limit)))
         (is (%lg-wait-until (lambda () left) 5))
         (bt:signal-semaphore gate)
         ;; Nobody waits for its record now: the log's thread flushes.
         (is (%lg-wait-until
              (lambda () (= second (graph-db::commit-log-flushed log)))))))
      (is (null *lg-thread-error*))
      (is (null (graph-db::commit-log-stopped-p log)))
      (graph-db::close-commit-log log))))

(test one-stopped-log-leaves-another-alone
  (%lg-with-directory (dir)
    (%lg-with-directory (other-dir)
      (let* ((log (graph-db::open-commit-log dir))
             (other (graph-db::open-commit-log other-dir))
             (old (list (graph-db::commit-log-flush-fd log)))
             (position (%lg-append log 1 (%lg-body 20))))
        (%lg-call-with-flushes
         (%lg-failing-flush-of (lambda () old))
         (lambda ()
           (is (%lg-not-durable-p
                (lambda () (graph-db::commit-log-await log position))))
           (finishes (graph-db::commit-log-await
                      other (%lg-append other 1 (%lg-body 20))))))
        (is (graph-db::commit-log-stopped-p log))
        (is (null (graph-db::commit-log-stopped-p other)))
        (graph-db::close-commit-log log)
        (graph-db::close-commit-log other)
        (is (equal '(1) (mapcar #'car (%lg-read other-dir))))))))

(test an-open-flushes-the-log-it-found
  "A killed process leaves records that were never flushed."
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(1 2)))
    ;; This open begins a segment; the next finds it, and makes none.
    (%lg-read dir)
    (let ((log nil))
      (is (= 1 (%lg-call-with-flushes
                #'identity
                (lambda () (setf log (graph-db::open-commit-log dir))))))
      (graph-db::close-commit-log log))))

;;; --- From the review of the branch (GH #10077) -----------------------------

(defun %lg-call-failing-once (name failing-p function)
  "Call FUNCTION while the first call of the engine's NAME for which
FAILING-P, given its arguments, is true signals.  => true when one did."
  (let ((failed nil))
    (%af-call-swapping
     name
     (lambda (old)
       (lambda (&rest arguments)
         (when (and (not failed) (apply failing-p arguments))
           (setf failed t)
           (error "refused once"))
         (apply old arguments)))
     function)
    failed))

(test a-new-segment-that-cannot-be-made-refuses-the-commit
  "A full disk where the log was to go on in a new segment: the commit
is refused, the log goes on in the old one's place the next time, and no
store is left that will not open."
  (loop
    for (name failing-p)
      in `((graph-db::%posix-fsync-directory ,(constantly t))
           (graph-db::%posix-pwrite-octets ,(constantly t))
           (graph-db::%posix-open ,(constantly t))
           ;; It is made, and cannot be opened to go on there.
           (graph-db::%posix-reopen
            ,(lambda (path flags)
               (declare (ignore path))
               (= flags graph-db::+o-rdwr+))))
    do
    (%lg-with-directory (dir)
      (let* ((graph-db::*log-segment-size* 200)
             (stops '())
             (log (graph-db::open-commit-log
                   dir :on-stop (lambda (c) (push c stops)))))
        (%lg-append log 1 (%lg-body 300))
        (is-true
         (%lg-call-failing-once
          name failing-p
          (lambda ()
            (signals graph-db:log-append-error
              (%lg-append log 2 (%lg-body 10)))))
         "~A" name)
        (is (null stops) "~A" name)
        (is (null (graph-db::commit-log-stopped-p log)) "~A" name)
        ;; With room again, the same commit goes through, in a new
        ;; segment, and is flushed like any other.
        (let ((position (%lg-append log 2 (%lg-body 10))))
          (finishes (graph-db::commit-log-await log position)))
        (%lg-append log 3 (%lg-body 10))
        (is (null stops) "~A" name)
        (graph-db::close-commit-log log)
        (is (not (probe-file (merge-pathnames "log-in-doubt" dir))))
        (is (equal '(1 2 3) (mapcar #'car (%lg-read dir))) "~A" name)))))

(test a-relaxed-record-behind-a-flush-under-way-is-flushed-too
  "The log's own thread finds a flush under way that began before the
record: it waits for it and flushes."
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (gate (bt:make-semaphore))
           (inside 0)
           (first (%lg-append log 1 (%lg-body 20)))
           (second nil))
      (%lg-call-with-flushes
       (lambda (fd)
         (declare (ignore fd))
         (when (= 1 (incf inside))
           (bt:wait-on-semaphore gate :timeout 30)))
       (lambda ()
         (%lg-thread (lambda () (graph-db::commit-log-await log first)))
         (is (%lg-wait-until (lambda () (= 1 inside))))
         (setf second (%lg-append log 2 (%lg-body 20)))
         (graph-db::commit-log-flush-soon log)
         ;; Several intervals: the thread has looked by now.
         (sleep 0.3)
         (bt:signal-semaphore gate)
         (is (%lg-wait-until
              (lambda () (= second (graph-db::commit-log-flushed log)))
              20))))
      (graph-db::close-commit-log log))))

(test a-limit-does-not-cut-the-flush-itself
  "The thread that is in the flush is told to leave: it leaves once the
disk has answered, and the flush counts."
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (gate (bt:make-semaphore))
           (inside 0)
           (left nil)
           (position (%lg-append log 1 (%lg-body 20)))
           (flusher nil))
      (%lg-call-with-flushes
       (lambda (fd)
         (declare (ignore fd))
         (when (= 1 (incf inside))
           (bt:wait-on-semaphore gate :timeout 30)))
       (lambda ()
         (setf flusher
               (%lg-thread
                (lambda ()
                  (handler-case (graph-db::commit-log-await log position)
                    (lg-time-limit () (setf left t))))))
         (is (%lg-wait-until (lambda () (= 1 inside))))
         (bt:interrupt-thread flusher (lambda () (error 'lg-time-limit)))
         (sleep 0.5)
         (is (null left))
         (bt:signal-semaphore gate)
         (is (%lg-wait-until (lambda () (not (bt:thread-alive-p flusher)))))
         (is (= position (graph-db::commit-log-flushed log)))
         ;; And no flush is left claimed.
         (let ((next (%lg-append log 2 (%lg-body 20))))
           (is (%tl-threads 1 (lambda (i)
                                (declare (ignore i))
                                (graph-db::commit-log-await log next))
                            :timeout 10)))))
      (graph-db::close-commit-log log))))

(test a-last-segment-with-records-and-a-bad-header-is-damage
  "Only a header that was being written is made again."
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(1 2)))
    (let* ((file (first (%lg-files dir)))
           (octets (%rl-octets file)))
      (setf (aref octets 9) (logxor 1 (aref octets 9)))
      (%lg-write octets file)
      (signals graph-db:commit-log-damaged-error (%lg-read dir))
      (is (= (length octets) (%lg-size file))))))

(test a-flush-that-fails-at-the-open-leaves-the-log-in-doubt
  "What a killed process left unflushed may be gone: the next open must
not take the log for whole."
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(1 2)))
    (%lg-call-with-flushes
     (lambda (fd) (declare (ignore fd)) (error "the disk is gone"))
     (lambda ()
       (signals graph-db:log-behind-data-error
         (graph-db::open-commit-log dir))))
    (is (probe-file (merge-pathnames "log-in-doubt" dir)))
    (signals graph-db:log-behind-data-error
      (graph-db::open-commit-log dir))))

;;; --- What the coverage of the branch showed no test ran (GH #601) ---------

(defun %lg-call-failing-nth (name n function)
  "Call FUNCTION while call N of the engine's NAME, counted from 1 under
this, signals.  => true when it was reached."
  (let ((calls 0))
    (%lg-call-failing-once name (lambda (&rest arguments)
                                  (declare (ignore arguments))
                                  (= n (incf calls)))
                           function)))

(test a-new-segment-that-cannot-be-opened-refuses-the-commit
  "It is made, and then one of the log's two descriptors of it cannot be
had: the log goes on in the old one."
  (dolist (n '(2 3))
    (%lg-with-directory (dir)
      (let* ((graph-db::*log-segment-size* 200)
             (log (graph-db::open-commit-log dir)))
        (%lg-append log 1 (%lg-body 300))
        (is-true (%lg-call-failing-nth
                  'graph-db::%posix-open n
                  (lambda ()
                    (signals graph-db:log-append-error
                      (%lg-append log 2 (%lg-body 10)))))
                 "open ~D" n)
        (is (null (graph-db::commit-log-stopped-p log)))
        (let ((position (%lg-append log 2 (%lg-body 10))))
          (finishes (graph-db::commit-log-await log position)))
        (graph-db::close-commit-log log)
        (is (equal '(1 2) (mapcar #'car (%lg-read dir))) "open ~D" n)))))

(test a-flush-that-fails-where-a-segment-was-to-begin
  "The record that was to go into the new segment is refused: it was not
appended.  The others are written again."
  (%lg-with-directory (dir)
    (let* ((graph-db::*log-segment-size* 200)
           (stops '())
           (log (graph-db::open-commit-log
                 dir :on-stop (lambda (c) (push c stops))))
           (old (list (graph-db::commit-log-flush-fd log))))
      (%lg-append log 1 (%lg-body 300))
      (%lg-call-with-flushes
       (%lg-failing-flush-of (lambda () old))
       (lambda ()
         (signals graph-db:log-append-error
           (%lg-append log 2 (%lg-body 10)))))
      (is (= 1 (length stops)))
      (is (not (probe-file (merge-pathnames "log-in-doubt" dir))))
      (graph-db::close-commit-log log)
      (is (equal '(1) (mapcar #'car (%lg-read dir)))))))

(test a-cut-whose-flush-fails-is-not-a-refusal
  "The record is cut off, and that cannot be flushed: whether it is gone
is not known, so the commit is not told that nothing happened."
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (old (list (graph-db::commit-log-flush-fd log))))
      (%lg-append log 1 (%lg-body 30))
      (%lg-call-with-flushes
       (%lg-failing-flush-of (lambda () old))
       (lambda ()
         (%lg-call-with-writes
          (%lg-failing-write :half)
          (lambda ()
            (is (%lg-not-durable-p
                 (lambda () (%lg-append log 2 (%lg-body 30)))))))))
      (is (graph-db::commit-log-stopped-p log))
      (graph-db::close-commit-log log)
      ;; The new segment says where the old one ends: before the cut.
      (is (equal '(1) (mapcar #'car (%lg-read dir)))))))

(test a-segment-that-cannot-be-deleted-stays-for-the-next-time
  "Another program holds it, on Windows: the open goes on."
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(1 2)))
    (%lg-fill dir (%lg-some '(3)))
    (is (= 2 (length (%lg-files dir))))
    (%af-call-swapping
     'graph-db::%delete-file
     (lambda (old)
       (declare (ignore old))
       (lambda (file &rest keys)
         (declare (ignore keys))
         (error "~A is held" file)))
     (lambda () (is (equal '(1 2 3) (mapcar #'car (%lg-read dir :mark 2))))))
    (is (= 3 (length (%lg-files dir))))
    ;; And then it goes.
    (is (equal '(3) (mapcar #'car (%lg-read dir :mark 2))))
    (is (= 2 (length (%lg-files dir))))))

(test the-log-s-conditions-say-what-to-do
  (flet ((says (condition &rest words)
           (let ((text (princ-to-string condition)))
             (every (lambda (word) (search word text)) words))))
    (is (says (make-condition 'graph-db:commit-log-damaged-error
                              :file "log-0000000000000007.vgl" :offset 61
                              :detail "a record is not whole")
              "log-0000000000000007.vgl" "61" "a record is not whole"
              "backup"))
    (is (says (make-condition 'graph-db:log-behind-data-error
                              :location "/somewhere/tx/")
              "/somewhere/tx/" "backup"))
    (is (says (make-condition 'graph-db:log-append-error :cause "no room")
              "Nothing was committed" "no room"))
    (is (says (make-condition 'graph-db:commit-not-durable
                              :transaction-id 42 :store :a-store
                              :cause "the disk")
              "transaction 42" "A-STORE" "not known" "the disk" "close"))
    (is (says (make-condition 'graph-db:commit-not-durable :cause "x")
              "Whether transaction stands"))))

;;; --- Read while it is written (GH #10078) ---------------------------------

(defun %lg-kinds (log &rest keys)
  "LOG's records, each (id kind body), by MAP-COMMIT-LOG's KEYS."
  (let ((records '()))
    (apply #'graph-db::map-commit-log
           (lambda (id kind body) (push (list id kind body) records))
           log keys)
    (nreverse records)))

(defun %lg-pattern (id)
  "A body that only the record ID has."
  (let ((body (graph-db::make-byte-vector (1+ (mod (* id 7919) 4096)))))
    (dotimes (i (length body) body)
      (setf (aref body i) (mod (+ id i) 256)))))

(defun %lg-seconds (thunk)
  (let ((start (get-internal-real-time)))
    (funcall thunk)
    (/ (- (get-internal-real-time) start)
       internal-time-units-per-second)))

(defmacro %lg-with-log ((log dir &rest keys) &body body)
  `(%lg-with-directory (,dir)
     (let ((,log (graph-db::open-commit-log ,dir ,@keys)))
       (unwind-protect (progn ,@body)
         (graph-db::close-commit-log ,log)))))

(defun %lg-call-with-reads (during function)
  "Call FUNCTION while each %POSIX-PREAD-OCTETS first calls DURING."
  (%af-call-swapping
   'graph-db::%posix-pread-octets
   (lambda (old)
     (lambda (&rest arguments)
       (funcall during)
       (apply old arguments)))
   function))

(test the-flushed-id-follows-a-flush
  (%lg-with-log (log dir)
    (dolist (id '(2 5 9)) (%lg-append log id (%lg-body 20)))
    (is (= 0 (graph-db::commit-log-flushed-id log)))
    (is (= 9 (graph-db::commit-log-appended-id log)))
    (graph-db::commit-log-flush log)
    (is (= 9 (graph-db::commit-log-flushed-id log)))
    (%lg-append log 12 (%lg-body 20))
    (is (= 9 (graph-db::commit-log-flushed-id log)))
    (is (= 12 (graph-db::commit-log-appended-id log)))))

(test an-open-finds-its-flushed-id
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(2 5 9)))
    (let ((log (graph-db::open-commit-log dir)))
      (unwind-protect
           (progn (is (= 9 (graph-db::commit-log-flushed-id log)))
                  (is (= 9 (graph-db::commit-log-appended-id log))))
        (graph-db::close-commit-log log)))))

(test a-reader-stops-at-the-id-it-is-given
  (%lg-with-log (log dir)
    (dolist (id '(2 5 9)) (%lg-append log id (%lg-body 20)))
    (is (equal '(2 5) (mapcar #'first (%lg-kinds log :upto 5))))
    (is (equal '(2 5) (mapcar #'first (%lg-kinds log :upto 8))))
    (is (equal '(9) (mapcar #'first (%lg-kinds log :above 5))))
    (is (equal '(5) (mapcar #'first (%lg-kinds log :above 2 :upto 5))))
    (is (null (%lg-kinds log :above 9)))))

(test a-reader-goes-on-from-where-it-stopped
  (%lg-with-log (log dir)
    (dolist (id '(2 5 9)) (%lg-append log id (%lg-body 20)))
    (let ((reads 0) (place nil) (ids '()))
      (%lg-call-with-reads
       (lambda () (incf reads))
       (lambda ()
         (flet ((more (upto)
                  (setf place
                        (graph-db::map-commit-log
                         (lambda (id kind body)
                           (declare (ignore kind body))
                           (push id ids))
                         log :above (or (first ids) 0) :upto upto
                             :from place))))
           (more 5)
           (is (equal '(5 2) ids))
           (is (plusp reads) "the reads are counted")
           (setf reads 0)
           (more 9)
           (is (equal '(9 5 2) ids))
           ;; The head and the body of one record, and the look for
           ;; the next: nothing before its place is read again.
           (is (<= reads 3))
           (%lg-append log 12 (%lg-body 20))
           (more 12)
           (is (equal '(12 9 5 2) ids))))))))

(test a-reader-beside-a-writer-sees-whole-records-only
  (%lg-with-log (log dir)
    (let* ((count 2000)
           (done nil)
           (bad '())
           (writer (%lg-thread
                    (lambda ()
                      (unwind-protect
                           (loop for id from 1 to count
                                 do (%lg-append-locked log id
                                                       (%lg-pattern id))
                                    (when (zerop (mod id 10))
                                      (graph-db::commit-log-flush log)))
                        (setf done t))))))
      (setf *lg-thread-error* nil)
      (loop for finished = done
            for upto = (graph-db::commit-log-flushed-id log)
            for above = (max 0 (- upto 60))
            for records = (%lg-kinds log :above above :upto upto)
            do (unless (equal (mapcar #'first records)
                              (loop for id from (1+ above) to upto
                                    collect id))
                 (push (list :ids above upto (mapcar #'first records))
                       bad))
               (loop for (id nil body) in records
                     unless (equalp body (%lg-pattern id))
                       do (push (list :body id) bad))
            until (or finished bad))
      (bt:join-thread writer)
      (is (null *lg-thread-error*))
      (is (null bad))
      (graph-db::commit-log-flush log)
      (is (= count (length (%lg-kinds log :upto count)))))))

(test a-reader-keeps-its-place-beside-a-writer-that-rolls
  "As a master's session does: it goes on from the place its last read
gave, while the writer fills one segment after another."
  (let ((size graph-db::*log-segment-size*))
    (unwind-protect
         (progn
           ;; For the writer's thread too.
           (setf graph-db::*log-segment-size* 16384)
           (%lg-with-log (log dir)
             (let* ((count 1500)
                    (done nil)
                    (bad '())
                    (place nil)
                    (last 0)
                    (writer
                      (%lg-thread
                       (lambda ()
                         (unwind-protect
                              (loop for id from 1 to count
                                    do (%lg-append-locked log id
                                                          (%lg-pattern id))
                                       (when (zerop (mod id 7))
                                         (graph-db::commit-log-flush log)))
                           (setf done t))))))
               (setf *lg-thread-error* nil)
               (flet ((more ()
                        (setf place
                              (graph-db::map-commit-log
                               (lambda (id kind body)
                                 (declare (ignore kind))
                                 (unless (and (= id (1+ last))
                                              (equalp body (%lg-pattern id)))
                                   (push (list last id) bad))
                                 (setf last id))
                               log :above last
                                   :upto (graph-db::commit-log-flushed-id log)
                                   :from place))))
                 (loop for finished = done
                       do (more)
                       until (or finished bad))
                 (bt:join-thread writer)
                 (graph-db::commit-log-flush log)
                 (more))
               (is (null *lg-thread-error*))
               (is (null bad) "~S" (first bad))
               (is (= count last))
               (is (< 20 (length (%lg-files dir)))))))
      (setf graph-db::*log-segment-size* size))))

(test a-reader-goes-across-segments
  (let ((graph-db::*log-segment-size* 4096))
    (%lg-with-log (log dir)
      (loop for id from 1 to 40 do (%lg-append log id (%lg-pattern 3)))
      (graph-db::commit-log-flush log)
      (is (< 5 (length (%lg-files dir))))
      (is (equal (loop for id from 1 to 40 collect id)
                 (mapcar #'first (%lg-kinds log :upto 40))))
      (is (equal '(31 32 33)
                 (mapcar #'first (%lg-kinds log :above 30 :upto 33)))))))

(defun %lg-append-with-tail (log id body tail kind)
  (graph-db::commit-log-append
   log id body (graph-db::crc32c tail :crc (graph-db::crc32c body))
   :kind kind :tail tail))

(test a-record-keeps-its-kind-and-its-tail
  (%lg-with-directory (dir)
    (let ((body (%lg-body 300)) (tail (%lg-body 70))
          (log (graph-db::open-commit-log dir)))
      (%lg-append log 3 (%lg-body 10))
      (%lg-append-with-tail log 4 body tail graph-db::+log-peer-op+)
      (%lg-append log 6 (%lg-body 10))
      (flet ((check (log)
               (let ((records (%lg-kinds log)))
                 (is (equal '(3 4 6) (mapcar #'first records)))
                 (is (equal (list graph-db::+log-transaction+
                                  graph-db::+log-peer-op+
                                  graph-db::+log-transaction+)
                            (mapcar #'second records)))
                 (is (equalp (concatenate 'vector body tail)
                             (third (second records)))))))
        (check log)
        (graph-db::close-commit-log log)
        ;; An open sums each record: a wrong sum would cut the log.
        (let ((log (graph-db::open-commit-log dir)))
          (unwind-protect (check log)
            (graph-db::close-commit-log log)))))))

(test a-tail-is-written-again-when-a-flush-fails
  (%lg-with-directory (dir)
    (let ((body (%lg-body 300)) (tail (%lg-body 70))
          (log (graph-db::open-commit-log dir)))
      (%lg-append log 1 (%lg-body 10))
      (graph-db::commit-log-flush log)
      (%lg-fail-the-first-flush
       log (%lg-append-with-tail log 2 body tail graph-db::+log-peer-op+))
      (graph-db::close-commit-log log)
      (let ((log (graph-db::open-commit-log dir)))
        (unwind-protect
             (let ((records (%lg-kinds log)))
               (is (equal '(1 2) (mapcar #'first records)))
               (is (= graph-db::+log-peer-op+ (second (second records))))
               (is (equalp (concatenate 'vector body tail)
                           (third (second records)))))
          (graph-db::close-commit-log log))))))

(test a-log-in-doubt-keeps-its-flushed-id
  (%lg-with-log (log dir)
    (%lg-append log 1 (%lg-body 10))
    (%lg-append log 2 (%lg-body 10))
    (graph-db::commit-log-flush log)
    (%lg-fail-the-first-flush log (%lg-append log 3 (%lg-body 10)))
    (is (= 2 (graph-db::commit-log-flushed-id log)))
    (is (= 3 (graph-db::commit-log-appended-id log)))
    (is (equal '(1 2)
               (mapcar #'first
                       (%lg-kinds log :upto (graph-db::commit-log-flushed-id
                                             log)))))
    ;; No flush will come: a wait says so at once.
    (let ((id nil))
      (is (> 1 (%lg-seconds
                (lambda ()
                  (setf id (graph-db::commit-log-wait-flushed log 2 5))))))
      (is (= 2 id)))))

(test a-wait-ends-with-a-flush-and-with-its-time
  (%lg-with-log (log dir)
    (%lg-append log 1 (%lg-body 10))
    (let ((id nil))
      (is (<= 0.2 (%lg-seconds
                   (lambda ()
                     (setf id (graph-db::commit-log-wait-flushed
                               log 0 0.2))))
              1))
      (is (= 0 id))
      (let ((flusher (%lg-thread (lambda ()
                                   (sleep 0.3)
                                   (graph-db::commit-log-flush log)))))
        (is (> 2 (%lg-seconds
                  (lambda ()
                    (setf id (graph-db::commit-log-wait-flushed
                              log 0 5))))))
        (is (= 1 id))
        (bt:join-thread flusher))
      ;; Flushed already: it does not wait.
      (is (> 0.1 (%lg-seconds
                  (lambda ()
                    (graph-db::commit-log-wait-flushed log 0 5))))))))

(test a-cut-record-is-never-read
  (dolist (how '(:half :whole))
    (%lg-with-log (log dir)
      (%lg-append log 1 (%lg-body 30))
      (%lg-call-with-writes
       (%lg-failing-write how)
       (lambda ()
         (signals graph-db:log-append-error
           (%lg-append log 2 (%lg-body 30)))))
      (is (= 1 (graph-db::commit-log-appended-id log)))
      (is (equal '(1)
                 (mapcar #'first
                         (%lg-kinds log :upto (graph-db::commit-log-appended-id
                                               log)))))
      (%lg-append log 2 (%lg-body 30))
      (is (= 2 (graph-db::commit-log-appended-id log))))))

(test a-flush-beside-an-append-counts-what-is-whole
  "The appended id moves with its position, after the record is written:
a flush that comes during the write does not count the record."
  (%lg-with-log (log dir)
    (%lg-append log 1 (%lg-body 30))
    (let ((gate (bt:make-semaphore)) (inside (bt:make-semaphore))
          (writes 0))
      (%lg-call-with-writes
       (lambda (old fd octets offset)
         ;; The second record's head is written; its body waits.
         (when (= 2 (incf writes))
           (bt:signal-semaphore inside)
           (bt:wait-on-semaphore gate :timeout 30))
         (funcall old fd octets offset))
       (lambda ()
         (let ((appender (%lg-thread
                          (lambda ()
                            (%lg-append-locked log 2 (%lg-body 30))))))
           (is (bt:wait-on-semaphore inside :timeout 30))
           (graph-db::commit-log-flush-due log)
           (is (= 1 (graph-db::commit-log-flushed-id log)))
           (is (= 1 (graph-db::commit-log-appended-id log)))
           (is (equal '(1) (mapcar #'first (%lg-kinds log :upto 1))))
           (bt:signal-semaphore gate)
           (bt:join-thread appender)
           (graph-db::commit-log-flush log)
           (is (= 2 (graph-db::commit-log-flushed-id log)))))))))

;;; --- Room ahead (GH #10090) -----------------------------------------------
;;; A segment's file is longer than its records while it is appended to.

(test the-room-a-segment-takes
  (is (= 65536 (graph-db::%room-wanted 40 500)))
  (is (= 131072 (graph-db::%room-wanted 65526 65836)))
  (is (= 2097152 (graph-db::%room-wanted 1048576 1048976)))
  (is (= 4194304 (graph-db::%room-wanted 3145728 3146000)))
  (is (= 5046272 (graph-db::%room-wanted 40 5000000))))

(test an-append-within-the-room-leaves-the-file-s-length
  (%lg-with-log (log dir)
    (let ((file (first (last (%lg-files dir)))))
      (%lg-append log 1 (%lg-body 30))
      (is (= 65536 (%lg-size file)))
      (loop for id from 2 to 101
            do (%lg-append log id (%lg-body 30)))
      (graph-db::commit-log-flush log)
      (is (= 65536 (%lg-size file)))
      (is (equal (loop for id from 1 to 101 collect id)
                 (%lg-ids log))))))

(test a-record-larger-than-a-step
  (%lg-with-log (log dir)
    (%lg-append log 1 (%lg-body 3000000))
    (%lg-append log 2 (%lg-body 30))
    (is (equal '(1 2) (%lg-ids log)))
    (is (zerop (mod (%lg-size (first (last (%lg-files dir))))
                    65536)))))

(test a-closed-log-is-its-records
  (%lg-with-directory (dir)
    (let ((log (graph-db::open-commit-log dir)))
      (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
      (let ((end (graph-db::log-segment-end
                  (first (last (graph-db::commit-log-segments log))))))
        (graph-db::close-commit-log log)
        (is (= end (%lg-size (first (last (%lg-files dir))))))))
    (is (= 3 (length (%lg-read dir))))))

(test a-rolled-segment-is-its-records
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%lg-with-log (log dir)
      (loop for id from 1 to 8
            do (%lg-append log id (%lg-body 60)))
      (let ((files (%lg-files dir)))
        (is (< 1 (length files)))
        (is (> 65536 (%lg-size (first files))))
        (is (= 65536 (%lg-size (first (last files)))))
        (is (equal '(1 2 3 4 5 6 7 8) (%lg-ids log)))))))

(test a-killed-log-s-room-is-cut-at-the-open
  (%lg-with-log (log dir)
    (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
    (graph-db::commit-log-flush log)
    (let* ((copy (%lg-copy dir))
           (file (first (last (%lg-files copy)))))
      (is (= 65536 (%lg-size file)))
      (is (= 3 (length (%lg-read copy))))
      (is (= (graph-db::log-segment-end
              (first (last (graph-db::commit-log-segments log))))
             (%lg-size file))))))

(test a-torn-record-before-the-room-is-cut
  (%lg-with-log (log dir)
    (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
    (graph-db::commit-log-flush log)
    (let* ((copy (%lg-copy dir))
           (file (first (last (%lg-files copy))))
           (octets (%rl-octets file))
           (third (- (graph-db::log-segment-end
                      (first (last (graph-db::commit-log-segments log))))
                     5)))
      (setf (aref octets third) (logxor 1 (aref octets third)))
      (%lg-write octets file)
      (is (equal '(1 2) (mapcar #'car (%lg-read copy)))))))

(test room-that-cannot-be-made-refuses-the-commit
  ;; :HALF fails the write of the zeros, :WHOLE that of the record's head
  ;; after them.
  (dolist (how '(:half :whole))
    (%tl-with ((graph-db::*log-room-first* 1024))
      (%lg-with-log (log dir)
        (let ((file (first (last (%lg-files dir)))))
          (%lg-append log 1 (%lg-body 30))
          (is (= 1024 (%lg-size file)))
          (let ((position (graph-db::commit-log-position log)))
            (%lg-call-with-writes
             (%lg-failing-write how)
             (lambda ()
               (signals graph-db:log-append-error
                 (%lg-append log 2 (%lg-body 2000)))))
            (is (= 91 (%lg-size file)))
            (is (= position (graph-db::commit-log-position log)))
            (is (null (graph-db::commit-log-stopped-p log))))
          ;; The cut took the room: the next append makes it again.
          (%lg-append log 2 (%lg-body 30))
          (is (= 1024 (%lg-size file)))
          (is (equal '(1 2) (%lg-ids log))))))))

(test a-reader-beside-the-writer-stops-at-the-room
  (%lg-with-log (log dir)
    (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
    (let* ((segment (first (last (graph-db::commit-log-segments log))))
           (place (graph-db::map-commit-log
                   (lambda (id kind body)
                     (declare (ignore id kind body)))
                   log)))
      (is (< (graph-db::log-segment-end segment)
             (%lg-size (first (last (%lg-files dir))))))
      (is (equal (cons (graph-db::log-segment-id segment)
                       (graph-db::log-segment-end segment))
                 place))
      (is (= (- (graph-db::log-segment-end segment)
                graph-db::+log-header-size+)
             (graph-db::commit-log-octets-above log 0))))))

(test a-record-past-its-room-is-written-once
  "Zeros go after the record, not under it: a large commit is not
written twice."
  (%lg-with-log (log dir)
    (let ((written 0))
      (%lg-call-with-writes
       (lambda (old fd octets offset)
         (incf written (length octets))
         (funcall old fd octets offset))
       (lambda () (%lg-append log 1 (%lg-body 3000000))))
      (is (= (- (%lg-size (first (last (%lg-files dir))))
                graph-db::+log-header-size+)
             written))
      (is (equal '(1) (%lg-ids log))))))

(test a-roll-with-the-room-used-to-the-octet
  (%tl-with ((graph-db::*log-room-first* 121)
             (graph-db::*log-segment-size* 100))
    (%lg-with-log (log dir)
      (%lg-append log 1 (%lg-body 60))
      (is (= 121 (%lg-size (first (last (%lg-files dir))))))
      (%lg-append log 2 (%lg-body 60))
      (let ((files (%lg-files dir)))
        (is (= 2 (length files)))
        (is (= 121 (%lg-size (first files))))
        (is (= 121 (%lg-size (second files))))
        (is (equal '(1 2) (%lg-ids log)))))))

(test a-room-that-cannot-be-cut-is-left
  ;; At a close: the next open cuts it.
  (%lg-with-directory (dir)
    (let ((log (graph-db::open-commit-log dir)))
      (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
      (%lg-call-with-failing-cuts
       (lambda () (finishes (graph-db::close-commit-log log))))
      (is (= 65536 (%lg-size (first (last (%lg-files dir))))))
      (is (equal '(1 2 3) (mapcar #'car (%lg-read dir))))))
  ;; At a roll: the log goes on, and the old segment is read up to the
  ;; end that the new one names.
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%lg-with-directory (dir)
      (let ((log (graph-db::open-commit-log dir)))
        (dolist (id '(1 2)) (%lg-append log id (%lg-body 60)))
        (%lg-call-with-failing-cuts
         (lambda () (finishes (%lg-append log 3 (%lg-body 60)))))
        (let ((files (%lg-files dir)))
          (is (= 2 (length files)))
          (is (= 65536 (%lg-size (first files))))
          (is (equal '(1 2 3) (%lg-ids log))))
        (graph-db::close-commit-log log)
        (is (equal '(1 2 3) (mapcar #'car (%lg-read dir))))))))

;;; A segment begun, and segments retired, on request: a memory graph's
;;; checkpoint (GH #10079; the spec's section 8).

(defun %lg-call-refusing-delete (n function)
  "Call FUNCTION while the engine's call N of %DELETE-FILE, counted from
1 under this, signals.  => how many calls there were."
  (let ((calls 0))
    (%af-call-swapping
     'graph-db::%delete-file
     (lambda (old)
       (lambda (file &rest keys)
         (when (= n (incf calls))
           (error "~A is held" file))
         (apply old file keys)))
     function)
    calls))

(test a-segment-begun-on-request-lets-the-ones-before-it-go
  (%lg-with-directory (dir)
    (let ((log (graph-db::open-commit-log dir)))
      (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
      (is (< (graph-db::commit-log-flushed log)
             (graph-db::commit-log-appended log)))
      (graph-db::commit-log-begin-segment log)
      ;; What the old segment holds is on the disk before it is left.
      (is (= (graph-db::commit-log-flushed log)
             (graph-db::commit-log-appended log)))
      (is (= 2 (length (%lg-files dir))))
      ;; A second call makes no second segment without a record.
      (graph-db::commit-log-begin-segment log)
      (is (= 2 (length (%lg-files dir))))
      ;; The first holds 3.
      (is (= 0 (graph-db::commit-log-retire log 2)))
      (is (= 2 (length (%lg-files dir))))
      (is (equal '(1 2 3) (%lg-ids log)))
      (is (= 1 (graph-db::commit-log-retire log 3)))
      (is (= 1 (length (%lg-files dir))))
      (is (null (%lg-ids log)))
      (graph-db::close-commit-log log))
    ;; The log that is left opens, holds nothing, and goes on.
    (let ((log (graph-db::open-commit-log dir)))
      (is (= 0 (graph-db::commit-log-highest-id log)))
      (%lg-append log 4 (%lg-body 30))
      (graph-db::close-commit-log log))
    (is (equal '(4) (mapcar #'car (%lg-read dir))))))

(test a-kill-between-a-new-segment-and-the-retiring-loses-nothing
  (%lg-with-directory (dir)
    (let ((log (graph-db::open-commit-log dir)))
      (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
      (graph-db::commit-log-begin-segment log)
      (let ((copy (%lg-copy dir)))
        (unwind-protect
             (progn
               ;; The new segment is there, and names the old one's end.
               (is (= 2 (length (%lg-files copy))))
               (is (equal '(1 2 3) (mapcar #'car (%lg-read copy)))))
          (uiop:delete-directory-tree copy :validate t)))
      (graph-db::close-commit-log log))))

(defun %lg-four-segments (dir)
  "A log in DIR with the segments (1 2), (3 4), (5) and one without a
record.  => the log, open."
  (%lg-fill dir (%lg-some '(1 2)))
  (%lg-fill dir (%lg-some '(3 4)))
  (let ((log (graph-db::open-commit-log dir)))
    (%lg-append log 5 (%lg-body 30))
    (graph-db::commit-log-begin-segment log)
    log))

(test a-retiring-that-cannot-delete-a-segment-leaves-the-later-ones
  (%lg-with-directory (dir)
    (let ((log (%lg-four-segments dir)))
      (is (= 4 (length (%lg-files dir))))
      (%lg-call-refusing-delete
       2 (lambda () (is (= 1 (graph-db::commit-log-retire log 5)))))
      (is (= 3 (length (%lg-files dir))))
      (is (equal '(3 4 5) (%lg-ids log)))
      (graph-db::close-commit-log log))
    (is (equal '(3 4 5) (mapcar #'car (%lg-read dir))))))

(test a-closed-log-s-segments-are-deleted-the-oldest-first
  (%lg-with-directory (dir)
    (graph-db::close-commit-log (%lg-four-segments dir))
    ;; The close cut nothing off: no mark was given.
    (is (= 4 (length (%lg-files dir))))
    (%lg-call-refusing-delete
     2 (lambda ()
         (signals error (graph-db::delete-commit-log-segments dir))))
    (is (= 3 (length (%lg-files dir))))
    (is (equal '(3 4 5) (mapcar #'car (%lg-read dir))))
    (graph-db::delete-commit-log-segments dir)
    (is (null (%lg-files dir)))
    (is (null (%lg-read dir)))))

(test a-segment-is-not-begun-over-a-flush-that-fails
  "The caller, a checkpoint, is told as a commit is: the log is in
doubt."
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (old (list (graph-db::commit-log-flush-fd log)
                      (graph-db::commit-log-fd log))))
      (dolist (id '(1 2 3)) (%lg-append log id (%lg-body 30)))
      (%lg-call-with-flushes
       (%lg-failing-flush-of (lambda () old))
       (lambda ()
         (is-true (%lg-not-durable-p
                   (lambda ()
                     (graph-db::commit-log-begin-segment log))))))
      (is-true (graph-db::commit-log-stopped-p log))
      (graph-db::close-commit-log log))
    ;; What it had not flushed was written again.
    (is (equal '(1 2 3) (mapcar #'car (%lg-read dir))))))

;;; --- Where the log starts, and a size that is kept (GH #10080) ------------
;;; The spec's section 17.

(defun %lg-count-files (dir) (length (%lg-files dir)))

(test a-log-says-where-it-starts
  (%lg-with-directory (dir)
    ;; Three records of 31 octets to a segment.
    (let* ((graph-db::*log-segment-size* 120)
           (log (graph-db::open-commit-log dir)))
      (is (= 0 (graph-db::commit-log-starts-above log)))
      (loop for id from 1 to 9 do (%lg-append log id (%lg-body 10)))
      (is (= 3 (%lg-count-files dir)))
      (is (= 0 (graph-db::commit-log-starts-above log)))
      (is (= 2 (graph-db::commit-log-retire log 9)))
      (is (equal '(7 8 9) (%lg-ids log)))
      (is (= 6 (graph-db::commit-log-starts-above log)))
      (graph-db::close-commit-log log)
      (setf log (graph-db::open-commit-log dir))
      (is (= 6 (graph-db::commit-log-starts-above log)))
      (graph-db::close-commit-log log))))

(test a-log-made-for-a-store-with-a-mark-starts-there
  (%lg-with-directory (dir)
    (let ((log (graph-db::open-commit-log dir :above 41)))
      (is (= 41 (graph-db::commit-log-starts-above log)))
      (%lg-append log 42 (%lg-body 10))
      (is (= 41 (graph-db::commit-log-starts-above log)))
      (graph-db::close-commit-log log))
    ;; A log that is there is not made: ABOVE says nothing of it.
    (dolist (above '(0 99))
      (let ((log (graph-db::open-commit-log dir :above above)))
        (is (= 41 (graph-db::commit-log-starts-above log)))
        (is (equal '(42) (%lg-ids log)))
        (graph-db::close-commit-log log)))))

(test a-stopped-log-s-segment-starts-at-its-first-record
  "What a stopped log writes again is in a segment numbered above it."
  (%lg-with-directory (dir)
    (let* ((log (graph-db::open-commit-log dir))
           (old (list (graph-db::commit-log-flush-fd log)
                      (graph-db::commit-log-fd log))))
      (dolist (id '(1 2)) (%lg-append log id (%lg-body 30)))
      (graph-db::commit-log-flush log)
      (dolist (id '(3 4)) (%lg-append log id (%lg-body 30)))
      (%lg-call-with-flushes
       (%lg-failing-flush-of (lambda () old))
       (lambda ()
         (is-true (%lg-not-durable-p
                   (lambda () (graph-db::commit-log-flush log))))))
      (is-true (graph-db::commit-log-stopped-p log))
      (graph-db::close-commit-log log))
    (dotimes (i 2)
      (let ((log (graph-db::open-commit-log dir)))
        (when (zerop i)
          (is (= 0 (graph-db::commit-log-starts-above log)))
          (is (= 1 (graph-db::commit-log-retire log 2))))
        (is (equal '(3 4) (%lg-ids log)))
        (is (= 2 (graph-db::commit-log-starts-above log)))
        (graph-db::close-commit-log log)))))

(defun %lg-six-segments (dir)
  "A log in DIR with six segments of two records, 1,000 octets of them
each: 1 and 2 to 11 and 12.  => the log, open."
  (let* ((graph-db::*log-segment-size* 1000)
         (log (graph-db::open-commit-log dir)))
    (loop for id from 1 to 12 do (%lg-append log id (%lg-body 479)))
    log))

(defun %lg-kept (mark keep)
  "The ids that six segments keep when they are retired by MARK and KEEP,
and how many segments went."
  (%lg-with-directory (dir)
    (let ((log (%lg-six-segments dir)))
      (unwind-protect
           (let ((went (graph-db::commit-log-retire log mark :keep keep)))
             (assert (= 6 (+ went (%lg-count-files dir))))
             (list (%lg-ids log) went))
        (graph-db::close-commit-log log)))))

(test a-size-is-kept-below-the-mark
  (flet ((from (id) (loop for i from id to 12 collect i)))
    (is (equal (list (from 11) 5) (%lg-kept 12 0)))
    ;; The last and those before it that hold 2,500 octets.
    (is (equal (list (from 7) 3) (%lg-kept 12 2500)))
    ;; A size smaller than a segment, and one that is a segment's.
    (is (equal (list (from 11) 5) (%lg-kept 12 500)))
    (is (equal (list (from 9) 4) (%lg-kept 12 1001)))
    (is (equal (list (from 11) 5) (%lg-kept 12 1000)))
    (is (equal (list (from 1) 0) (%lg-kept 12 nil)))
    (is (equal (list (from 1) 0) (%lg-kept 12 100000)))
    ;; What is above the mark is not counted: 9 to 12 stay as they are.
    (is (equal (list (from 9) 4) (%lg-kept 8 0)))
    (is (equal (list (from 5) 2) (%lg-kept 8 1500)))
    (is (equal (list (from 1) 0) (%lg-kept 8 4001))))
  ;; An open and a close keep a size too.
  (%lg-with-directory (dir)
    (graph-db::close-commit-log (%lg-six-segments dir) :mark 12 :keep 2500)
    (is (= 3 (%lg-count-files dir)))
    (is (equal '(9 10 11 12)
               (mapcar #'car (%lg-read dir :mark 12 :keep 1500))))
    (is (equal '(9 10 11 12)
               (mapcar #'car (%lg-read dir :mark 12 :keep nil))))))

(test a-segment-that-will-not-go-keeps-those-after-it
  "Held by another program, on Windows: no hole, and it goes later."
  (%lg-with-directory (dir)
    (let ((log (%lg-four-segments dir)))
      (%lg-call-refusing-delete
       2 (lambda ()
           (is (= 1 (graph-db::commit-log-retire log 5 :keep 0)))))
      (is (= 3 (%lg-count-files dir)))
      (is (equal '(3 4 5) (%lg-ids log)))
      (is (= 2 (graph-db::commit-log-starts-above log)))
      (is (= 2 (graph-db::commit-log-retire log 5 :keep 0)))
      (is (= 1 (%lg-count-files dir)))
      (is (= 5 (graph-db::commit-log-starts-above log)))
      (graph-db::close-commit-log log))
    (is (null (%lg-read dir)))))

(test the-log-s-thread-retires
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(1 2)))
    (%lg-fill dir (%lg-some '(3 4)))
    (let* ((calls 0)
           (floor nil)
           (log (graph-db::open-commit-log
                 dir :retire (lambda ()
                               (incf calls)
                               (if floor (values 4 0) nil)))))
      (unwind-protect
           (progn
             (%lg-append log 5 (%lg-body 10))
             (is (= 3 (%lg-count-files dir)))
             ;; It is asked, and says that nothing may go.
             (graph-db::commit-log-retire-soon log)
             (is-true (%lg-wait-until (lambda () (= 1 calls)) 1))
             (sleep 0.05)
             (is (= 3 (%lg-count-files dir)))
             (setf floor t)
             (graph-db::commit-log-retire-soon log)
             (is-true (%lg-wait-until
                       (lambda () (= 1 (%lg-count-files dir))) 1))
             (is (= 2 calls))
             (is (equal '(5) (%lg-ids log))))
        (graph-db::close-commit-log log))
      ;; A closed log's thread is gone, and asking is no error.
      (finishes (graph-db::commit-log-retire-soon log))
      (sleep 0.05)
      (is (= 2 calls)))))

(test a-log-with-nobody-to-ask-starts-no-thread
  (%lg-with-log (log dir)
    (%lg-append log 1 (%lg-body 10))
    (graph-db::commit-log-retire-soon log)
    (is (null (graph-db::commit-log-flusher log)))))

(test a-roll-asks-for-a-retirement
  (%lg-with-directory (dir)
    ;; Two records of 31 octets to a segment.
    (let* ((graph-db::*log-segment-size* 100)
           (calls 0)
           (log (graph-db::open-commit-log
                 dir :retire (lambda () (incf calls) nil))))
      (unwind-protect
           (progn
             (%lg-append log 1 (%lg-body 10))
             (%lg-append log 2 (%lg-body 10))
             (sleep 0.2)
             (is (= 0 calls))
             (%lg-append log 3 (%lg-body 10))
             (is (= 2 (%lg-count-files dir)))
             (is-true (%lg-wait-until (lambda () (= 1 calls)) 1))
             (%lg-append log 4 (%lg-body 10))
             (sleep 0.2)
             (is (= 1 calls)))
        (graph-db::close-commit-log log)))))

(test a-read-from-a-segment-that-went-signals
  "A reader that has not had all of a segment that went has missed a
record; one that has reads on in what is left."
  (%lg-with-directory (dir)
    (let* ((graph-db::*log-segment-size* 120)
           (log (graph-db::open-commit-log dir)))
      (unwind-protect
           (flet ((read-on (above from &optional upto)
                    (let ((ids '()))
                      (values
                       (graph-db::map-commit-log
                        (lambda (id kind body)
                          (declare (ignore kind body))
                          (push id ids))
                        log :above above :from from :upto upto)
                       (reverse ids)))))
             (loop for id from 1 to 3 do (%lg-append log id (%lg-body 10)))
             (let ((part (read-on 0 nil 2))
                   (whole (read-on 0 nil)))
               (is (equal (car part) (car whole)))
               (dolist (id '(4 5)) (%lg-append log id (%lg-body 10)))
               (is (= 1 (graph-db::commit-log-retire log 3)))
               (is (= 3 (graph-db::commit-log-starts-above log)))
               (handler-case
                   (progn (read-on 2 part)
                          (fail "a reader that missed 3 was read to"))
                 (graph-db::commit-log-segment-gone-error (c)
                   (is (= (car part)
                          (graph-db::commit-log-segment-gone-segment c)))
                   (is (search "retired" (princ-to-string c)))))
               (is (equal '(4 5) (nth-value 1 (read-on 3 whole))))))
        (graph-db::close-commit-log log)))))

;;; --- An open reads a segment in pieces (GH #10080; the plan's task 2) -----

(defun %lg-sized (sizes)
  (loop for size in sizes
        for id from 1
        collect (cons id (%lg-body size))))

(test a-record-across-two-pieces-is-read-whole
  "Pieces of 64 octets: a record's head is 21, so a body of 43 ends on a
piece's last octet."
  (let ((graph-db::*log-read-size* 64))
    ;; The cut tests, with a piece's end inside each of the last records.
    (%lg-cut-everywhere (%lg-sized '(43 42 44 0 107 300 10 64 1 22 23 150 90)))
    (%lg-cut-everywhere (%lg-some (loop for id from 1 to 13 collect id) 30))
    (%lg-with-directory (dir)
      (let ((records (%lg-sized
                      (append '(43 42 44 0 107 85 86 1000)
                              (loop repeat 60 collect (+ 10 (random 291)))))))
        (%lg-fill dir records)
        (let ((log (graph-db::open-commit-log dir)))
          (unwind-protect
               (progn
                 (is (= (length records)
                        (graph-db::commit-log-highest-id log)))
                 (is (%lg-same records (%lg-records log)))
                 (is (%lg-same (nthcdr 17 records)
                               (%lg-records log :above 17)))
                 ;; Up to an id, and on from the place that gave.
                 (let* ((first '())
                        (place (graph-db::map-commit-log
                                (lambda (id kind body)
                                  (declare (ignore kind))
                                  (push (cons id body) first))
                                log :upto 30))
                        (rest '()))
                   (is (%lg-same (subseq records 0 30) (reverse first)))
                   (graph-db::map-commit-log
                    (lambda (id kind body)
                      (declare (ignore kind))
                      (push (cons id body) rest))
                    log :above 30 :from place)
                   (is (%lg-same (nthcdr 30 records) (reverse rest)))))
            (graph-db::close-commit-log log)))))))

(test a-piece-smaller-than-a-record-s-head-is-no-piece
  (let ((graph-db::*log-read-size* 1))
    (%lg-with-directory (dir)
      (let ((records (%lg-sized '(0 5 40 3))))
        (%lg-fill dir records)
        (is (%lg-same records (%lg-read dir)))))))

(test an-open-reads-a-segment-in-few-pieces
  "Not record by record: 500 records of 31 octets are one small piece
and one more."
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-sized (loop repeat 500 collect 10)))
    (let ((reads 0) (log nil))
      (%lg-call-with-reads
       (lambda () (incf reads))
       (lambda () (setf log (graph-db::open-commit-log dir))))
      (unwind-protect
           (progn
             (is (= 500 (graph-db::commit-log-highest-id log)))
             ;; A header each for two segments, and the pieces.
             (is (< reads 10) "~D reads" reads)
             ;; A reader at the log's end reads a small piece, not a
             ;; whole one of room.
             ;; A record gives the new segment its room, of zeros.
             (%lg-append log 501 (%lg-body 10))
             (let ((sizes '()))
               (%af-call-swapping
                'graph-db::%posix-pread-octets
                (lambda (old)
                  (lambda (fd octets offset
                           &optional (count (length octets)))
                    (push count sizes)
                    (funcall old fd octets offset count)))
                (lambda ()
                  (is (null (%lg-ids log :above 501)))))
               (is (= 1 (length sizes)) "~D reads at the end" sizes)
               (is (<= (first sizes) 4096) "~D octets" sizes)))
        (graph-db::close-commit-log log)))))

(test a-retirement-that-errs-leaves-the-log-s-thread
  "What the store's function signals is logged: the thread goes on, for
the next retirement and for a flush."
  (%lg-with-directory (dir)
    (%lg-fill dir (%lg-some '(1 2)))
    (let* ((calls 0)
           (log (graph-db::open-commit-log
                 dir :retire (lambda ()
                               (when (= 1 (incf calls))
                                 (error "the store's floor failed"))
                               (values 2 0)))))
      (unwind-protect
           (progn
             (%lg-append log 3 (%lg-body 10))
             (graph-db::commit-log-retire-soon log)
             (is-true (%lg-wait-until (lambda () (= 1 calls)) 1))
             (is (= 2 (%lg-count-files dir)))
             (is-true (bt:thread-alive-p (graph-db::commit-log-flusher log)))
             (graph-db::commit-log-retire-soon log)
             (is-true (%lg-wait-until
                       (lambda () (= 1 (%lg-count-files dir))) 1))
             (graph-db::commit-log-flush-soon log)
             (is-true (%lg-wait-until
                       (lambda ()
                         (= (graph-db::commit-log-flushed log)
                            (graph-db::commit-log-appended log)))
                       1)))
        (graph-db::close-commit-log log)))))
