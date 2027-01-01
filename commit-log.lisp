;;;; commit-log.lisp -- one append-only log of a store's commits, in
;;;; segments (GH #10077).  The design is docs/superpowers/specs/
;;;; 2026-12-24-durable-commit-log-design.md, sections 4 and 5; its rules
;;;; are checked by docs/tla/Commit.tla.
;;;;
;;;; A segment is tx/log-<16 hex digits>.vgl.  The digits only order the
;;;; segments.  Its header, 40 octets: "VGLOG001"; the digits' number;
;;;; that of the segment before it, or 0; where that segment ends; a
;;;; CRC-32C of those 32; four zeros.  A record: 8 octets length of what
;;;; follows, 4 CRC-32C, 1 kind, 8 id, the body.  Integers are
;;;; little-endian.  The segment that is appended to is longer than its
;;;; records, by zeros: its room (GH #10090; the spec's section 16).
;;;;
;;;; It is read while it is written (GH #10078; the spec's section 7): a
;;;; reader goes up to an id, the flushed one for whatever leaves the
;;;; process.

(in-package :graph-db)

(alexandria:define-constant +log-magic+
    (map '(simple-array (unsigned-byte 8) (*)) #'char-code "VGLOG001")
  :test #'equalp)
(defconstant +log-header-size+ 40)
(defconstant +log-record-head+ 21)
(defconstant +log-transaction+ 1 "The kind of a transaction's record.")
(defconstant +log-peer-op+ 2
  "The kind of a peer's op: its identity and stamps follow the writes.")

(defstruct (log-segment (:constructor make-log-segment (id file)))
  id
  file
  (end +log-header-size+)               ; after its last whole record
  (room +log-header-size+)              ; its file's length, END or more
  (highest 0)                           ; the highest id in it
  (lowest 0)                            ; its first record's id, or 0
  (records 0))

(defstruct (commit-log (:constructor %make-commit-log))
  directory
  (segments '())                        ; the oldest first
  fd                                    ; the last segment, for appends
  flush-fd                              ; and for flushes alone
  ;; A position is a count of octets appended since the open; the last
  ;; segment's octet OFFSET is at position OFFSET + ORIGIN.
  (origin 0)
  (appended 0 :type fixnum)
  (flushed 0 :type fixnum)
  (highest-id 0)
  (above 0)                             ; the store's mark when it was made
  ;; The highest id appended whole, and flushed: each is set with its
  ;; position, in one hold of LOCK.
  (appended-id 0)
  (flushed-id 0)
  ;; LOCK guards what follows, APPENDED, FLUSHED and the descriptors.
  (lock (bt:make-lock "commit log"))
  #+sbcl (flushed-cv (sb-thread:make-waitqueue :name "commit log flush"))
  flushing-p                            ; a thread is in a flush
  stopped                               ; NIL, or why nothing is appended
  in-doubt                              ; a flush failed: none is made
  (kept '())                            ; (position head body tail)
  flusher                               ; the log's thread, or NIL
  (flusher-wake (bt:make-semaphore))    ; a flush or a retirement is wanted
  (flusher-quit (bt:make-semaphore))    ; the close
  flush-wanted
  ;; It says what may go, or lets it go itself (GH #10080).
  retire-function
  retire-wanted
  ;; A segment after the last may be on the disk, and says where the
  ;; last ends: the next append makes it again first (GH #10079).
  roll-owed
  with-lock
  on-stop
  closed-p)

(defun commit-log-stopped-p (log)
  "NIL, or the condition that stopped LOG: it takes no more records."
  (commit-log-stopped log))

(defun commit-log-position (log)
  "The position after LOG's last record."
  (commit-log-appended log))

(defun %log-put (vector offset octets value)
  (dotimes (i octets)
    (setf (aref vector (+ offset i)) (ldb (byte 8 (* 8 i)) value))))

(defun %log-get (vector offset octets)
  (let ((value 0))
    (dotimes (i octets value)
      (setf (ldb (byte 8 (* 8 i)) value) (aref vector (+ offset i))))))

(defun record-crc (body-crc kind id)
  "A record's CRC: BODY-CRC, the body's, continued over KIND and ID."
  (let ((rest (make-byte-vector 9)))
    (setf (aref rest 0) kind)
    (%log-put rest 1 8 id)
    (crc32c rest :crc body-crc)))

(defun %log-read (fd offset count)
  "COUNT octets at OFFSET of FD, or NIL when the file ends before."
  (let ((octets (make-byte-vector count)))
    (and (= count (%posix-pread-octets fd octets offset))
         octets)))

;;; --- Segments -------------------------------------------------------------

(defun %log-segment-path (directory id)
  (merge-pathnames (format nil "log-~16,'0X.vgl" id) directory))

(defun %segment-files (directory)
  "DIRECTORY's segments, each (id . file), the oldest first."
  (sort (loop for name in (%posix-directory-names directory)
              when (cl-ppcre:scan "^log-[0-9A-F]{16}\\.vgl$" name)
                collect (cons (parse-integer name :start 4 :end 20
                                                  :radix 16)
                              (merge-pathnames name directory)))
        #'< :key #'car))

(defun %segment-header (id before-id before-end)
  (let ((header (make-byte-vector +log-header-size+)))
    (replace header +log-magic+)
    (%log-put header 8 8 id)
    (%log-put header 16 8 before-id)
    (%log-put header 24 8 before-end)
    (%log-put header 32 4 (crc32c header :end 32))
    header))

(defun %read-segment-header (fd id)
  "=> the id and the end of the segment before the one open as FD, or NIL
when its header is not whole or not ID's."
  (let ((header (%log-read fd 0 +log-header-size+)))
    (when (and header
               (not (mismatch header +log-magic+ :end1 8))
               (= (%log-get header 32 4) (crc32c header :end 32))
               (= id (%log-get header 8 8)))
      (values (%log-get header 16 8) (%log-get header 24 8)))))

(declaim (inline %piece-get))
(defun %piece-get (piece offset octets)
  "%LOG-GET of a piece that %SCAN-SEGMENT read."
  (declare (type (simple-array (unsigned-byte 8) (*)) piece)
           (type fixnum offset octets))
  (let ((value 0))
    (declare (type (unsigned-byte 64) value))
    (dotimes (i octets value)
      (setf value (logior value (ash (aref piece (+ offset i)) (* 8 i)))))))

(defun %scan-segment (fd from limit above function &optional upto)
  "Call FUNCTION with the id, the kind and the body of each whole record
of the segment open as FD from the octet FROM to LIMIT, as long as the
ids rise above ABOVE and, with UPTO, are at or below it.  => where the
last of them ends, the highest id, their number, the first id or 0.
The file is read in pieces of *LOG-READ-SIZE* octets, the first a small
one; a record that is longer is read alone (GH #10080)."
  (let* ((piece (make-byte-vector 0))
         (base from)                    ; where PIECE begins in the file
         (have 0)                       ; and how much of it was read
         (most (max +log-record-head+ (min 4096 *log-read-size*)))
         (offset from) (highest above) (count 0) (lowest 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) piece)
             (type fixnum base have most offset count))
    (flet ((holds-p (octets)
             ;; Have PIECE hold OCTETS from OFFSET on, read again from
             ;; there when it holds fewer: NIL when the file does not.
             (or (<= (+ (- offset base) octets) have)
                 (let ((wanted (min (max octets most) (- limit offset))))
                   (when (< (length piece) wanted)
                     (setf piece (make-byte-vector wanted)))
                   (setf base offset
                         have (%posix-pread-octets fd piece offset wanted)
                         most (max +log-record-head+ *log-read-size*))
                   (<= octets have)))))
      (loop
        (unless (and (<= (+ offset +log-record-head+) limit)
                     (holds-p +log-record-head+))
          (return))
        (let* ((at (- offset base))
               (length (%piece-get piece at 8))
               (end (+ offset 8 length))
               (id (%piece-get piece (+ at 13) 8)))
          (unless (and (<= 13 length)
                       (<= end limit)
                       (> id highest)
                       (or (null upto) (<= id upto))
                       (holds-p (+ 8 length)))
            (return))
          ;; The record's CRC: its body's, continued over kind and id.
          (let* ((at (- offset base))
                 (body (+ at +log-record-head+))
                 (body-end (+ at 8 length)))
            (unless (= (%piece-get piece (+ at 8) 4)
                       (crc32c piece :start (+ at 12) :end body
                                     :crc (crc32c piece :start body
                                                        :end body-end)))
              (return))
            (when function
              (funcall function id (aref piece (+ at 12))
                       (subseq piece body body-end))))
          (when (zerop count) (setf lowest id))
          (setf offset end highest id)
          (incf count))))
    (values offset highest count lowest)))

(defun %call-with-segment-fd (file flags function)
  ;; The pathname, not a native string: on Windows %POSIX-OPEN would
  ;; read a ^ in one as an escape (GH #10091).
  (let ((fd (%posix-reopen file flags)))
    (unwind-protect (funcall function fd)
      (%posix-close fd))))

(defun %read-segments (directory)
  "DIRECTORY's segments as LOG-SEGMENTs, read through: the last cut at
its first record that is not whole, a fault in another signalled."
  (let ((found '()) (before nil))
    ;; The headers.  A last segment without one was being made.
    (loop for ((id . file) . more) on (%segment-files directory)
          do (multiple-value-bind (before-id before-end)
                 (%call-with-segment-fd
                  file +o-rdonly+
                  (lambda (fd) (%read-segment-header fd id)))
               (cond ((null before-id)
                      ;; Only one that was being made holds no more
                      ;; than a header: any other may hold records.
                      (when (or more (< +log-header-size+ (%file-size file)))
                        (error 'commit-log-damaged-error
                               :file file :offset 0
                               :detail "its header is not whole"))
                      (%delete-file file))
                     (t
                      (when before
                        (unless (= before-id (log-segment-id before))
                          (error 'commit-log-damaged-error
                                 :file file :offset 16
                                 :detail "the segment before it is missing"))
                        (setf (log-segment-end before) before-end))
                      (setf before (make-log-segment id file))
                      (push before found)))))
    (setf found (nreverse found))
    ;; The records.
    (let ((highest 0))
      (loop for (segment . more) on found
            for file = (log-segment-file segment)
            do (%call-with-segment-fd
                file (if more +o-rdonly+ +o-rdwr+)
                (lambda (fd)
                  (let* ((size (%posix-file-size-fd fd))
                         (limit (if more (log-segment-end segment) size)))
                    (multiple-value-bind (end top count lowest)
                        (%scan-segment fd +log-header-size+
                                       (min limit size) highest nil)
                      (cond ((not more)
                             (when (< end size)
                               (%posix-ftruncate fd end))
                             ;; What a killed process left unflushed
                             ;; may be gone if this fails: say so.
                             (handler-case (%posix-fdatasync fd)
                               (error ()
                                 (%write-note directory)
                                 (error 'log-behind-data-error
                                        :location directory))))
                            ((/= end limit)
                             (error 'commit-log-damaged-error
                                    :file file :offset end
                                    :detail "a record is not whole")))
                      (setf (log-segment-end segment) end
                            (log-segment-records segment) count)
                      (when (plusp count)
                        (setf (log-segment-highest segment) top
                              (log-segment-lowest segment) lowest
                              highest top))))))))
    found))

(defun check-commit-log-readable (directory)
  "Signal COMMIT-LOG-DAMAGED-ERROR where an open of the log in
DIRECTORY, which is not open, would (%READ-SEGMENTS): a header that is
not whole, a segment that is missing, a record that is not whole in a
segment that is not the last.  Reads, and writes nothing: a restore
asks before it replaces the files whose commits the log would have to
bring back (GH #10120).  => the highest id it holds."
  (let ((found '()) (before nil) (highest 0))
    (loop for ((id . file) . more) on (%segment-files
                                       (uiop:ensure-directory-pathname
                                        directory))
          do (multiple-value-bind (before-id before-end)
                 (%call-with-segment-fd
                  file +o-rdonly+
                  (lambda (fd) (%read-segment-header fd id)))
               (cond ((null before-id)
                      (when (or more (< +log-header-size+ (%file-size file)))
                        (error 'commit-log-damaged-error
                               :file file :offset 0
                               :detail "its header is not whole")))
                     (t
                      (when before
                        (unless (= before-id (car before))
                          (error 'commit-log-damaged-error
                                 :file file :offset 16
                                 :detail "the segment before it is missing"))
                        (setf (third before) before-end))
                      (setf before (list id file nil))
                      (push before found)))))
    (loop for ((nil file end) . more) on (nreverse found)
          do (%call-with-segment-fd
              file +o-rdonly+
              (lambda (fd)
                (let* ((size (%posix-file-size-fd fd))
                       (limit (if more end size)))
                  (multiple-value-bind (stop top count)
                      (%scan-segment fd +log-header-size+
                                     (min limit size) highest nil)
                    (when (and more (/= stop limit))
                      (error 'commit-log-damaged-error
                             :file file :offset stop
                             :detail "a record is not whole"))
                    (when (plusp count)
                      (setf highest top)))))))
    highest))

(defun %retire-one (log mark keep)
  "Delete LOG's oldest segment when it is not the last, holds nothing
above the id MARK, and the segments after it that hold nothing above MARK
have KEEP octets of records or more; KEEP NIL: never.  => true when it
went.  The spec's section 17."
  (let* ((segments (commit-log-segments log))
         (oldest (first segments)))
    (when (and keep
               (rest segments)
               (<= (log-segment-highest oldest) mark)
               (<= keep
                   (loop for segment in (rest segments)
                         when (<= (log-segment-highest segment) mark)
                           sum (- (log-segment-end segment)
                                  +log-header-size+)))
               ;; Held by another program: the next time tries, and
               ;; nothing after it goes before it (GH #10091).
               (handler-case
                   (progn (%delete-file (log-segment-file oldest) :wait nil)
                          t)
                 (error () nil)))
      (pop (commit-log-segments log))
      t)))

(defun %retire-segments (log mark keep)
  "Delete what LOG may let go of by MARK and KEEP, the oldest first."
  (loop while (%retire-one log mark keep)))

(defun %starts-above (segments)
  (let* ((oldest (first segments))
         (number (1- (log-segment-id oldest)))
         (lowest (log-segment-lowest oldest)))
    (if (plusp lowest) (min number (1- lowest)) number)))

(defun %open-segment (log segment)
  "Have LOG append to SEGMENT, and let go of the descriptors it had.  LOG
is as it was when SEGMENT cannot be opened."
  (let* ((file (log-segment-file segment))
         (fd (%posix-reopen file +o-rdwr+))
         (flush-fd (handler-case (%posix-reopen file +o-wronly+)
                     (error (c)
                       (%posix-close fd)
                       (error c))))
         (old (list (commit-log-fd log) (commit-log-flush-fd log))))
    (setf (log-segment-room segment) (%posix-file-size-fd fd)
          (commit-log-fd log) fd
          (commit-log-flush-fd log) flush-fd
          (commit-log-origin log) (- (commit-log-appended log)
                                     (log-segment-end segment)))
    (dolist (descriptor old)
      (when descriptor
        (ignore-errors (%posix-close descriptor))))))

(defun %cut-room (log)
  "Cut the file of LOG's last segment, which it appends to, back to its
records.  With LOG's lock held.  A cut that fails is logged: no reader
goes by a file's length (GH #10090)."
  (let ((segment (first (last (commit-log-segments log)))))
    (when (and segment
               (commit-log-fd log)
               (< (log-segment-end segment) (log-segment-room segment)))
      (handler-case
          (progn
            (%posix-ftruncate (commit-log-fd log) (log-segment-end segment))
            (setf (log-segment-room segment) (log-segment-end segment)))
        (error (c)
          (log:warn "~A keeps its room past ~D octets: ~A"
                    (log-segment-file segment) (log-segment-end segment)
                    c))))))

(defun %close-segment (log)
  (when (commit-log-fd log)
    (%posix-close (shiftf (commit-log-fd log) nil))
    (%posix-close (shiftf (commit-log-flush-fd log) nil))))

(defun %write-segment (log before-end records)
  "Make the segment after LOG's last, with RECORDS, each (position head
body tail), and flush it and the directory.  Its header says that the last
one ends at BEFORE-END.  LOG is not changed.  => its LOG-SEGMENT."
  (let* ((before (first (last (commit-log-segments log))))
         ;; One above every id the log held: where it starts, once the
         ;; segments before this one are gone (the spec's section 17).
         (id (max (1+ (commit-log-highest-id log))
                  (if before
                      (1+ (log-segment-id before))
                      (1+ (commit-log-above log)))))
         (file (%log-segment-path (commit-log-directory log) id))
         (segment (make-log-segment id file)))
    (%call-with-segment-fd
     file (logior +o-creat+ +o-wronly+ +o-trunc+)
     (lambda (fd)
       (%posix-pwrite-octets
        fd (%segment-header id (if before (log-segment-id before) 0)
                            (if before before-end 0))
        0)
       (loop for (nil head body tail) in records
             do (dolist (part (list head body tail))
                  (when (plusp (length part))
                    (%posix-pwrite-octets fd part
                                          (log-segment-end segment))
                    (incf (log-segment-end segment) (length part))))
                (incf (log-segment-records segment)))
       (setf (log-segment-room segment) (log-segment-end segment))
       (%posix-fdatasync fd)))
    (%posix-fsync-directory (commit-log-directory log))
    (when records
      (setf (log-segment-highest segment) (commit-log-highest-id log)
            (log-segment-lowest segment)
            (%log-get (second (first records)) 13 8)))
    segment))

(defun %adopt-segment (log segment)
  "Have LOG go on in SEGMENT, which %WRITE-SEGMENT made."
  (%open-segment log segment)
  (setf (commit-log-segments log)
        (append (commit-log-segments log) (list segment))))

(defun %begin-segment (log)
  "Make a segment after LOG's last, which is flushed, and append there."
  (let ((before (first (last (commit-log-segments log)))))
    (%adopt-segment
     log (%write-segment log (and before (log-segment-end before)) '()))))

;;; --- The flush ------------------------------------------------------------
;;; One at a time, by whoever needs one first; it counts up to what was
;;; appended when it began (docs/tla/README.md, "FlushTo").

(defun %log-wait (log)
  "Wait, with LOG's lock held, for a flush to end, or a moment."
  ;; After the time, SBCL returns without the lock; the caller only
  ;; lets go of it then, and looks again.
  #+sbcl (sb-thread:condition-wait (commit-log-flushed-cv log)
                                   (commit-log-lock log) :timeout 0.1)
  #-sbcl (holding-off-interrupts
           (bt:release-lock (commit-log-lock log))
           (sleep 0.0002)
           (bt:acquire-lock (commit-log-lock log))))

(defun %log-wake (log)
  (declare (ignorable log))
  #+sbcl (sb-thread:condition-broadcast (commit-log-flushed-cv log))
  #-sbcl nil)

(defun %write-note (directory)
  "Say in DIRECTORY that its log is in doubt, and in which boot of the
machine: after a restart the store can be restored from its checkpoint
(%LOG-NOTE-KIND, GH #10120).  An error is logged: then nothing says so
after a restart."
  (let ((note (merge-pathnames *log-in-doubt-name* directory)))
    (flet ((try (function path)
             (handler-case (funcall function path)
               (error (c)
                 (log:error "~A may not be on the disk (~A): then nothing ~
says after a restart that the commit log may be behind the store's data"
                            note c)))))
      (try (lambda (note)
             (with-open-file (out note :direction :output
                                       :if-exists :supersede
                                       :if-does-not-exist :create)
               (let ((boot (boot-identity)))
                 (when boot (write-line boot out)))))
           note)
      ;; Both, whatever the first did: POSIX keeps a name by its
      ;; directory's flush, and Windows does not say that it does
      ;; (GH #10091).
      (try '%posix-fsync-file note)
      (try '%posix-fsync-directory directory))))

(defun commit-log-feed-p (directory)
  "True when the commit log in DIRECTORY is a feed (*LOG-FEED-NAME*)."
  (and (probe-file (merge-pathnames *log-feed-name* directory)) t))

(defun note-commit-log-feed (directory)
  "Say in DIRECTORY that its commit log is a feed, for every later open."
  (unless (commit-log-feed-p directory)
    (let ((note (merge-pathnames *log-feed-name* directory)))
      (%posix-close (%posix-open note (logior +o-creat+ +o-wronly+)))
      (%posix-fsync-file note)
      (%posix-fsync-directory directory))))

(defun %rewrite-unflushed (log)
  "Write LOG's unflushed records to a new segment that says where the
flushed ones end, and take the note away.  Nobody appends meanwhile."
  (bt:with-lock-held ((commit-log-lock log))
    (let* ((old (first (last (commit-log-segments log))))
           (end (max +log-header-size+
                     (- (commit-log-flushed log) (commit-log-origin log))))
           (records (sort (copy-list (commit-log-kept log)) #'<
                          :key #'first))
           (segment (%write-segment log end records)))
      (setf (log-segment-end old) end
            (commit-log-kept log) '())
      ;; The log is whole again: the note goes before anything else can
      ;; fail.
      (%delete-file (merge-pathnames *log-in-doubt-name*
                                     (commit-log-directory log)))
      (%posix-fsync-directory (commit-log-directory log))
      ;; IN-DOUBT stays: what was not flushed before is not known to
      ;; its commits to be.  Nothing more is appended, so SEGMENT need
      ;; not open; another program may have it, on Windows.
      (handler-case (%adopt-segment log segment)
        (error (c)
          (log:warn "~A is written, and cannot be opened: ~A"
                    (log-segment-file segment) c))))))

(defun %mark-stopped (log cause)
  "Have LOG take no more records.  With its lock held.  => true the
first time: then %ANNOUNCE-STOP is owed, without the lock."
  (unless (commit-log-stopped log)
    (setf (commit-log-stopped log) cause)
    t))

(defun %announce-stop (log)
  (log:error "The commit log in ~A takes no more records: ~A"
             (commit-log-directory log) (commit-log-stopped log))
  (when (commit-log-on-stop log)
    (funcall (commit-log-on-stop log) (commit-log-stopped log))))

(defun %stop-log (log cause)
  "Have LOG take no more records, and say so once."
  (when (bt:with-lock-held ((commit-log-lock log))
          (%mark-stopped log cause))
    (%announce-stop log)))

(defun %flush-turn (log goal goal-id fd)
  "Flush LOG through FD, its flushing descriptor when this thread set
FLUSHING-P, and count it to the position GOAL and the id GOAL-ID.  =>
true unless it failed: then LOG is in doubt and stopped, and what it had
not flushed is written to a new segment.  Interrupts are held off."
  (let ((failure nil) (first nil) (announce nil) (settled nil))
    (unwind-protect
         (progn
           (handler-case (%posix-fdatasync fd)
             (error (c) (setf failure c)))
           (bt:with-lock-held ((commit-log-lock log))
             (cond ((not failure)
                    (when (< (commit-log-flushed log) goal)
                      (setf (commit-log-flushed log) goal
                            (commit-log-flushed-id log) goal-id))
                    (setf (commit-log-kept log)
                          (delete-if (lambda (kept) (<= (first kept) goal))
                                     (commit-log-kept log))))
                   ;; In the hold that ends the turn: no other thread
                   ;; may flush this descriptor again, nor append
                   ;; (GH #10077; spec, section 5).  The note first.
                   ((not (commit-log-in-doubt log))
                    (setf first t
                          (commit-log-in-doubt log) t)
                    (%write-note (commit-log-directory log))
                    (setf announce (%mark-stopped log failure))))
             (setf (commit-log-flushing-p log) nil
                   settled t)
             (%log-wake log)))
      ;; A way out that was not foreseen must not leave the turn taken.
      (unless settled
        (bt:with-lock-held ((commit-log-lock log))
          (setf (commit-log-flushing-p log) nil)
          (%log-wake log))))
    (when announce
      (%announce-stop log))
    (when first
      (handler-case
          (funcall (commit-log-with-lock log)
                   (lambda () (%rewrite-unflushed log)))
        (error (c)
          (log:error "The commit log in ~A may be behind the store's ~
data: what it had not flushed could not be written again (~A)"
                     (commit-log-directory log) c))))
    (not failure)))

(defun %flush-once (log &optional always upto)
  "Make a flush of LOG, unless another thread is in one; with ALWAYS, once
that one has ended.  With UPTO, a position, none is made when the log is
flushed that far by then.  => NIL when it failed or the log is in doubt."
  (holding-off-interrupts
    (let ((goal nil) (goal-id nil) (fd nil))
      (loop
        (bt:with-lock-held ((commit-log-lock log))
          (cond ((commit-log-in-doubt log) (return))
                ((and upto (<= upto (commit-log-flushed log))) (return))
                ((not (commit-log-flushing-p log))
                 ;; The descriptor too: a new segment changes it.
                 (setf (commit-log-flushing-p log) t
                       goal (commit-log-appended log)
                       goal-id (commit-log-appended-id log)
                       fd (commit-log-flush-fd log))
                 (return))
                (always (%log-wait log))
                (t (return)))))
      (cond (goal (%flush-turn log goal goal-id fd))
            (t (not (commit-log-in-doubt log)))))))

(defun %not-durable (log)
  (error 'commit-not-durable :cause (commit-log-stopped log)))

;; Tests swap these; ECL would compile a same-file call directly.
(declaim (notinline commit-log-await commit-log-flush commit-log-append
                    %write-segment commit-log-retire))

(defun commit-log-await (log position)
  "Return once LOG is flushed to POSITION.  The first thread that needs a
flush makes it, the others wait for it.  Signals COMMIT-NOT-DURABLE when
a flush has failed and POSITION was not flushed before it.  A caller
that is told to leave meanwhile leaves the flush to the log's thread."
  (let ((done nil))
    (unwind-protect
         (loop
           (when (bt:with-lock-held ((commit-log-lock log))
                   (cond ((<= position (commit-log-flushed log))
                          (setf done t)
                          (return))
                         ((commit-log-in-doubt log) (%not-durable log))
                         ;; And look again: that flush may have passed it.
                         ((commit-log-flushing-p log) (%log-wait log) nil)
                         (t t)))
             (unless (%flush-once log nil position)
               (%not-durable log))))
      (unless (or done (commit-log-in-doubt log))
        (commit-log-flush-soon log)))))

(defun commit-log-flush (log)
  "Flush LOG now, to all that is appended.  => that position.  Signals
COMMIT-NOT-DURABLE when a flush fails."
  (let ((position (commit-log-appended log)))
    (commit-log-await log position)
    position))

(defun commit-log-flush-due (log)
  "Flush LOG to all that is appended now, after a flush under way if
there is one: that one began before the last record, perhaps."
  (%flush-once log t (commit-log-appended log)))

;;; The store's own thread, for commits that return before their flush.

(defun %retire-in-thread (log)
  "Ask LOG's function what may go, and let it go."
  (handler-case
      (multiple-value-bind (mark keep)
          (funcall (commit-log-retire-function log))
        (when mark
          (commit-log-retire log mark :keep keep)))
    (error (c)
      (log:error "The commit log in ~A, retiring: ~A"
                 (commit-log-directory log) c))))

(defun %flusher-loop (log)
  (loop
    (bt:wait-on-semaphore (commit-log-flusher-wake log))
    (when (commit-log-closed-p log)
      (return))
    (when (bt:with-lock-held ((commit-log-lock log))
            (commit-log-flush-wanted log))
      ;; The interval, which a close cuts short.
      (when (bt:wait-on-semaphore (commit-log-flusher-quit log)
                                  :timeout *log-flush-interval*)
        (return))
      (bt:with-lock-held ((commit-log-lock log))
        (setf (commit-log-flush-wanted log) nil))
      (handler-case (commit-log-flush-due log)
        (error (c)
          (log:error "The commit log in ~A: ~A"
                     (commit-log-directory log) c))))
    ;; A retirement waits for no interval, and a close for it.
    (when (bt:with-lock-held ((commit-log-lock log))
            (and (shiftf (commit-log-retire-wanted log) nil)
                 (not (commit-log-closed-p log))))
      (%retire-in-thread log))))

(defun %wake-thread-p (log)
  "Have LOG a thread of its own, which the close ends.  With LOG's lock
held.  => true."
  (unless (commit-log-flusher log)
    (setf (commit-log-flusher log)
          (bt:make-thread (lambda () (%flusher-loop log))
                          :name "commit log flush")))
  t)

(defun commit-log-flush-soon (log)
  "Have LOG flushed within *LOG-FLUSH-INTERVAL* seconds by a thread of
its own, which the first call starts and the close ends."
  (when (bt:with-lock-held ((commit-log-lock log))
          (unless (or (commit-log-flush-wanted log)
                      (commit-log-in-doubt log)
                      (commit-log-closed-p log))
            (setf (commit-log-flush-wanted log) t)
            (%wake-thread-p log)))
    (bt:signal-semaphore (commit-log-flusher-wake log))))

(defun commit-log-retire-soon (log)
  "Have LOG's thread ask its function what may go, soon.  A second
call before it has is one; a log without the function, or closed, is left
alone.  GH #10080."
  (when (bt:with-lock-held ((commit-log-lock log))
          (unless (or (null (commit-log-retire-function log))
                      (commit-log-retire-wanted log)
                      (commit-log-closed-p log))
            (setf (commit-log-retire-wanted log) t)
            (%wake-thread-p log)))
    (bt:signal-semaphore (commit-log-flusher-wake log))))

(defun %end-flusher (log)
  "End LOG's thread, once it is out of a flush.  LOG is closed."
  (let ((thread (shiftf (commit-log-flusher log) nil)))
    (when thread
      (bt:signal-semaphore (commit-log-flusher-quit log))
      (bt:signal-semaphore (commit-log-flusher-wake log))
      ;; One that was ended from outside is no reason not to close.
      (ignore-errors (bt:join-thread thread)))))

;;; --- Open, append, read, close --------------------------------------------


(defun open-commit-log (directory &key (mark 0) (keep 0) (above 0)
                                    (with-lock #'funcall) on-stop retire)
  "Open the commit log in DIRECTORY, made if it is not there.  The last
segment is cut at its first record that is not whole and flushed; the
segments wholly at or below the id MARK go, but KEEP octets of them
\(NIL: none goes); a new segment is begun.  A log that is made here is
for a store that holds every id up to ABOVE.  WITH-LOCK is called with a
function to run while nobody appends, ON-STOP with the cause when the
log stops.  RETIRE, a function of no arguments, is what the log's thread
calls when a segment may have become free: it retires, or => a mark and
a size for the thread to retire by, or NIL.  Signals
LOG-BEHIND-DATA-ERROR for a log whose flush failed,
COMMIT-LOG-DAMAGED-ERROR for a fault in a segment that is not the last."
  (let ((directory (uiop:ensure-directory-pathname directory)))
    (ensure-directories-exist directory)
    (when (probe-file (merge-pathnames *log-in-doubt-name* directory))
      (error 'log-behind-data-error :location directory))
    (let* ((segments (%read-segments directory))
           (log (%make-commit-log
                 :directory directory :segments segments
                 :with-lock with-lock :on-stop on-stop
                 :retire-function retire :above above
                 :highest-id (reduce #'max segments
                                     :key #'log-segment-highest
                                     :initial-value 0)))
           (last (first (last segments))))
      ;; What was found is flushed: %READ-SEGMENTS saw to it.
      (setf (commit-log-appended-id log) (commit-log-highest-id log)
            (commit-log-flushed-id log) (commit-log-highest-id log))
      (%retire-segments log mark keep)
      (if (and last (zerop (log-segment-records last)))
          (%open-segment log last)
          (%begin-segment log))
      log)))

(defun %roll-segment (log)
  "Flush LOG's last segment and go on in another.  The new one is made
first: when it cannot be, LOG is as it was, and the append is refused.
Part of it may be on the disk then, so the roll is owed: no record goes
to the last segment before it is made again."
  (unless (%flush-once log t)
    (error 'log-append-error :cause (commit-log-stopped log)))
  (setf (commit-log-roll-owed log) t)
  (let ((segment (handler-case
                     (%write-segment
                      log (log-segment-end
                           (first (last (commit-log-segments log))))
                      '())
                   (error (c) (error 'log-append-error :cause c)))))
    ;; No flush is under way while the descriptors change: one that
    ;; has its turn has the old one.
    (loop
      (when (bt:with-lock-held ((commit-log-lock log))
              (cond ((commit-log-flushing-p log) (%log-wait log) nil)
                    (t (%cut-room log)
                       (handler-case (%adopt-segment log segment)
                         (error (c)
                           (error 'log-append-error :cause c)))
                       (setf (commit-log-roll-owed log) nil)
                       t)))
        (return)))
    ;; The segment that was left may be free to go (GH #10080).
    (commit-log-retire-soon log)))

;;; A memory graph's checkpoint (GH #10079; the spec's section 8): the
;;; records its image holds go at once.  Not for a log that feeds: a
;;; reader may be in an earlier segment.

(defun commit-log-begin-segment (log)
  "Flush LOG and go on in a new segment, unless its last holds no
record.  The caller keeps appends out, and interrupts off.  Signals
COMMIT-NOT-DURABLE when the flush fails, LOG-APPEND-ERROR when the
segment cannot be made: LOG is then as it was, and its next append
makes the segment first."
  (commit-log-flush log)
  (when (or (commit-log-roll-owed log)
            (plusp (log-segment-records
                    (first (last (commit-log-segments log))))))
    (%roll-segment log)))

(defun commit-log-retire (log mark &key (keep 0))
  "Delete LOG's segments that hold nothing above the id MARK, but the
last and KEEP octets of them, the oldest first (%RETIRE-ONE).  => how
many went.  The log's lock is held for one delete at a time."
  (loop while (bt:with-lock-held ((commit-log-lock log))
                (%retire-one log mark keep))
        count t))

(defun commit-log-octets-below (log mark)
  "The octets of records in LOG's segments that hold nothing above the id
MARK."
  (bt:with-lock-held ((commit-log-lock log))
    (loop for segment in (commit-log-segments log)
          when (<= (log-segment-highest segment) mark)
            sum (- (log-segment-end segment) +log-header-size+))))

(defun commit-log-starts-above (log)
  "The id below which a reader of LOG would miss a record: one less than
its oldest segment's number, or than that segment's first id when a
stopped log wrote it.  The spec's section 17."
  (bt:with-lock-held ((commit-log-lock log))
    (%starts-above (commit-log-segments log))))

(defun delete-commit-log-segments (directory)
  "Delete every segment of the log in DIRECTORY, which is not open, the
oldest first: what a kill or an error leaves is a log that opens."
  (loop for (nil . file) in (%segment-files
                             (uiop:ensure-directory-pathname directory))
        do (%delete-file file)))

(defun %undo-append (log offset cause)
  "Cut LOG back to OFFSET, where a record that could not be written
began, flush that, and refuse the commit.  A cut that fails stops LOG."
  (handler-case (%posix-ftruncate (commit-log-fd log) offset)
    (error (c)
      (%stop-log log c)
      (%not-durable log)))
  ;; The cut took the segment's room too (GH #10090).
  (setf (log-segment-room (first (last (commit-log-segments log)))) offset)
  ;; Or a power loss brings the record back (docs/tla, "SealUndo").
  (unless (%flush-once log t)
    (%not-durable log))
  (error 'log-append-error :cause cause))

(defun %room-wanted (end upto)
  "The length for a segment whose records end at END and whose next
record ends at UPTO: twice END, at most a step past it, and UPTO at
least, as a multiple of *LOG-ROOM-FIRST*."
  (* *log-room-first*
     (ceiling (max upto (min (* 2 end) (+ end *log-room-step*)))
              *log-room-first*)))

(defun %give-room (log segment upto)
  "Give SEGMENT, LOG's last, room for a record that ends at UPTO and
past it: zeros from UPTO to a boundary ahead, so that the record's own
octets are written once.  Nothing is flushed for them: the record's
flush takes them along (GH #10090)."
  (let ((wanted (%room-wanted (log-segment-end segment) upto)))
    (when (< upto wanted)
      (%posix-pwrite-octets (commit-log-fd log)
                            (make-byte-vector (- wanted upto)) upto))
    (setf (log-segment-room segment) wanted)))

(defun commit-log-append (log id body body-crc
                          &key (kind +log-transaction+) tail)
  "Append a record of KIND to LOG: ID, above every id in it; BODY, a
simple octet vector, and TAIL, another or NIL, which follows it;
BODY-CRC, the CRC-32C of the two.  The caller keeps other appends out,
and interrupts off.  => the position after the record.
Signals LOG-APPEND-ERROR when nothing was appended (a full disk, also
where a new segment was to be made; a log that has stopped),
COMMIT-NOT-DURABLE when that is not known, and a plain error for an ID
that is not above the log's."
  (when (or (commit-log-stopped log) (commit-log-in-doubt log))
    (error 'log-append-error :cause (commit-log-stopped log)))
  (unless (> id (commit-log-highest-id log))
    (error "The commit log holds transaction ~D: ~D cannot follow it"
           (commit-log-highest-id log) id))
  (let ((segment (first (last (commit-log-segments log)))))
    (when (or (commit-log-roll-owed log)
              (and (<= *log-segment-size* (log-segment-end segment))
                   (plusp (log-segment-records segment))))
      (%roll-segment log)
      (setf segment (first (last (commit-log-segments log)))))
    (let* ((head (make-byte-vector +log-record-head+))
           (offset (log-segment-end segment))
           (octets (+ +log-record-head+ (length body) (length tail))))
      (%log-put head 0 8 (- octets 8))
      (%log-put head 8 4 (record-crc body-crc kind id))
      (setf (aref head 12) kind)
      (%log-put head 13 8 id)
      (handler-case
          (let ((at offset))
            (when (< (log-segment-room segment) (+ offset octets))
              (%give-room log segment (+ offset octets)))
            (dolist (part (list head body tail))
              (when (plusp (length part))
                (%posix-pwrite-octets (commit-log-fd log) part at)
                (incf at (length part)))))
        (error (c) (%undo-append log offset c)))
      (incf (log-segment-end segment) octets)
      (when (= 1 (incf (log-segment-records segment)))
        (setf (log-segment-lowest segment) id))
      (setf (log-segment-highest segment) id
            (commit-log-highest-id log) id)
      ;; The id with its position: a flush counts to both.
      (bt:with-lock-held ((commit-log-lock log))
        (let ((position (+ (commit-log-appended log) octets)))
          (push (list position head body tail) (commit-log-kept log))
          (setf (commit-log-appended-id log) id
                (commit-log-appended log) position))))))

(defun map-commit-log (function log &key (above 0) upto from)
  "Call FUNCTION with the id, the kind and the body of each record of LOG
with ABOVE < id <= UPTO, in order.  UPTO NIL is all that its segments
hold: beside an append, give an id at or below the appended one.  => a
place; given as FROM with ABOVE the last id read, the read goes on there
instead of at the oldest segment.  Signals
COMMIT-LOG-SEGMENT-GONE-ERROR when FROM's segment was retired and held a
record above ABOVE; a reader that had all of it reads on in what is left."
  (let* ((all (bt:with-lock-held ((commit-log-lock log))
                (commit-log-segments log)))
         (found (and from (member (car from) all :key #'log-segment-id)))
         (seen above)
         (place from))
    (when (and from (not found) (< above (%starts-above all)))
      (error 'commit-log-segment-gone-error :segment (car from)))
    (loop for (segment . later) on (or found all)
          for start = (if (and found (eq segment (first found)))
                          (cdr from)
                          +log-header-size+)
          ;; An earlier segment that holds nothing wanted is not opened:
          ;; it may be gone by now (GH #10080).
          unless (and later (<= (log-segment-highest segment) seen))
            do (let ((whole-p nil))
                 (%call-with-segment-fd
                  (log-segment-file segment) +o-rdonly+
                  (lambda (fd)
                    ;; The last segment's end moves: its size bounds the
                    ;; read, and UPTO what is taken.
                    (let* ((limit (if later
                                      (log-segment-end segment)
                                      (%posix-file-size-fd fd)))
                           (end (%scan-segment
                                 fd start limit 0
                                 (lambda (id kind body)
                                   (when (> id seen)
                                     (setf seen id)
                                     (funcall function id kind body)))
                                 upto)))
                      (setf place (cons (log-segment-id segment) end)
                            whole-p (<= limit end)))))
                 (unless whole-p (return))))
    place))

(defun commit-log-octets-above (log id)
  "How many octets LOG's records above ID take."
  (let ((octets 0))
    (map-commit-log (lambda (id kind body)
                      (declare (ignore id kind))
                      (incf octets (+ +log-record-head+ (length body))))
                    log :above id)
    octets))

(defun %log-wait-for (log seconds)
  "Wait, with LOG's lock held, for a flush to end, or SECONDS."
  #+sbcl (sb-thread:condition-wait (commit-log-flushed-cv log)
                                   (commit-log-lock log) :timeout seconds)
  #-sbcl (holding-off-interrupts
           (bt:release-lock (commit-log-lock log))
           (sleep (min seconds 0.01))
           (bt:acquire-lock (commit-log-lock log))))

(defun commit-log-wait-flushed (log id seconds)
  "Return once LOG's flushed id is above ID, or SECONDS have passed, or
no flush will come: LOG is in doubt, or closed.  => the flushed id."
  (let ((end (+ (get-internal-real-time)
                (* seconds internal-time-units-per-second))))
    (loop
      (let ((left (/ (- end (get-internal-real-time))
                     internal-time-units-per-second)))
        (bt:with-lock-held ((commit-log-lock log))
          (when (or (< id (commit-log-flushed-id log))
                    (commit-log-in-doubt log)
                    (commit-log-closed-p log)
                    (<= left 0))
            (return (commit-log-flushed-id log)))
          ;; In short waits: a close wakes nobody.
          (%log-wait-for log (min left 0.1)))))))

(defun close-commit-log (log &key (mark 0) (keep 0))
  "Flush LOG, cut its last segment to its records, let go of its files,
and delete the segments wholly at or below the id MARK but the last and
KEEP octets of them (NIL: none).  A second call does nothing.  When the
flush fails here and what it left cannot be written again, the note of
it stays, and the next open refuses."
  (unless (commit-log-closed-p log)
    (setf (commit-log-closed-p log) t)
    (%end-flusher log)
    (unwind-protect
         (when (< (commit-log-flushed log) (commit-log-appended log))
           (%flush-once log t))
      (bt:with-lock-held ((commit-log-lock log))
        ;; A log that stopped keeps its file as it is: the next open
        ;; reads what is whole there, and cuts.
        (unless (commit-log-stopped log)
          (%cut-room log))
        (%close-segment log)))
    (unless (commit-log-in-doubt log)
      (%retire-segments log mark keep))))
