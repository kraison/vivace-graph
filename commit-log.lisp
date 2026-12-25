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
;;;; little-endian.

(in-package :graph-db)

(alexandria:define-constant +log-magic+
    (map '(simple-array (unsigned-byte 8) (*)) #'char-code "VGLOG001")
  :test #'equalp)
(defconstant +log-header-size+ 40)
(defconstant +log-record-head+ 21)
(defconstant +log-transaction+ 1 "The kind of a transaction's record.")
(defparameter *log-in-doubt-name* "log-in-doubt"
  "The file that says a flush of the log failed.")

(defstruct (log-segment (:constructor make-log-segment (id file)))
  id
  file
  (end +log-header-size+)               ; after its last whole record
  (highest 0)                           ; the highest id in it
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
  with-lock
  on-stop
  closed-p)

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

(defun %scan-segment (fd from limit above function)
  "Call FUNCTION with the id, the kind and the body of each whole record
of the segment open as FD from the octet FROM to LIMIT, as long as the
ids rise above ABOVE.  => where the last of them ends, the highest id,
their number."
  (let ((offset from) (highest above) (count 0))
    (loop
      (let* ((head (and (<= (+ offset +log-record-head+) limit)
                        (%log-read fd offset +log-record-head+)))
             (length (and head (%log-get head 0 8)))
             (end (and length (+ offset 8 length)))
             (body (and length
                        (<= 13 length)
                        (<= end limit)
                        (%log-read fd (+ offset +log-record-head+)
                                   (- length 13))))
             (kind (and body (aref head 12)))
             (id (and body (%log-get head 13 8))))
        (unless (and body
                     (> id highest)
                     (= (%log-get head 8 4)
                        (record-crc (crc32c body) kind id)))
          (return (values offset highest count)))
        (when function (funcall function id kind body))
        (setf offset end highest id)
        (incf count)))))

(defun %call-with-segment-fd (file flags function)
  (let ((fd (%posix-open (%native-path file) flags)))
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
                      (when more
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
                    (multiple-value-bind (end top count)
                        (%scan-segment fd +log-header-size+
                                       (min limit size) highest nil)
                      (cond ((not more)
                             (when (< end size)
                               (%posix-ftruncate fd end))
                             (%posix-fdatasync fd))
                            ((/= end limit)
                             (error 'commit-log-damaged-error
                                    :file file :offset end
                                    :detail "a record is not whole")))
                      (setf (log-segment-end segment) end
                            (log-segment-records segment) count)
                      (when (plusp count)
                        (setf (log-segment-highest segment) top
                              highest top))))))))
    found))

(defun %retire-segments (log mark)
  "Delete LOG's segments that hold nothing above MARK, but the last."
  (loop while (and (rest (commit-log-segments log))
                   (<= (log-segment-highest
                        (first (commit-log-segments log)))
                       mark))
        do (handler-case
               (%delete-file (log-segment-file
                              (first (commit-log-segments log)))
                             :wait nil)
             ;; Held by another program: the next open or close tries.
             (error () (return)))
           (pop (commit-log-segments log))))

(defun %open-segment (log segment)
  "Have LOG append to SEGMENT, its last."
  (let ((file (%native-path (log-segment-file segment))))
    (setf (commit-log-fd log) (%posix-open file +o-rdwr+)
          (commit-log-flush-fd log) (%posix-open file +o-wronly+)
          (commit-log-origin log) (- (commit-log-appended log)
                                     (log-segment-end segment)))))

(defun %close-segment (log)
  (when (commit-log-fd log)
    (%posix-close (shiftf (commit-log-fd log) nil))
    (%posix-close (shiftf (commit-log-flush-fd log) nil))))

(defun %begin-segment (log)
  "Make a segment after LOG's last, which is flushed, and append there."
  (let* ((before (first (last (commit-log-segments log))))
         (id (max (1+ (commit-log-highest-id log))
                  (if before (1+ (log-segment-id before)) 0)))
         (file (%log-segment-path (commit-log-directory log) id))
         (segment (make-log-segment id file)))
    (%call-with-segment-fd
     file (logior +o-creat+ +o-wronly+ +o-trunc+)
     (lambda (fd)
       (%posix-pwrite-octets
        fd (%segment-header id
                            (if before (log-segment-id before) 0)
                            (if before (log-segment-end before) 0))
        0)
       (%posix-fdatasync fd)))
    (%posix-fsync-directory (commit-log-directory log))
    (setf (commit-log-segments log)
          (append (commit-log-segments log) (list segment)))
    (%open-segment log segment)))

;;; --- Open, append, read, close --------------------------------------------

(defun open-commit-log (directory &key (mark 0) (with-lock #'funcall)
                                    on-stop)
  "Open the commit log in DIRECTORY, made if it is not there.  The last
segment is cut at its first record that is not whole and flushed; the
segments wholly at or below the id MARK go; a new segment is begun.
WITH-LOCK is called with a function to run while nobody appends, ON-STOP
with the cause when the log stops.  Signals LOG-BEHIND-DATA-ERROR for a
log whose flush failed, COMMIT-LOG-DAMAGED-ERROR for a fault in a segment
that is not the last."
  (let ((directory (uiop:ensure-directory-pathname directory)))
    (ensure-directories-exist directory)
    (when (probe-file (merge-pathnames *log-in-doubt-name* directory))
      (error 'log-behind-data-error :location directory))
    (let* ((segments (%read-segments directory))
           (log (%make-commit-log
                 :directory directory :segments segments
                 :with-lock with-lock :on-stop on-stop
                 :highest-id (reduce #'max segments
                                     :key #'log-segment-highest
                                     :initial-value 0)))
           (last (first (last segments))))
      (%retire-segments log mark)
      (if (and last (zerop (log-segment-records last)))
          (%open-segment log last)
          (%begin-segment log))
      log)))

(defun %roll-segment (log)
  "Flush LOG's last segment and begin another."
  (%posix-fdatasync (commit-log-flush-fd log))
  (setf (commit-log-flushed log) (commit-log-appended log))
  (%close-segment log)
  (%begin-segment log))

(defun commit-log-append (log id body body-crc)
  "Append a transaction's record to LOG: ID, above every id in it; BODY,
a simple octet vector; BODY-CRC, its CRC-32C.  The caller keeps other
appends out.  => the position after the record."
  (unless (> id (commit-log-highest-id log))
    (error "The commit log holds transaction ~D: ~D cannot follow it"
           (commit-log-highest-id log) id))
  (let ((segment (first (last (commit-log-segments log)))))
    (when (and (<= *log-segment-size* (log-segment-end segment))
               (plusp (log-segment-records segment)))
      (%roll-segment log)
      (setf segment (first (last (commit-log-segments log)))))
    (let* ((head (make-byte-vector +log-record-head+))
           (offset (log-segment-end segment))
           (octets (+ +log-record-head+ (length body))))
      (%log-put head 0 8 (+ 13 (length body)))
      (%log-put head 8 4 (record-crc body-crc +log-transaction+ id))
      (setf (aref head 12) +log-transaction+)
      (%log-put head 13 8 id)
      (%posix-pwrite-octets (commit-log-fd log) head offset)
      (when (plusp (length body))
        (%posix-pwrite-octets (commit-log-fd log) body
                              (+ offset +log-record-head+)))
      (incf (log-segment-end segment) octets)
      (incf (log-segment-records segment))
      (setf (log-segment-highest segment) id
            (commit-log-highest-id log) id)
      (incf (commit-log-appended log) octets))))

(defun map-commit-log (function log &key (above 0))
  "Call FUNCTION with the id, the kind and the body of each record of LOG
whose id is above ABOVE, in order."
  (dolist (segment (commit-log-segments log))
    (when (> (log-segment-highest segment) above)
      (%call-with-segment-fd
       (log-segment-file segment) +o-rdonly+
       (lambda (fd)
         (%scan-segment fd +log-header-size+ (log-segment-end segment) 0
                        (lambda (id kind body)
                          (when (> id above)
                            (funcall function id kind body)))))))))

(defun commit-log-octets-above (log id)
  "How many octets LOG's records above ID take."
  (let ((octets 0))
    (map-commit-log (lambda (id kind body)
                      (declare (ignore id kind))
                      (incf octets (+ +log-record-head+ (length body))))
                    log :above id)
    octets))

(defun close-commit-log (log &key (mark 0))
  "Flush LOG, let go of its files, and delete the segments wholly at or
below the id MARK but the last.  A second call does nothing."
  (unless (commit-log-closed-p log)
    (setf (commit-log-closed-p log) t)
    (unwind-protect
         (when (< (commit-log-flushed log) (commit-log-appended log))
           (%posix-fdatasync (commit-log-flush-fd log))
           (setf (commit-log-flushed log) (commit-log-appended log)))
      (%close-segment log))
    (%retire-segments log mark)))
