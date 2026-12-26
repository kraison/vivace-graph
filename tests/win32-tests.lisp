;;;; What only Windows can show of win32.lisp (GH #10003); what every
;;;; platform must keep is in posix-tests.lisp and mmap-paths-tests.lisp.
(in-package #:graph-db/test)

(def-suite w32-suite :in graph-db-suite
  :description "The Windows calls under the engine.")
(in-suite w32-suite)

;;; ---------------------------------------------------------------------------
;;; A virus scanner or the search indexer opens a new file for a moment,
;;; and Windows refuses a rename meanwhile (error 32).  A Lisp stream on
;;; the target stands in for one: it does not share delete access.
;;; ---------------------------------------------------------------------------

(defun %w32-seconds (function)
  "FUNCTION's run time, and the WIN32-ERROR it signalled, or NIL."
  (let* ((start (get-internal-real-time))
         (e (handler-case (progn (funcall function) nil)
              (graph-db::win32-error (e) e))))
    (values (/ (- (get-internal-real-time) start)
               (float internal-time-units-per-second))
            e)))

(test w32-rename-waits-for-a-holder
  "The rename succeeds once the other program lets go."
  (with-temp-directory (dir)
    (let ((from (merge-pathnames "from.bin" dir))
          (to (merge-pathnames "to.bin" dir)))
      (%w32-octet-file from 1 2 3)
      (%w32-octet-file to 9)
      (let* ((holder (open to :element-type '(unsigned-byte 8)))
             (thread (bordeaux-threads:make-thread
                      (lambda () (sleep 0.3) (close holder)))))
        (multiple-value-bind (seconds e)
            (%w32-seconds (lambda () (graph-db::%posix-rename from to)))
          (bordeaux-threads:join-thread thread)
          (is (null e) "refused: ~A" e)
          (is (<= 0.2 seconds) "did not wait: ~A s" seconds)))
      (is (equalp (%octets 1 2 3) (%file-octets to)))
      (is (null (probe-file from))))))

(test w32-rename-gives-up
  "Held for longer than a second: an error that names both, and both
files as they were."
  (with-temp-directory (dir)
    (let ((from (merge-pathnames "from.bin" dir))
          (to (merge-pathnames "to.bin" dir)))
      (%w32-octet-file from 1 2 3)
      (%w32-octet-file to 9)
      (with-open-file (holder to :element-type '(unsigned-byte 8))
        (declare (ignorable holder))
        (multiple-value-bind (seconds e)
            (%w32-seconds (lambda () (graph-db::%posix-rename from to)))
          (is (<= 0.9 seconds 3.0) "gave up after ~A s" seconds)
          (is-true e "the rename must signal")
          (when e
            (is (= 32 (graph-db::win32-error-code e)))
            (is (search "to.bin" (princ-to-string e)))
            (is (search "from.bin" (princ-to-string e))))))
      (is (equalp (%octets 9) (%file-octets to)))
      (is (equalp (%octets 1 2 3) (%file-octets from))))))

(defun %w32-hold (path &optional (share 3))
  "A handle on PATH, a file or a folder, that forbids its delete.  SHARE is
what others may: 1 is to read, 2 to write."
  (graph-db::%with-wide-string (name (graph-db::%native-path path))
    (cffi:foreign-funcall "CreateFileW"
                          :pointer name
                          :uint32 #x80000000 ; to read
                          :uint32 share
                          :pointer (cffi:null-pointer)
                          :uint32 3 ; one that exists
                          :uint32 #x02000000 ; a folder too
                          :int64 0 :int64)))

(test w32-what-is-held-for-a-moment-is-waited-for
  "A new file being renamed, and a file and a folder being deleted."
  (with-temp-directory (dir)
    (let ((new (merge-pathnames "new.bin" dir))
          (to (merge-pathnames "to.bin" dir))
          (folder (merge-pathnames "folder/" dir)))
      (flet ((waits (path function)
               (let* ((handle (%w32-hold path))
                      (thread (bordeaux-threads:make-thread
                               (lambda ()
                                 (sleep 0.3)
                                 (graph-db::%posix-close handle)))))
                 (is (/= -1 handle))
                 (multiple-value-bind (seconds e) (%w32-seconds function)
                   (bordeaux-threads:join-thread thread)
                   (is (null e) "~A refused: ~A" path e)
                   (is (<= 0.2 seconds) "~A: only ~A s" path seconds)))))
        (%w32-octet-file new 1 2 3)
        (waits new (lambda () (graph-db::%posix-rename new to)))
        (is (equalp (%octets 1 2 3) (%file-octets to)))
        (waits to (lambda () (graph-db::%posix-unlink to)))
        (is (null (probe-file to)))
        (ensure-directories-exist folder)
        (waits folder (lambda () (graph-db::%posix-rmdir folder)))
        (is (null (uiop:directory-exists-p folder)))))))

(test w32-a-read-that-is-refused-signals
  "It is not taken for the end of the file."
  (with-temp-directory (dir)
    (let ((file (merge-pathnames "read.bin" dir)))
      (%w32-octet-file file 1 2 3)
      (let ((fd (graph-db::%posix-open file graph-db::+o-wronly+)))
        (unwind-protect
             (signals graph-db::win32-error
               (graph-db::%posix-pread-octets fd (%octets 0 0 0) 0))
          (graph-db::%posix-close fd))))))

(test w32-a-flush-of-a-folder-in-use-waits
  (with-temp-directory (dir)
    (let* ((handle (%w32-hold dir 1))
           (thread (bordeaux-threads:make-thread
                    (lambda ()
                      (sleep 0.3)
                      (graph-db::%posix-close handle)))))
      (is (/= -1 handle))
      (multiple-value-bind (seconds e)
          (%w32-seconds (lambda () (graph-db::%posix-fsync-directory dir)))
        (bordeaux-threads:join-thread thread)
        (is (null e) "refused: ~A" e)
        (is (<= 0.2 seconds) "did not wait: ~A s" seconds)))))

(test w32-a-cut-of-a-mapped-file-waits
  "Windows refuses it with error 1224 while a program has the file mapped,
as a virus scanner may (GH #10091)."
  (with-temp-directory (dir)
    (let ((file (merge-pathnames "mapped.bin" dir)))
      (%w32-octet-file file 1 2 3)
      (let* ((fd (graph-db::%posix-open file graph-db::+o-rdwr+))
             (section (cffi:foreign-funcall
                       "CreateFileMappingW"
                       :int64 fd :pointer (cffi:null-pointer)
                       :uint32 2        ; to read
                       :uint32 0 :uint32 0 :pointer (cffi:null-pointer)
                       :int64))
             (thread (bordeaux-threads:make-thread
                      (lambda ()
                        (sleep 0.3)
                        (graph-db::%posix-close section)))))
        (is (/= 0 section))
        (multiple-value-bind (seconds e)
            (%w32-seconds (lambda () (graph-db::%posix-ftruncate fd 1)))
          (bordeaux-threads:join-thread thread)
          (graph-db::%posix-close fd)
          (is (null e) "refused: ~A" e)
          (is (<= 0.2 seconds) "did not wait: ~A s" seconds)))
      (is (equalp (%octets 1) (%file-octets file))))))

(test w32-a-folder-rename-waits-for-a-file-in-use
  "Windows refuses it with error 5 while any file in the folder is open,
which a virus scanner may do to a store just copied (GH #10009)."
  (with-temp-directory (dir)
    (let* ((from (merge-pathnames "from/" dir))
           (to (merge-pathnames "to/" dir))
           (file (merge-pathnames "sub/heap.dat" from)))
      (ensure-directories-exist file)
      (%w32-octet-file file 1 2 3)
      (let* ((handle (%w32-hold file 7))
             (thread (bordeaux-threads:make-thread
                      (lambda ()
                        (sleep 0.3)
                        (graph-db::%posix-close handle)))))
        (is (/= -1 handle))
        (multiple-value-bind (seconds e)
            (%w32-seconds (lambda ()
                            (graph-db::%posix-rename (%w32-bare from)
                                                     (%w32-bare to))))
          (bordeaux-threads:join-thread thread)
          (is (null e) "refused: ~A" e)
          (is (<= 0.2 seconds) "did not wait: ~A s" seconds)))
      (is (equalp (%octets 1 2 3)
                  (%file-octets (merge-pathnames "sub/heap.dat" to)))))))

(test w32-a-folder-rename-gives-up
  (with-temp-directory (dir)
    (let* ((from (merge-pathnames "from/" dir))
           (file (merge-pathnames "heap.dat" from))
           (graph-db::*folder-wait* 1))
      (ensure-directories-exist file)
      (%w32-octet-file file 1 2 3)
      (let ((handle (%w32-hold file)))
        (is (/= -1 handle))
        (multiple-value-bind (seconds e)
            (%w32-seconds (lambda ()
                            (graph-db::%posix-rename
                             (%w32-bare from)
                             (%w32-bare (merge-pathnames "to/" dir)))))
          (graph-db::%posix-close handle)
          (is (<= 0.9 seconds 3.0) "gave up after ~A s" seconds)
          (is-true e "the rename must signal")
          (when e
            (is (= 5 (graph-db::win32-error-code e)))
            (is (search "from -> " (princ-to-string e)))
            (is (search "to: Windows error 5" (princ-to-string e))))))
      (is (equal '("from") (graph-db::%posix-directory-names dir)))
      (is (equalp (%octets 1 2 3) (%file-octets file))))))

(test w32-a-file-rename-does-not-wait-on-a-refusal
  "Error 5 on a file: here, a folder has the new name."
  (with-temp-directory (dir)
    (let ((from (%w32-octet-file (merge-pathnames "from.bin" dir) 1))
          (to (concatenate 'string (%w32-bare dir) "/to.bin")))
      (ensure-directories-exist (concatenate 'string to "/"))
      (multiple-value-bind (seconds e)
          (%w32-seconds (lambda () (graph-db::%posix-rename from to)))
        (is-true (and e (= 5 (graph-db::win32-error-code e))) "~A" e)
        (is (< seconds 0.5) "after ~A s" seconds)))))

(test w32-delete-file-waits-for-a-holder
  "Unless told not to: a commit does not wait for its log file."
  (with-temp-directory (dir)
    (let ((file (merge-pathnames
                 (uiop:parse-native-namestring "held [1].bin") dir)))
      (%w32-octet-file file 1)
      (let ((handle (%w32-hold file)))
        (is (/= -1 handle))
        (multiple-value-bind (seconds e)
            (%w32-seconds
             (lambda () (graph-db::%delete-file file :wait nil)))
          (is-true e "a held file cannot go")
          (is (< seconds 0.04) "waited ~A s" seconds))
        (let ((thread (bordeaux-threads:make-thread
                       (lambda ()
                         (sleep 0.3)
                         (graph-db::%posix-close handle)))))
          (multiple-value-bind (seconds e)
              (%w32-seconds (lambda () (graph-db::%delete-file file)))
            (bordeaux-threads:join-thread thread)
            (is (null e) "refused: ~A" e)
            (is (<= 0.2 seconds) "did not wait: ~A s" seconds))))
      (is (null (probe-file file))))))

(test w32-other-errors-are-not-retried
  "A missing file will not appear by waiting."
  (with-temp-directory (dir)
    (multiple-value-bind (seconds e)
        (%w32-seconds
         (lambda ()
           (graph-db::%posix-rename (merge-pathnames "no-such.bin" dir)
                                    (merge-pathnames "to.bin" dir))))
      (is-true e "the rename must signal")
      (when e (is (= 2 (graph-db::win32-error-code e))))
      (is (< seconds 0.5) "waited ~A s" seconds))))

(test w32-a-locked-file-can-be-read
  "Windows keeps other handles out of the bytes a lock covers, and the
type registry reads the file it has locked."
  (with-temp-directory (dir)
    (let* ((path (merge-pathnames "locked.bin" dir))
           (fd (%open-rw path)))
      (unwind-protect
           (progn
             (graph-db::%posix-write-octets fd (%octets 4 5 6))
             (is-true (graph-db::%posix-flock fd graph-db::+lock-ex+))
             (is (equalp (%octets 4 5 6)
                         (ignore-errors (%file-octets path)))))
        (graph-db::%posix-close fd)))))

(test w32-an-error-names-the-call-the-path-and-the-code
  (with-temp-directory (dir)
    (let ((e (nth-value 1 (%w32-seconds
                           (lambda ()
                             (graph-db::%posix-open
                              (merge-pathnames "no-such.bin" dir)
                              graph-db::+o-rdwr+))))))
      (is-true e "opening a missing file must signal")
      (when e
        (is (string= "CreateFileW" (graph-db::win32-error-call e)))
        (is (= 2 (graph-db::win32-error-code e)))
        (is (search "no-such.bin" (princ-to-string e)))))))

(test w32-open-takes-a-name-with-brackets
  "A string is a Lisp namestring, where [ is written ^[; one that would
be wild is a plain name."
  (with-temp-directory (dir)
    (let ((path (merge-pathnames
                 (uiop:parse-native-namestring "br[1] ^ Київ.bin") dir)))
      (dolist (name (list path (namestring path)))
        (let ((fd (%open-rw name)))
          (graph-db::%posix-write-octets fd (%octets 5))
          (graph-db::%posix-close fd))
        (is (equalp (%octets 5) (%file-octets path)))
        (delete-file path))
      (let ((fd (%open-rw (format nil "~Abr[1].bin"
                                  (uiop:native-namestring dir)))))
        (graph-db::%posix-close fd)
        (is-true (probe-file
                  (merge-pathnames
                   (uiop:parse-native-namestring "br[1].bin") dir)))))))

;;; ---------------------------------------------------------------------------
;;; backup.lisp deletes a directory's contents and stops at links, so what
;;; Windows follows must read as a link, or the delete would empty its
;;; target.
;;; ---------------------------------------------------------------------------

(test w32-a-junction-is-a-link
  "Windows' older kind of link to a directory, which any user may make."
  (with-temp-directory (dir)
    (let* ((bare (%w32-bare dir))
           (target (concatenate 'string bare "/target"))
           (link (concatenate 'string bare "/junction")))
      (ensure-directories-exist (merge-pathnames "target/" dir))
      (%w32-octet-file (merge-pathnames "target/kept.txt" dir) 1)
      (uiop:run-program (list "cmd" "/c" "mklink" "/J"
                              (substitute #\\ #\/ link)
                              (substitute #\\ #\/ target)))
      (is (equal target (graph-db::%posix-readlink link)))
      (is-true (graph-db::%posix-directory-p link))
      (graph-db::%posix-unlink link)
      (is (equal '("target") (graph-db::%posix-directory-names dir)))
      (is (equal '("kept.txt")
                 (graph-db::%posix-directory-names target))))))

(test w32-plain-path
  "The forms a full name comes back in from Windows."
  (flet ((plain (path) (graph-db::%plain-path path)))
    (is (equal "C:/a/b.txt" (plain "\\\\?\\C:\\a\\b.txt")))
    (is (equal "C:/a/b.txt" (plain "\\??\\C:\\a\\b.txt")))
    (is (equal "C:/a/b.txt" (plain "C:\\a\\b.txt")))
    (is (equal "//host/share/b.txt"
               (plain "\\\\?\\UNC\\host\\share\\b.txt")))
    ;; a volume without a letter has no plainer name
    (is (equal "//?/Volume{1}/b.txt"
               (plain "\\\\?\\Volume{1}\\b.txt")))))

(test w32-names-past-the-limit
  "Windows takes a plain name of up to 259 characters.  A string is one as
it is; SBCL gives a long pathname its prefix."
  (with-temp-directory (dir)
    (let* ((name (make-string 100 :initial-element #\n))
           (folder (format nil "~A/~A/~A/~A" (%w32-bare dir) name name name))
           (file (concatenate 'string folder "/file.dat")))
      (is (< 300 (length file)))
      (ensure-directories-exist (concatenate 'string folder "/"))
      (is (equal folder (graph-db::%native-path
                         (pathname folder))))
      (graph-db::%create-sparse-file file)
      (is (equal '("file.dat") (graph-db::%posix-directory-names folder)))
      (is-true (graph-db::%posix-directory-p folder))
      (is (equal folder (graph-db::%posix-realpath folder)))
      (graph-db::%posix-rename file (concatenate 'string folder "/other"))
      (is (equal '("other") (graph-db::%posix-directory-names folder)))
      (is (plusp (graph-db::%disk-room folder)))
      (graph-db::%posix-unlink (concatenate 'string folder "/other"))
      (graph-db::%posix-rmdir folder)
      (is (null (graph-db::%posix-directory-p folder)))))
  (is (equal "C:/short" (graph-db::%extended-name "C:/short")))
  (let ((name (make-string 130 :initial-element #\n)))
    (is (equal (concatenate 'string "\\\\?\\UNC\\host\\share\\" name)
               (graph-db::%extended-name
                (concatenate 'string "//host/share/" name))))
    (is (equal (concatenate 'string "\\\\?\\C:\\" name)
               (graph-db::%extended-name
                (concatenate 'string "//?/C:/" name))))))

(test w32-data-extents-of-many-runs
  "More runs than one answer of Windows' holds."
  (with-temp-directory (dir)
    (let ((path (merge-pathnames "runs.bin" dir))
          (step (* 1024 1024)))
      (%make-sparse-file path)
      (let ((fd (%open-rw path)))
        (unwind-protect
             (dotimes (i 300)
               (graph-db::%posix-pwrite-octets fd (%octets 1) (* i step)))
          (graph-db::%posix-close fd)))
      (multiple-value-bind (extents length supported)
          (graph-db::%posix-data-extents path)
        (is-true supported)
        (is (= (1+ (* 299 step)) length))
        (is (equal (loop for i below 300 collect (* i step))
                   (mapcar #'car extents)))
        (is (= length (cdr (first (last extents)))))))))

(test w32-allocated-size-of-no-file
  "NIL, and no error, for a file that is not there."
  (with-temp-directory (dir)
    (is (null (graph-db::%posix-allocated-size
               (merge-pathnames "none.bin" dir))))))

(test w32-truncating-open
  "+O-TRUNC+ alone empties a file that exists and makes none."
  (with-temp-directory (dir)
    (let ((path (merge-pathnames "old.bin" dir))
          (none (merge-pathnames "none.bin" dir))
          (flags (logior graph-db::+o-rdwr+ graph-db::+o-trunc+)))
      (%w32-octet-file path 1 2 3)
      (graph-db::%posix-close (graph-db::%posix-open path flags))
      (is (equalp (%octets) (%file-octets path)))
      (signals graph-db::win32-error (graph-db::%posix-open none flags))
      (is (null (probe-file none))))))

(test w32-disk-room
  "The room is asked of the disk the directory is on, named as a store
names its own."
  (with-temp-directory (dir)
    (let ((room (graph-db::%disk-room (namestring dir))))
      (is (< (* 1024 1024) room (ash 1 50)) "~D" room)))
  (let ((none (find-if-not
               (lambda (letter) (probe-file (format nil "~A:/" letter)))
               "ZYXWVUTSRQPONMLKJIHGFEDB")))
    (signals graph-db::win32-error
      (graph-db::%disk-room (format nil "~A:/" none)))))

(test w32-the-boot-identity-hides-the-machine-id
  "A store's files travel; the machine's id stays."
  (let ((id (graph-db::%machine-id)))
    (is (= 36 (length id)))
    (is (null (search id (graph-db::boot-identity) :test #'char-equal)))
    (is (= 32 (length (graph-db::boot-identity))))))

;;; ---------------------------------------------------------------------------
;;; Mapping (win32-map.lisp)
;;; ---------------------------------------------------------------------------

(defun %w32-kinds (mf)
  "The kinds of region in MF's window, in address order."
  (mapcar #'third (graph-db::%window-regions (graph-db::m-pointer mf)
                                             (graph-db::m-reserved-size mf))))

(test w32-growth-joins-a-claimed-range
  "A growth across the seam between a window and a range claimed after it."
  (let ((graph-db::*mmap-min-reservation* 4096)
        (keep (* 4 65536)))
    (with-mp-file (mf :size 100000 :reservation (* 16 65536))
      (let ((base (cffi:pointer-address (graph-db::m-pointer mf))))
        ;; Give the window's tail back, to have a free range after it.
        (is (eql 0 (graph-db::%map-release (cffi:make-pointer (+ base keep))
                                           (* 12 65536))))
        (setf (graph-db::m-reserved-size mf) keep)
        (is (equal '(:view :reserved) (%w32-kinds mf)))
        (is (equal '(t :claimed)
                   (multiple-value-list (graph-db::extend-reservation-in-place
                                         mf (* 12 65536)))))
        (is (equal '(:view :reserved :reserved) (%w32-kinds mf)))
        (graph-db::extend-mapped-file mf 400000)
        (is (equal '(:view :view :reserved) (%w32-kinds mf)))
        (graph-db::set-byte mf (1- keep) 1)
        (graph-db::set-byte mf keep 2)
        (graph-db::set-byte mf 499999 3)
        (is (eql 0 (graph-db::sync-region mf)))
        (let ((octets (%file-octets (graph-db::m-path mf))))
          (is (equalp (%octets 1 2) (subseq octets (1- keep) (1+ keep))))
          (is (= 3 (aref octets 499999))))
        (let ((held (graph-db::m-reserved-size mf)))
          (graph-db::munmap-file mf)
          (is (equal '(:free)
                     (mapcar #'third (graph-db::%window-regions
                                      (cffi:make-pointer base) held)))))))))

(test w32-a-failed-growth-to-a-claimed-range
  "The file reaches the seam, or past it, and the views do not: the next
growth starts where they end."
  (dolist (past '(0 200000))
    (let ((graph-db::*mmap-min-reservation* 4096)
          (keep (* 4 65536)))
      (with-mp-file (mf :size 100000 :reservation (* 16 65536))
        (let ((base (cffi:pointer-address (graph-db::m-pointer mf))))
          (is (eql 0 (graph-db::%map-release (cffi:make-pointer (+ base keep))
                                             (* 12 65536))))
          (setf (graph-db::m-reserved-size mf) keep)
          (is-true (graph-db::extend-reservation-in-place mf (* 12 65536)))
          (%w32-fail-a-growth mf (+ (- keep 100000) past))
          (is (equal '(:view :reserved :reserved) (%w32-kinds mf)))
          (graph-db::extend-mapped-file mf 1000)
          (is (equal '(:view :view :reserved) (%w32-kinds mf)))
          ;; A gap would fault here, not fail.
          (when (equal '(:view :view :reserved) (%w32-kinds mf))
            (graph-db::set-byte mf (1- keep) 1)
            (graph-db::set-byte mf (+ keep past) 2)
            (is (= 1 (graph-db::get-byte mf (1- keep))))
            (is (= 2 (graph-db::get-byte mf (+ keep past))))))))))

(test w32-release-leaves-nothing
  "Every view of a file grown 50 times goes, and the rest of its window."
  (with-mp-file (mf :size 1000)
    (let ((base (graph-db::m-pointer mf))
          (held (graph-db::m-reserved-size mf)))
      (dotimes (i 50)
        (graph-db::extend-mapped-file mf 5000))
      (is (< 40 (count :view (%w32-kinds mf))))
      (graph-db::munmap-file mf)
      (is (equal '(:free)
                 (mapcar #'third (graph-db::%window-regions base held)))))))

(test w32-a-refused-view-can-be-retried
  "The window is whole again after a growth that failed."
  (with-temp-directory (dir)
    (let ((small (%w32-octet-file (merge-pathnames "small.bin" dir) 1 2 3)))
      (with-mp-file (mf :size 100000)
        (let ((other (graph-db::%posix-open small graph-db::+o-rdwr+))
              (base (graph-db::m-pointer mf))
              (new 900000))
          (graph-db::%posix-extend-file-backing (graph-db::m-fd mf) new)
          (unwind-protect
               (progn
                 ;; no file; and one that has nothing at that offset
                 (signals graph-db::win32-error
                   (graph-db::%map-grow base 100000 new -1))
                 (signals graph-db::win32-error
                   (graph-db::%map-grow base 100000 new other)))
            (graph-db::%posix-close other))
          (is (equal '(:view :reserved) (%w32-kinds mf)))
          (is (cffi:pointer-eq
               base (graph-db::%map-grow base 100000 new
                                         (graph-db::m-fd mf))))
          (graph-db::set-byte mf (1- new) 9)
          (is (= 9 (graph-db::get-byte mf (1- new)))))))))

(test w32-a-window-filled-to-its-end
  "A file as long as its window, mapped whole or grown to that, leaves no
placeholder; a growth refused there leaves the window as it was."
  (let ((graph-db::*mmap-min-reservation* 4096)
        (graph-db::*mmap-reservation-multiplier* 1)
        (all (* 4 65536)))
    (with-mp-file (mf :size all)
      (is (equal '(:view) (%w32-kinds mf)))
      (graph-db::set-byte mf (1- all) 7)
      (is (eql 0 (graph-db::sync-region mf)))
      (is (= 7 (aref (%file-octets (graph-db::m-path mf)) (1- all)))))
    (with-mp-file (mf :size 65536 :reservation all)
      (is (equal '(:view :reserved) (%w32-kinds mf)))
      ;; The file has nothing there yet.
      (is (search "MapViewOfFile3"
                  (handler-case
                      (progn (graph-db::%map-grow (graph-db::m-pointer mf)
                                                  65536 all
                                                  (graph-db::m-fd mf))
                             "")
                    (graph-db::win32-error (e) (princ-to-string e)))))
      (is (equal '(:view :reserved) (%w32-kinds mf)))
      (graph-db::extend-mapped-file mf (- all 65536))
      (is (equal '(:view :view) (%w32-kinds mf)))
      (graph-db::set-byte mf (1- all) 8)
      (is (= 8 (graph-db::get-byte mf (1- all)))))))

(test w32-a-view-in-pieces-is-one-view
  "Pages of a view that differ, here in what may be done with them, are
still one view: flushed and released whole."
  (with-mp-file (mf :size (* 4 65536))
    (let ((base (graph-db::m-pointer mf))
          (held (graph-db::m-reserved-size mf)))
      (graph-db::set-byte mf 200000 6)
      (cffi:with-foreign-object (old :uint32)
        (is (/= 0 (cffi:foreign-funcall
                   "VirtualProtect" :pointer (cffi:inc-pointer base 65536)
                   :uint64 4096 :uint32 2 ; read only
                   :pointer old :int))))
      (is (equal '(:view :reserved) (%w32-kinds mf)))
      (is (eql 0 (graph-db::sync-region mf)))
      (is (= 6 (aref (%file-octets (graph-db::m-path mf)) 200000)))
      (graph-db::munmap-file mf)
      (is (equal '(:free)
                 (mapcar #'third (graph-db::%window-regions base held)))))))

(test w32-a-file-is-mapped-only-in-a-window
  "Mapping where no window starts, and growing past a window's end, are
refused by name, and what is there stays."
  (flet ((refusal (function)
           (handler-case (progn (funcall function) "")
             (error (e) (princ-to-string e)))))
    (let ((graph-db::*mmap-min-reservation* 4096)
          (theirs (%w32-occupy 0 65536)))
      (setf (cffi:mem-ref theirs :uint32) 1234)
      (with-mp-file (mf :size 65536 :reservation (* 2 65536))
        (let ((base (graph-db::m-pointer mf))
              (fd (graph-db::m-fd mf)))
          (dolist (at (list theirs base (cffi:inc-pointer base (* 65536 3/2))))
            (is (search "no window starts"
                        (refusal (lambda ()
                                   (graph-db::%map-file at 65536 fd))))))
          (is (search "is not free"
                      (refusal (lambda ()
                                 (graph-db::%map-grow base 65536 (* 4 65536)
                                                      fd)))))
          (is (equal '(:view :reserved) (%w32-kinds mf)))))
      (is (= 1234 (cffi:mem-ref theirs :uint32)))
      (%w32-vacate theirs 65536))))

(test w32-release-refuses-what-is-not-a-window
  "A range that starts inside a view, or in memory of someone else's, is
left as it is."
  (with-mp-file (mf :size 100000)
    (graph-db::set-byte mf 70000 5)
    (is (eql -1 (graph-db::%map-release
                 (cffi:inc-pointer (graph-db::m-pointer mf) 65536) 4096)))
    (is (= 5 (graph-db::get-byte mf 70000))))
  (let ((theirs (%w32-occupy 0 65536)))
    (setf (cffi:mem-ref theirs :uint32) 1234)
    (is (eql -1 (graph-db::%map-release theirs 65536)))
    (is (= 1234 (cffi:mem-ref theirs :uint32)))
    (%w32-vacate theirs 65536)))

(test w32-a-refused-flush-says-so
  (with-mp-file (mf)
    (is (eql -1 (graph-db::%map-flush (graph-db::m-pointer mf) 4096 -1)))
    (is (eql 0 (graph-db::%map-flush (graph-db::m-pointer mf) 4096
                                     (graph-db::m-fd mf))))))

(test w32-flush-pieces-cover-the-range
  "Joined end to end, in order, and none longer than a piece."
  (let ((piece (* 64 1024 1024))
        (low (+ (ash 1 40) 4096)))
    (dolist (length (list 0 1 piece (1+ piece) (* 200 1024 1024)))
      (let ((pieces (graph-db::%flush-pieces low (+ low length))))
        (is (= (ceiling length piece) (length pieces)) "~D" length)
        (is (= (+ low length)
               (reduce (lambda (at piece)
                         (is (= at (first piece)) "~D: ~S" length pieces)
                         (is (<= 1 (second piece) (* 64 1024 1024)))
                         (+ at (second piece)))
                       pieces :initial-value low))
            "~D: ~S" length pieces)))))

(test w32-a-flush-of-many-pieces-reaches-the-file
  "Each piece's pages, read back by a descriptor before the unmap."
  (let* ((size (* 200 1024 1024))
         (places (list 0 (* 70 1024 1024) (* 130 1024 1024) (1- size)))
         (flushed '()))
    (with-mp-file (mf :size size)
      (loop for place in places
            for octet from 1
            do (graph-db::set-byte mf place octet))
      (call-with-engine-function
       'graph-db::%flush-view
       (lambda (old)
         (lambda (start size)
           (push size flushed)
           (funcall old start size)))
       (lambda () (is (eql 0 (graph-db::sync-region mf)))))
      (is (= 4 (length flushed)))
      (is (= size (reduce #'+ flushed)))
      (with-open-file (in (graph-db::m-path mf)
                          :element-type '(unsigned-byte 8))
        (is (equal '(1 2 3 4)
                   (loop for place in places
                         do (file-position in place)
                         collect (read-byte in))))))))

(test w32-a-flush-waits-while-ntfs-has-no-room-in-its-journal
  "Error 1502, as in the crash of 2026-12-23: tried again, not lost."
  (dolist (call '(graph-db::%flush-view graph-db::%flush-file))
    (with-mp-file (mf)
      (let ((tries 0))
        (call-with-engine-function
         call
         (lambda (old)
           (lambda (&rest args)
             (when (< (incf tries) 3)
               (error 'graph-db::win32-error :call "x" :code 1502))
             (apply old args)))
         (lambda () (is (eql 0 (graph-db::sync-region mf)))))
        (is (= 3 tries) "~A" call)))))

(test w32-retrying-waits-for-the-code-it-is-given
  "Windows refuses a flush with code 33 while it writes the same pages."
  (flet ((tries (code given)
           (let ((tries 0))
             (handler-case
                 (graph-db::%call-retrying
                  (lambda ()
                    (when (< (incf tries) 3)
                      (error 'graph-db::win32-error :call "x" :code code))
                    (list :done tries))
                  :codes given)
               (graph-db::win32-error () (list :refused tries))))))
    (is (equal '(:done 3) (tries 33 '(33))))
    (is (equal '(:done 3) (tries 1502 '(33 1502))))
    (is (equal '(:refused 1) (tries 32 '(33 1502))))))

(defun %w32-peek (socket)
  "recv one octet of SOCKET without taking it.  => how many came, and the
error's number."
  (cffi:with-foreign-object (octet :uint8)
    (values (cffi:foreign-funcall "recv"
                                  :uint64 (graph-db::%socket-fd socket)
                                  :pointer octet :int 1
                                  :int 2 ; MSG_PEEK
                                  :int)
            (cffi:foreign-funcall "WSAGetLastError" :int))))

(test w32-a-wait-leaves-the-socket-blocking
  "GH #10011: a socket accepted after usocket's wait is not, and a read
on it fails with 10035 when nothing is there yet."
  (let ((listener (usocket:socket-listen "127.0.0.1" 0
                                         :element-type '(unsigned-byte 8)))
        (client nil) (server nil))
    (unwind-protect
         (progn
           (setf client (usocket:socket-connect
                         "127.0.0.1" (usocket:get-local-port listener)
                         :element-type '(unsigned-byte 8)))
           (is-true (graph-db::wait-for-socket listener 5))
           (setf server (usocket:socket-accept
                         listener :element-type '(unsigned-byte 8)))
           (let ((writer (bordeaux-threads:make-thread
                          (lambda ()
                            (sleep 1/2)
                            (graph-db::write-packet
                             (make-array 1 :element-type '(unsigned-byte 8))
                             client)))))
             (multiple-value-bind (count code) (%w32-peek server)
               (is (= 1 count) "error ~D" code))
             (bordeaux-threads:join-thread writer)))
      (dolist (socket (list client server listener))
        (when socket (usocket:socket-close socket))))))

(test the-managers-lock-sees-every-processor
  "With one seen nobody tries for the lock, and writers get in each
other's way as before GH #10056."
  (let ((graph-db::*processors-online* nil))
    (is (eql (parse-integer (sb-posix:getenv "NUMBER_OF_PROCESSORS"))
             (graph-db::processors-online)))))
