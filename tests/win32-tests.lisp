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

(defun %w32-write (path &rest octets)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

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
      (%w32-write from 1 2 3)
      (%w32-write to 9)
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
      (%w32-write from 1 2 3)
      (%w32-write to 9)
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
