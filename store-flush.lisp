;;;; store-flush.lisp -- which files of a store's directory a checkpoint
;;;; holds, and their flush to the disk (GH #10118;
;;;; docs/superpowers/specs/2026-12-31-checkpoints-design.md, sections
;;;; 5, 6 and 16).  Paths here are strings as the system reads them.

(in-package :graph-db)

(defparameter *unheld-names* '("tx" "txn-log" "checkpoints" ".dirty")
  "The names at the top of a store's directory that a checkpoint does
not hold: the log, the dumps, the checkpoints, the marker (spec 5).")

(defun %store-root (location)
  "LOCATION, with or without its last slash, as the system reads it and
with one."
  (let ((native (%native-path (%directory-pathname location))))
    (if (and (plusp (length native))
             (char= #\/ (char native (1- (length native)))))
        native
        (concatenate 'string native "/"))))

(defun %held-files (location)
  "=> the files under LOCATION that a checkpoint holds, at any depth,
and the directories walked, each after those inside it and LOCATION
last.  A link is a file here and is never followed."
  (let ((files '()) (directories '()))
    (labels ((walk (directory top-p)
               (dolist (name (%posix-directory-names directory))
                 (unless (and top-p
                              (member name *unheld-names* :test #'string=))
                   (let ((path (concatenate 'string directory name)))
                     (if (and (not (%posix-readlink path))
                              (%posix-directory-p path))
                         (walk (concatenate 'string path "/") nil)
                         (push path files)))))
               (push directory directories)))
      (walk (%store-root location) t))
    (values (nreverse files) (nreverse directories))))

(defun %still-there-p (path)
  "True when the directory of PATH still lists its name."
  (let ((slash (position #\/ path :from-end t)))
    (and slash
         (member (subseq path (1+ slash))
                 (ignore-errors
                  (%posix-directory-names (subseq path 0 (1+ slash))))
                 :test #'string=)
         t)))

(defun flush-store-files (location)
  "Flush every file under LOCATION that a checkpoint holds, then each
directory, LOCATION last.  => how many files.  A file that went away
meanwhile, or a link that cannot be opened, is passed over; any other
failure signals, and then nothing is known to be on the disk."
  (multiple-value-bind (files directories) (%held-files location)
    (let ((count 0))
      (dolist (file files)
        (handler-case (progn (%posix-fsync-file file) (incf count))
          (error (c)
            (when (and (%still-there-p file)
                       (not (%posix-readlink file)))
              (error c)))))
      (dolist (directory directories)
        (%posix-fsync-directory directory))
      count)))

(defun %flush-written (path &key new-p)
  "Flush the file at PATH, and with NEW-P the directory that lists it:
what was written is on the disk before what follows (spec 9)."
  (%posix-fsync-file path)
  (when new-p
    (%posix-fsync-directory
     (uiop:pathname-directory-pathname (pathname path)))))
