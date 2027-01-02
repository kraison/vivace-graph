;;;; store-flush.lisp -- which files of a store's directory a checkpoint
;;;; holds, and their flush to the disk (GH #10118;
;;;; docs/superpowers/specs/2026-12-31-checkpoints-design.md, sections
;;;; 5, 6 and 16).  Paths here are strings as the system reads them.

(in-package :graph-db)

(defparameter *unheld-names*
  '("tx" "txn-log" "checkpoints" "disclosed" ".dirty"
    "conflicts.dat" "rejections.dat" "policy.dat" "migrations.sexp")
  "The names at the top of a store's directory that a checkpoint does
not hold, and no restore puts back: the log, the dumps, the
checkpoints, the marker, and the store's records of what is in no
log, each flushed at its write: a hub's lists of what each device
was sent, its conflicts and rejections, the recovery policy and the
migration record (spec 5 and 16, point 14; GH #10120, decision 4).")

(defun %store-root (location)
  "LOCATION, with or without its last slash, as the system reads it and
with one: a directory's native name ends in it."
  (%native-path (%directory-pathname location)))

(defun %held-files (location &key all)
  "=> the files under LOCATION that a checkpoint holds, at any depth,
and the directories walked, each after those inside it and LOCATION
last.  A link is a file here and is never followed.  With ALL, every
file: the log, the dumps and the rest of *UNHELD-NAMES* too."
  (let ((files '()) (directories '()))
    (labels ((walk (directory top-p)
               (dolist (name (%posix-directory-names directory))
                 (unless (and top-p (not all)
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

(defun flush-store-files (location &key all)
  "Flush every file under LOCATION that a checkpoint holds, then each
directory, LOCATION last.  => how many files.  What this process cannot
open is not its own and is passed over: another user's file, a pipe, a
link that leads nowhere, a file that went away meanwhile.  A flush that
fails signals, and then nothing is known to be on the disk.  With ALL,
every file under LOCATION (%HELD-FILES)."
  (multiple-value-bind (files directories)
      (%held-files location :all all)
    (let ((count 0))
      (dolist (file files)
        (when (%posix-openable-file-p file)
          (handler-case (progn (%posix-fsync-file file) (incf count))
            (error (c)
              (when (%still-there-p file) (error c))))))
      (dolist (directory directories)
        (%posix-fsync-directory directory))
      count)))

(defun %mapped-files-under (location)
  "=> the files that this process has mapped under the directory
LOCATION, as their mappings."
  (let ((root (truename (%directory-pathname location))))
    (bt:with-lock-held (*mapped-files-lock*)
      (loop for mapped being the hash-keys of *mapped-files*
            when (uiop:subpathp (m-path mapped) root)
              collect mapped))))

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline sync-mapped-files-under))
(defun sync-mapped-files-under (location)
  "Write what this process changed through its mappings of the files
under the store at LOCATION back to the file system (msync), so that
what reads those files another way, a clone among them, has it.  The
caller holds the store's writers off.  => how many files.  Signals
when one fails: nothing is then known to be in the file system."
  (let ((files (%mapped-files-under location)))
    (dolist (mapped files (length files))
      (when (minusp (sync-region mapped))
        (error "msync failed: ~A" (m-path mapped))))))

(defun flush-directory-tree (location)
  "Flush every file under LOCATION, its log among them, then each
directory, LOCATION last: a copy of a whole store, which is of no use
in part (GH #10119).  => how many files."
  (flush-store-files location :all t))

(defun %flush-written (path &key new-p)
  "Flush the file at PATH, and with NEW-P the directory that lists it:
what was written is on the disk before what follows (spec 9)."
  (%posix-fsync-file path)
  (when new-p
    (%posix-fsync-directory
     (uiop:pathname-directory-pathname (pathname path)))))

;;; The marker: .dirty, written by an open and taken away by a clean
;;; close.  It holds the boot it was written in, so that an open can
;;; tell a killed process from a machine that went down (spec 6).
;;; Lisp's file functions get pathnames here, never the system's
;;; strings: a folder's name may hold what a namestring escapes.

(defun %store-file (location name)
  "The pathname of NAME, a relative path, in the store at LOCATION."
  (merge-pathnames name (%directory-pathname location)))

(defun %marker-path (location)
  (%store-file location ".dirty"))

(defun %write-marker-to (path)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (with-standard-io-syntax
      (format out "~S~%~S~%" (get-universal-time)
              ;; As a string of characters: a base string prints as an
              ;; array, which %READ-MARKER takes for no identity, and a
              ;; power loss then reads as a kill (GH #10120).
              (let ((boot (boot-identity)))
                (and boot
                     (coerce boot '(simple-array character (*))))))))
  (%posix-fsync-file path))

(defun %write-marker (location)
  "Write LOCATION's marker for this boot and flush it, and LOCATION:
the marker is on the disk before what follows.  One that is there is
replaced by a rename, so that it is never cut short.  => its path."
  (let ((path (%marker-path location)))
    (if (probe-file path)
        (let ((tmp (%store-file location ".dirty.tmp")))
          (%write-marker-to tmp)
          (%rename-file tmp path))
        (%write-marker-to path))
    (%posix-fsync-directory (%store-root location))
    path))

(defun %take-marker-away (location)
  "Flush what LOCATION holds, delete its marker, flush LOCATION: a
store without its marker is whole on the disk (spec 6).  Signals
when a flush fails, and then the marker stays."
  (flush-store-files location)
  (let ((path (%marker-path location)))
    (when (probe-file path) (%delete-file path)))
  (%posix-fsync-directory (%store-root location)))

(defun %read-marker (location)
  "=> whether LOCATION holds a marker; the boot identity in it, a string
or NIL; and whether it has an identity line at all.  An older engine's
has none, nor has one that cannot be read.  Never signals, and reads
no form but a string."
  (let ((path (%marker-path location))
        (none (list nil)))
    (if (not (probe-file path))
        (values nil nil nil)
        (let ((identity
                (handler-case
                    (with-open-file (in path)
                      (let ((time (read-line in nil nil))
                            (line (read-line in nil nil)))
                        (cond ((not (and time line
                                         (ignore-errors
                                          (parse-integer time))))
                               none)
                              ((string= line "NIL") nil)
                              ((and (> (length line) 1)
                                    (char= #\" (char line 0))
                                    (char= #\" (char line
                                                     (1- (length line)))))
                               (with-standard-io-syntax
                                 (let ((*read-eval* nil))
                                   (read-from-string line))))
                              (t none))))
                  (error () none))))
          (if (eq identity none)
              (values t nil nil)
              (values t identity t))))))

(defun store-stop-kind (location)
  "How the store under directory LOCATION was last left, by its files
alone: :CLEAN (no marker), :KILLED (a marker of this boot, or one
without a boot), :POWER-LOSS (a marker of another boot, or no boot
identity to compare: the files may be torn), or :LOG-IN-DOUBT (a
flush of its log failed).  A store that a live process holds reads as
:KILLED (GH #10118)."
  (if (probe-file (%store-file location
                               (concatenate 'string "tx/"
                                            *log-in-doubt-name*)))
      :log-in-doubt
      (%marker-stop-kind location)))

(defun %marker-stop-kind (location)
  "STORE-STOP-KIND by LOCATION's marker alone: :CLEAN, :KILLED or
:POWER-LOSS."
  (multiple-value-bind (present identity line-p)
      (%read-marker location)
    (cond ((not present) :clean)
          ((not line-p) :killed)
          ((let ((now (boot-identity)))
             (and now identity (equal now identity)))
           :killed)
          (t :power-loss))))
