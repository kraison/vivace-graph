;;;; Shared scratch-space manager for every graph-db test suite (GH #214).
;;;;
;;;; All test scratch (per-test directories, loose files, each runner's
;;;; system directory) lives under ONE lazily created per-run parent in
;;;; the temp root, so a killed or crashed run leaks exactly one tree.
;;;; Creating that parent also sweeps stale scratch left by earlier
;;;; aborted runs.  Loaded by the GRAPH-DB/TEST-SCRATCH system, which all
;;;; test systems depend on.

(defpackage #:graph-db-test-scratch
  (:use #:cl)
  (:export #:scratch-tag
           #:scratch-run-directory
           #:make-scratch-directory
           #:make-scratch-file-name
           #:cleanup-scratch-run
           #:delete-scratch-tree
           #:sweep-stale-scratch
           #:make-symlink
           #:*scratch-prefixes*))

(in-package #:graph-db-test-scratch)

;; SBCL's initial *RANDOM-STATE* is a fixed constant, so an unseeded
;; (RANDOM ...) yields the SAME name sequence in every image: concurrent
;; runs on a shared host would collide.  Seed from entropy, lazily so a
;; dumped image reseeds per process; the counter keeps one image from
;; ever repeating a name.
(defvar *scratch-random-state* nil)
(defvar *scratch-counter* 0)

(defun scratch-tag ()
  "A name fragment unique across concurrent processes and across calls."
  (unless *scratch-random-state*
    (setf *scratch-random-state* (make-random-state t)))
  (format nil "~36R-~36R"
          (random (expt 36 12) *scratch-random-state*)
          (incf *scratch-counter*)))

(defvar *scratch-run-directory* nil
  "The current run's scratch parent pathname, or NIL before first
use (and again after CLEANUP-SCRATCH-RUN).")

;; Temp-root entry names the stale sweep may delete: the per-run parents
;; plus every legacy flat prefix the suites ever used.  NOTHING outside
;; this list is ever touched (GH #214).
(defparameter *scratch-prefixes*
  '("graph-db-test-"       ; main suite dirs + graph-db-test-run-* parents
    "graph-db-conc-" "graph-db-acid-" "graph-db-stress-"
    "graph-db-cstress-" "graph-db-perf-" "graph-db-geos-"
    "graph-db-spacetime-" "graph-db-algo-"
    "gda-test-" "gda-io-"  ; legacy algorithms scratch
    "vgseg-" "vgquery-")   ; legacy segment-test loose files
  "Name prefixes SWEEP-STALE-SCRATCH may delete in its root.")

(defun scratch-name-matches-p (name)
  "True when NAME starts with one of *SCRATCH-PREFIXES*."
  (some (lambda (prefix)
          (let ((len (length prefix)))
            (and (>= (length name) len)
                 (string= prefix name :end2 len))))
        *scratch-prefixes*))

#-win32
(defun %itself-a-link-p (dir)
  "True when the directory DIR is a link; its parents may be."
  (let ((real (uiop:truename* dir))
        (parent (uiop:truename*
                 (uiop:pathname-parent-directory-pathname dir))))
    (and real parent
         (not (equal (pathname-directory real)
                     (append (pathname-directory parent)
                             (last (pathname-directory dir))))))))

(defun delete-scratch-tree (dir)
  "Delete the directory DIR and all in it, never through a link: when DIR
itself is one, only the link goes."
  ;; On Windows UIOP's goes through one, and stops at one whose target is
  ;; gone (GH #10009, #10010).
  #+win32 (graph-db::%delete-store-tree dir)
  #-win32 (if (%itself-a-link-p dir)
              (delete-file (string-right-trim "/" (namestring dir)))
              (uiop:delete-directory-tree dir :validate t
                                              :if-does-not-exist :ignore)))

;; NOTINLINE: a test swaps it, to be another user.
#-win32
(declaim (notinline %own-names))
#-win32
(defun %own-names (root)
  "The names in the directory ROOT that belong to this user, a link's owner
being its own."
  (let ((bare (string-right-trim "/" (uiop:native-namestring root))))
    (mapcar (lambda (path) (subseq path (1+ (position #\/ path :from-end t))))
            (uiop:run-program
             (list "sh" "-c"
                   "find \"$1/.\" ! -name . -prune -user \"$(id -u)\""
                   "sh" bare)
             :output :lines))))

(defun sweep-stale-scratch (&key (root (uiop:temporary-directory))
                              (max-age-seconds (* 24 60 60)))
  "Delete ROOT entries of this user's whose names match *SCRATCH-PREFIXES*
and whose FILE-WRITE-DATE is at least MAX-AGE-SECONDS old.  Another user
could put a link in the place of one of theirs meanwhile (GH #10071).
Returns the count deleted.  Each deletion is guarded, so one EPERM or
race skips that entry instead of aborting the sweep.  The age guard is
what makes this safe on a shared host: a live run's scratch is always
younger than the 24h default, so never lower the threshold against the
real temp root."
  ;; Accepted residual risk: an image wedged idle for over 24h can have
  ;; its live parent swept by another image -- normal activity keeps the
  ;; parent's mtime fresh via direct-child churn (GH #214).
  (let ((true-root (uiop:truename* root))
        (live (and *scratch-run-directory*
                   (uiop:truename* *scratch-run-directory*)))
        (now (get-universal-time))
        #-win32 (own '())
        (deleted 0))
    (unless true-root
      (return-from sweep-stale-scratch 0))
    #-win32 (setf own (%own-names true-root))
    (flet ((own-p (name)
             ;; On Windows the temp root is the user's own.
             #+win32 (declare (ignore name))
             #+win32 t
             #-win32 (member name own :test #'string=))
           (stale-p (path)
             (let ((write-date (ignore-errors (file-write-date path))))
               (and write-date (>= (- now write-date) max-age-seconds))))
           ;; Skip symlinks: TRUENAME resolves them, so a link's truename
           ;; differs from its listed path under TRUE-ROOT.  Deleting
           ;; through one would empty its target (GH #214).  On Windows a
           ;; link's truename is its own path (GH #10010).
           (not-a-symlink-p (path)
             #+win32 (not (graph-db::%link-p path))
             #-win32 (equal (uiop:truename* path) path)))
      (dolist (dir (ignore-errors (uiop:subdirectories true-root)))
        (let ((name (first (last (pathname-directory dir)))))
          (when (and (stringp name)
                     (scratch-name-matches-p name)
                     (own-p name)
                     (not (equal dir *scratch-run-directory*))
                     (not (equal dir live))
                     (not-a-symlink-p dir)
                     (stale-p dir))
            (handler-case
                (progn (delete-scratch-tree dir) (incf deleted))
              (error () nil)))))
      (dolist (file (ignore-errors (uiop:directory-files true-root)))
        (let ((name (file-namestring file)))
          (when (and (stringp name)
                     (scratch-name-matches-p name)
                     (own-p name)
                     (not-a-symlink-p file)
                     (stale-p file))
            (handler-case
                (progn (delete-file file) (incf deleted))
              (error () nil))))))
    deleted))

(defun scratch-run-directory ()
  "The current run's scratch parent, created on first call.  Creation
also sweeps the temp root for stale scratch (once per run parent --
CLEANUP-SCRATCH-RUN resets, so the next run in the same image sweeps
again).  Returns a directory pathname."
  (or *scratch-run-directory*
      (let ((dir (merge-pathnames
                  (format nil "graph-db-test-run-~A/" (scratch-tag))
                  (uiop:temporary-directory))))
        (ensure-directories-exist dir)
        (setf *scratch-run-directory* dir)
        (ignore-errors (sweep-stale-scratch))
        dir)))

(defun make-scratch-directory (&optional (prefix "graph-db-test"))
  "Create and return a fresh scratch directory PREFIX-<tag>/ under the
per-run parent.  Callers still delete it promptly; the parent catches
whatever an aborted run leaves behind."
  (let ((dir (merge-pathnames (format nil "~A-~A/" prefix (scratch-tag))
                              (scratch-run-directory))))
    (ensure-directories-exist dir)
    dir))

(defun make-scratch-file-name (prefix type)
  "A unique, not-yet-created scratch file pathname under the per-run
parent (PREFIX-<tag>.TYPE)."
  (merge-pathnames (format nil "~A-~A.~A" prefix (scratch-tag) type)
                   (scratch-run-directory)))

(defun cleanup-scratch-run ()
  "Delete this image's scratch parent (if any) and forget it, so a later
run in the same image gets a fresh one.  Safe to call when none exists.
Trap: everything under the parent dies -- close mmaps first."
  (let ((dir *scratch-run-directory*))
    (setf *scratch-run-directory* nil)
    (when dir
      (delete-scratch-tree dir))))

(defun %bare (path)
  "PATH's native name without its last slash."
  (string-right-trim "/" #-win32 (namestring path)
                         #+win32 (graph-db::%native-path path)))

#+win32
(defun %windows-link (target link flags)
  "CreateSymbolicLinkW with FLAGS, native paths.  Returns false where this
user may not: without administrator's rights, only Developer Mode allows it."
  (cffi:with-foreign-string (to (substitute #\\ #\/ target)
                                :encoding :utf-16le)
    (cffi:with-foreign-string (from link :encoding :utf-16le)
      (not (zerop (logand 255 (cffi:foreign-funcall
                               "CreateSymbolicLinkW" :pointer from
                               :pointer to :uint32 flags :uint32)))))))

#+win32
(defun %windows-junction (target link)
  "Make LINK a junction to the folder TARGET, native paths: Windows' older
kind of link, which every user may make."
  (uiop:run-program (list "cmd" "/c" "mklink" "/J"
                          (substitute #\\ #\/ link)
                          (substitute #\\ #\/ target)))
  t)

(defun make-symlink (target link &key junction)
  "Symlink LINK -> TARGET; NIL where that isn't possible.  With JUNCTION a
folder's link is a junction on Windows."
  #-win32
  (progn junction
         (ignore-errors
           (uiop:run-program (list "ln" "-s" (%bare target) (%bare link)))
           t))
  ;; Not ln: Git's makes a copy (GH #10010).
  #+win32
  (cond ((not (uiop:directory-exists-p target))
         (%windows-link (%bare target) (%bare link) 2))
        (junction (%windows-junction (%bare target) (%bare link)))
        (t (%windows-link (%bare target) (%bare link) 3))))

;; Every test system runs with the engine's tripwire on: a writer of a
;; store's file that does not enter the store's gate signals
;; (store-gate.lisp, GH #10119).  The benches turn it off for their
;; run (tests/perf/suite.lisp).
(setf graph-db::*gate-tripwire* t)
