;;;; Scratch-space manager tests (GH #214).
;;;;
;;;; The sweep tests operate ONLY on fabricated roots the test owns --
;;;; never on the real temp root, whose live entries belong to concurrent
;;;; runs on this shared host.

(in-package #:graph-db/test)

(def-suite scratch-cleanup-suite
  :description "Per-run scratch parent + stale sweep (GH #214)."
  :in graph-db-suite)

(in-suite scratch-cleanup-suite)

(test scratch-lives-under-run-parent
  "Fixture scratch (dirs and file names) lands under the per-run parent."
  (let ((parent (namestring (graph-db-test-scratch:scratch-run-directory)))
        (dir (make-temp-directory))
        (file (make-temp-file-name "sc214" "dat")))
    (unwind-protect
         (progn
           (is (uiop:string-prefix-p parent (namestring dir)))
           (is (uiop:string-prefix-p parent (namestring file))))
      (graph-db-test-scratch:delete-scratch-tree dir))))

(defun make-fake-scratch-entry (root name)
  "Create directory or plain-file NAME under ROOT; returns its pathname.
NAME ending in / makes a directory."
  (let ((path (merge-pathnames name root)))
    (if (uiop:directory-pathname-p path)
        (ensure-directories-exist path)
        (with-open-file (s path :direction :output
                                :if-does-not-exist :create)
          (declare (ignorable s))))
    path))

;; MOST-NEGATIVE-FIXNUM (not 0) so any age qualifies even when a
;; filesystem timestamp runs ahead of GET-UNIVERSAL-TIME.
(test sweep-deletes-stale-matching-entries
  "With every age qualifying, the sweep removes every matching entry in
a fabricated root -- legacy flat dirs, old run parents, loose files --
and never touches non-matching names."
  (with-temp-directory (root)
    (let ((stale-dir (make-fake-scratch-entry root "graph-db-test-old1/"))
          (stale-run (make-fake-scratch-entry root "graph-db-test-run-old2/"))
          (stale-file (make-fake-scratch-entry root "graph-db-test-old3.dat"))
          (other-dir (make-fake-scratch-entry root "keepme-dir/"))
          (other-file (make-fake-scratch-entry root "keepme.dat"))
          ;; Near-miss: shares "graph-db-test" but not the "-" boundary.
          (near-miss (make-fake-scratch-entry root "graph-db-testx/")))
      (is (= 3 (graph-db-test-scratch:sweep-stale-scratch
                :root root :max-age-seconds most-negative-fixnum)))
      (is (null (uiop:directory-exists-p stale-dir)))
      (is (null (uiop:directory-exists-p stale-run)))
      (is (null (probe-file stale-file)))
      (is (not (null (uiop:directory-exists-p other-dir))))
      (is (not (null (probe-file other-file))))
      (is (not (null (uiop:directory-exists-p near-miss)))))))

(test sweep-skips-symlinks
  "Symlinks with matching names are SKIPPED, never followed: deleting
through a dir link would empty its target (GH #214).  Pinned behavior:
the link itself survives too."
  (with-temp-directory (root)
    (let* ((victim (merge-pathnames "victim-dir/" root))
           (victim-file (merge-pathnames "victim.dat" victim))
           (dir-link (merge-pathnames "graph-db-test-evil/" root))
           (file-link (merge-pathnames "graph-db-test-evil.dat" root)))
      (ensure-directories-exist victim)
      (with-open-file (s victim-file :direction :output
                                     :if-does-not-exist :create)
        (write-string "keep" s))
      (if (not (and (graph-db-test-scratch:make-symlink victim dir-link)
                    (graph-db-test-scratch:make-symlink victim-file file-link)))
          (skip "no symlink support on this host")
          (progn
            (is (= 0 (graph-db-test-scratch:sweep-stale-scratch
                      :root root
                      :max-age-seconds most-negative-fixnum)))
            (is (not (null (uiop:directory-exists-p victim))))
            (is (not (null (probe-file victim-file))))
            ;; The links resolve to intact targets, so they still exist.
            (is (not (null (uiop:directory-exists-p dir-link))))
            (is (not (null (probe-file file-link)))))))))

(test sweep-stops-at-a-link-inside
  "An old folder goes; what the links in it reach stays (GH #10010)."
  (with-temp-directory (root)
    (let ((old (merge-pathnames "graph-db-test-old/" root))
          (outside (merge-pathnames "outside/" root)))
      (unless (%sf-plant-links old outside)
        (skip "No links without Developer Mode."))
      ;; One with a matching name is skipped, as SWEEP-SKIPS-SYMLINKS has it.
      #+win32
      (%sf-junction (%w32-bare outside)
                    (%w32-bare (merge-pathnames "graph-db-test-link/" root)))
      (is (= 1 (graph-db-test-scratch:sweep-stale-scratch
                :root root :max-age-seconds most-negative-fixnum)))
      (is-false (uiop:directory-exists-p old))
      (is-true (%sf-kept-p outside)))))

(test the-clean-up-of-a-run-stops-at-a-link
  "So does the deletion of a run's own folder (GH #10010)."
  (with-temp-directory (root)
    (let ((run (merge-pathnames "graph-db-test-run-1/" root))
          (outside (merge-pathnames "outside/" root)))
      (unless (%sf-plant-links run outside)
        (skip "No links without Developer Mode."))
      (let ((graph-db-test-scratch::*scratch-run-directory* run))
        (graph-db-test-scratch:cleanup-scratch-run)
        (is-false graph-db-test-scratch::*scratch-run-directory*))
      (is-false (uiop:directory-exists-p run))
      (is-true (%sf-kept-p outside)))))

(test a-scratch-tree-that-is-a-link-loses-only-the-link
  "What it leads to stays (GH #10010)."
  (with-temp-directory (root)
    (let ((link (merge-pathnames "graph-db-test-link/" root))
          (outside (merge-pathnames "outside/" root)))
      (%sf-write (merge-pathnames "keep.txt" outside) "kept")
      (if (%make-directory-link (%w32-bare outside) (%w32-bare link))
          (progn
            (graph-db-test-scratch:delete-scratch-tree link)
            (is-true (%sf-kept-p outside))
            (is (equal '("outside")
                       (graph-db::%posix-directory-names root))))
          (skip "No links without Developer Mode.")))))

(test sweep-keeps-fresh-matching-entries
  "Entries younger than the age threshold survive the sweep, matching
name or not -- the guard that makes the sweep safe beside live runs."
  (with-temp-directory (root)
    (let ((fresh-dir (make-fake-scratch-entry root "graph-db-test-fresh/"))
          (fresh-file (make-fake-scratch-entry root "graph-db-conc-f.dat")))
      (is (= 0 (graph-db-test-scratch:sweep-stale-scratch
                :root root :max-age-seconds most-positive-fixnum)))
      (is (not (null (uiop:directory-exists-p fresh-dir))))
      (is (not (null (probe-file fresh-file)))))))

(test sweep-leaves-what-another-user-owns
  "On a shared temp root its owner could put a link in its place between
the look and the deletion (GH #10071)."
  #+win32 (skip "A user's temporary folder is the user's own here.")
  #-win32
  (with-temp-directory (root)
    (make-fake-scratch-entry root "graph-db-test-mine/")
    (make-fake-scratch-entry root "graph-db-test-theirs/")
    (make-fake-scratch-entry root "graph-db-test-theirs.dat")
    (is (null (set-exclusive-or
               '("graph-db-test-mine" "graph-db-test-theirs"
                 "graph-db-test-theirs.dat")
               (graph-db-test-scratch::%own-names root)
               :test #'equal)))
    (let ((old #'graph-db-test-scratch::%own-names))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db-test-scratch::%own-names)
                   (constantly '("graph-db-test-mine")))
             (is (= 1 (graph-db-test-scratch:sweep-stale-scratch
                       :root root :max-age-seconds most-negative-fixnum))))
        (setf (fdefinition 'graph-db-test-scratch::%own-names) old)))
    (is-false (uiop:directory-exists-p
               (merge-pathnames "graph-db-test-mine/" root)))
    (is-true (uiop:directory-exists-p
              (merge-pathnames "graph-db-test-theirs/" root)))
    (is-true (probe-file (merge-pathnames "graph-db-test-theirs.dat"
                                          root)))))

(test tests-delete-folders-through-one-function
  "UIOP's goes through links on Windows, and fails there at once while a
virus scanner holds a file (GH #10071)."
  (let ((files (directory
                (merge-pathnames "tests/**/*.lisp"
                                 (asdf:system-source-directory
                                  :graph-db)))))
    (is (< 200 (length files)))
    (is (equal '()
               (loop for file in files
                     ;; The function, the names of what is not to be
                     ;; called, and a script that loads no test system.
                     unless (member (pathname-name file)
                                    '("scratch" "posix-tests" "lock-waits"
                                      "scratch-cleanup-tests")
                                    :test #'string=)
                       append (loop for line in (uiop:read-file-lines
                                                 file :external-format :utf-8)
                                    when (search "delete-directory-tree" line)
                                      collect (cons (pathname-name file)
                                                    line)))))))
