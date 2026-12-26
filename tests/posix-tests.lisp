;;;; POSIX syscall wrappers.
(in-package #:graph-db/test)

(def-suite posix-suite :in graph-db-suite
  :description "Thin syscall wrappers over CFFI.")
(in-suite posix-suite)

(defun %open-rw (path)
  (graph-db::%posix-open path (logior graph-db::+o-creat+
                                      graph-db::+o-rdwr+)))

;;; ---------------------------------------------------------------------------
;;; GH #218.  open(2) is variadic; MODE must go through CFFI's varargs path.
;;;
;;; Every test above this point asserts only that the fd is valid, which is
;;; why the defect shipped: a file created with a garbage mode still yields a
;;; perfectly good descriptor to the process that created it.  The mode is the
;;; thing to assert.
;;; ---------------------------------------------------------------------------

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

;; ECL has no stat wrapper; a direct C call is the same idiom the fix under
;; test uses (GH #306).
#+ecl
(ffi:clines "#include <sys/stat.h>")

#+(or sbcl ecl)
(defun %stat-mode (path)
  #+sbcl (sb-posix:stat-mode (sb-posix:stat path))
  #+ecl (ffi:c-inline ((namestring path)) (:cstring) :int
                      "{ struct stat sb; stat(#0,&sb); @(return)=sb.st_mode; }"))

#+(or sbcl ecl)
(test posix-open-creates-with-exactly-the-requested-mode
  "Apple arm64 passes variadic arguments differently from fixed ones, so a
MODE handed to open(2) as a fixed argument is read from where the callee never
wrote.  Observed 0140 and 0200 on consecutive runs for a requested 0640 --
arbitrary, and different each time, which is why an equality assertion is the
only honest one.  Ablate by restoring the plain FOREIGN-FUNCALL in
%POSIX-OPEN: this goes red on Darwin/arm64.  It cannot fail on x86_64, where
the two conventions coincide -- that platform split is the whole of GH #218.
ECL needs its own ablation: CFFI's varargs form drops MODE there too (mode
000), so %POSIX-OPEN compiles a direct C call under #+ecl -- GH #306."
  #+win32
  (skip "Windows files have no mode; they inherit their folder's permissions")
  #-win32
  (with-temp-directory (dir)
    (let* ((path (namestring (merge-pathnames "modeprobe" dir)))
           (fd (graph-db::%posix-open path (logior graph-db::+o-creat+
                                                   graph-db::+o-rdwr+)
                                      #o640)))
      (graph-db::%posix-close fd)
      (is (= #o640 (logand #o777 (%stat-mode path)))
          "created with the requested mode, not an arbitrary one"))))

(test posix-open-creates-a-file-its-own-image-can-reopen
  "The consequence the mode bug actually had: %REGISTRY-APPEND (#186) reopens
the path it just created with an ordinary WITH-OPEN-FILE, and a mode without
owner read/write fails it EACCES -- after which no graph in the image opens at
all.  Weaker than the mode assertion above (a too-permissive mode passes) but
implementation-independent, so it holds where SB-POSIX is unavailable."
  (with-temp-directory (dir)
    (let* ((path (namestring (merge-pathnames "reopenme" dir)))
           (fd (%open-rw path)))
      (graph-db::%posix-close fd)
      (finishes
        (with-open-file (s path :direction :io :if-exists :append
                                :if-does-not-exist :error)
          (declare (ignorable s)))))))

(test flock-denies-a-second-open-file-description
  "flock locks attach to the open file description, not the process, so two
OPEN(2) calls in one image contend exactly as two processes would.  That is
what makes GH #182's guard testable without spawning a child."
  (with-temp-directory (dir)
    (let* ((path (namestring (merge-pathnames "lockme" dir)))
           (a (%open-rw path))
           (b (%open-rw path))
           (op (logior graph-db::+lock-ex+ graph-db::+lock-nb+)))
      (unwind-protect
           (progn
             (is-true (graph-db::%posix-flock a op)
                      "the first descriptor takes the lock")
             (is (null (graph-db::%posix-flock b op))
                 "the second is denied, and denial is NIL, not an error"))
        (graph-db::%posix-close a)
        (graph-db::%posix-close b)))))

(test flock-signals-rather-than-reporting-held-on-a-real-error
  "Acceptance criterion: a genuine failure must stay distinguishable from a
held lock.  EBADF on an invalid descriptor is the cheapest way to reach the
signalling branch -- if %ERRNO cannot report on this implementation, this test
is what catches the resulting misreport."
  (signals error (graph-db::%posix-flock -1 (logior graph-db::+lock-ex+
                                                    graph-db::+lock-nb+))))

(test flock-releases-on-close
  "Close is the only release path the clock uses -- CLOSE-SYSTEM-CLOCK closes
the fd rather than calling LOCK_UN -- so this is the release semantics that
matter."
  (with-temp-directory (dir)
    (let* ((path (namestring (merge-pathnames "lockme" dir)))
           (a (%open-rw path))
           (op (logior graph-db::+lock-ex+ graph-db::+lock-nb+)))
      ;; A is closed mid-test -- that close IS the release under test -- so
      ;; the cleanup is conditional rather than unconditional, or a clean run
      ;; would double-close.  Without the guard, a real error from
      ;; %POSIX-FLOCK exits non-locally past the close and leaks a held lock
      ;; into the rest of the run.
      (unwind-protect
           (progn
             (is-true (graph-db::%posix-flock a op))
             (graph-db::%posix-close a)
             (setf a nil)
             (let ((b (%open-rw path)))
               (unwind-protect
                    (is-true (graph-db::%posix-flock b op)
                             "closing the holder frees the lock")
                 (graph-db::%posix-close b))))
        (when a (graph-db::%posix-close a))))))

(test data-extents-walk-the-file
  "#434: %POSIX-DATA-EXTENTS lists (START . END) data runs and the file
length.  Run boundaries are the filesystem's -- ext4 reports 4 KiB
blocks, APFS 16 KiB and it may allocate a small gap between two writes
(seen on mac-m3max-1, 2026-10-31) -- so this asserts what every filesystem
must agree on: written pages lie inside runs, a wide gap lies inside
none, data is far below the apparent size, a trailing hole from
ftruncate adds nothing.  SUPPORTED-P is NIL only without SEEK_DATA,
never on Linux or macOS."
  (let ((path (namestring
               (graph-db-test-scratch:make-scratch-file-name
                "extents" "dat")))
        (page (make-array 4096 :element-type '(unsigned-byte 8)
                               :initial-element 9))
        (mib (* 1024 1024)))
    (labels ((extents ()
               (multiple-value-bind (extents length supported)
                   (graph-db::%posix-data-extents path)
                 (is-true supported "SEEK_DATA unsupported?")
                 (values (and supported extents) length supported)))
             (covered-p (extents start end)
               (some (lambda (run) (and (<= (car run) start)
                                        (<= end (cdr run))))
                     extents))
             (data-bytes (extents)
               (loop for (start . end) in extents sum (- end start))))
      (unwind-protect
           (progn
             (with-open-file (s path :direction :output
                                     :element-type '(unsigned-byte 8)
                                     :if-does-not-exist :create))
             (multiple-value-bind (extents length) (extents)
               (is (null extents) "empty file: ~S" extents)
               (is (eql 0 length)))
             (with-open-file (s path :direction :output
                                     :element-type '(unsigned-byte 8)
                                     :if-exists :supersede)
               (write-sequence page s))
             (multiple-value-bind (extents length supported) (extents)
               (when supported
                 (is (equal '((0 . 4096)) extents) "dense: ~S" extents))
               (is (eql 4096 length)))
             (%make-sparse-file path)
             (with-open-file (s path :direction :output
                                     :element-type '(unsigned-byte 8)
                                     :if-exists :overwrite)
               (write-sequence page s)
               (file-position s (* 64 mib))
               (write-sequence page s)
               ;; A zero byte at the end allocates a block, as the
               ;; engine's %POSIX-EXTEND-FILE-BACKING does.  Not on
               ;; Windows, which may leave a zero in a hole a hole.
               (file-position s (1- (* 80 mib)))
               (write-byte #-win32 0 #+win32 7 s))
             (let ((before 0))
               (multiple-value-bind (extents length supported) (extents)
                 (is (eql (* 80 mib) length))
                 (when supported
                   (is (covered-p extents 0 4096) "page at 0: ~S" extents)
                   (is (covered-p extents (* 64 mib) (+ (* 64 mib) 4096))
                       "page at 64 MiB: ~S" extents)
                   (is (covered-p extents (1- (* 80 mib)) (* 80 mib))
                       "zero block at the end: ~S" extents)
                   (is (notany (lambda (run) (and (< (car run) (* 63 mib))
                                                  (< mib (cdr run))))
                               extents)
                       "the gap 1..63 MiB must be a hole: ~S" extents)
                   (setf before (data-bytes extents))
                   (is (< before (* 40 mib))
                       "data ~D bytes should be far below 80 MiB" before)))
               ;; ftruncate makes a hole with no block behind it.
               (%truncate-file path (* 96 mib))
               (multiple-value-bind (extents length supported) (extents)
                 (is (eql (* 96 mib) length))
                 (when supported
                   (is (eql before (data-bytes extents))
                       "a trailing hole adds no data: ~S" extents)
                   (is (notany (lambda (run) (> (cdr run) (* 80 mib)))
                               extents)
                       "no run reaches into the trailing hole: ~S"
                       extents)))))
        (ignore-errors (delete-file path))))))

(test allocated-size-sees-through-sparse-files
  "GH #274: a sparse file's allocated size tracks its data extents, not
its apparent length; a dense file reports its length, an empty file 0.
NIL means a filesystem without SEEK_DATA, which no Linux filesystem in
use here is -- there it is a failure, not a skip (#438)."
  (let ((path (namestring
               (graph-db-test-scratch:make-scratch-file-name
                "sparse" "dat")))
        (page (make-array 4096 :element-type '(unsigned-byte 8)
                               :initial-element 7)))
    (flet ((allocated ()
             (let ((alloc (graph-db::%posix-allocated-size path)))
               #+graph-db-posix-linux
               (is-true alloc "the SEEK_DATA walk answered NIL")
               alloc)))
      (unwind-protect
           (progn
             (with-open-file (s path :direction :output
                                     :element-type '(unsigned-byte 8)
                                     :if-does-not-exist :create))
             (let ((alloc (allocated)))
               (when alloc (is (eql 0 alloc) "empty file: ~D" alloc)))
             (with-open-file (s path :direction :output
                                     :element-type '(unsigned-byte 8)
                                     :if-exists :supersede)
               (write-sequence page s))
             (let ((alloc (allocated)))
               (when alloc (is (eql 4096 alloc) "dense page: ~D" alloc)))
             (%make-sparse-file path)
             (with-open-file (s path :direction :output
                                     :element-type '(unsigned-byte 8)
                                     :if-exists :overwrite)
               ;; 64 MiB apparent, one page of data at the end.
               (file-position s (* 64 1024 1024))
               (write-sequence page s))
             (let ((alloc (allocated)))
               (when alloc
                 (is (< alloc (* 8 1024 1024))
                     "allocated ~D should be far below the 64MiB apparent"
                     alloc)
                 (is (plusp alloc)))))
        (ignore-errors (delete-file path))))))

;;; ---------------------------------------------------------------------------
;;; GH #537.  A commit writes its .txn file through a descriptor: the
;;; bytes with %POSIX-WRITE-OCTETS, the id in place with
;;; %POSIX-PWRITE-OCTETS.
;;; ---------------------------------------------------------------------------

(defun %file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun %octets (&rest values)
  (make-array (length values) :element-type '(unsigned-byte 8)
                              :initial-contents values))

(test an-open-takes-a-pathname-as-the-system-reads-it
  "Not as Lisp writes it, with an escape before the [ (GH #10091)."
  (with-temp-directory (dir)
    (let ((file (uiop:parse-native-namestring
                 (concatenate 'string (graph-db::%native-path dir)
                              "x[1]"))))
      (graph-db::%posix-close
       (graph-db::%posix-open file (logior graph-db::+o-creat+
                                           graph-db::+o-wronly+)))
      (is (equal '("x[1]") (graph-db::%posix-directory-names
                            (graph-db::%native-path dir)))))))

(test write-octets-writes-the-whole-vector
  "Three mebibytes go out whole and in order, after what the
descriptor's position had passed."
  (with-temp-directory (dir)
    (let* ((path (merge-pathnames "whole.bin" dir))
           (count (* 3 1024 1024))
           (octets (make-array count :element-type '(unsigned-byte 8)))
           (fd (%open-rw path)))
      (dotimes (i count)
        (setf (aref octets i) (mod (* i 31) 251)))
      (unwind-protect
           (progn
             (is (= 2 (graph-db::%posix-write-octets fd (%octets 1 2))))
             (is (= count (graph-db::%posix-write-octets fd octets))))
        (graph-db::%posix-close fd))
      (let ((read (%file-octets path)))
        (is (= (+ 2 count) (length read)))
        (is (equalp (%octets 1 2) (subseq read 0 2)))
        (is (equalp octets (subseq read 2)))))))

(test write-octets-goes-on-after-a-short-write
  "write(2) may take fewer bytes than it was given; the rest follows."
  (with-temp-directory (dir)
    (let* ((path (merge-pathnames "short.bin" dir))
           (octets (make-array 5000 :element-type '(unsigned-byte 8)))
           (fd (%open-rw path))
           (calls 0)
           (orig (fdefinition 'graph-db::%posix-write)))
      (dotimes (i 5000)
        (setf (aref octets i) (mod i 199)))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::%posix-write)
                   (lambda (fd ptr count)
                     (incf calls)
                     (funcall orig fd ptr (min count 1000))))
             (is (= 5000 (graph-db::%posix-write-octets fd octets))))
        (setf (fdefinition 'graph-db::%posix-write) orig)
        (graph-db::%posix-close fd))
      (is (= 5 calls) "five writes of a thousand bytes")
      (is (equalp octets (%file-octets path))))))

(test pwrite-octets-writes-in-place
  "The octets land at the offset; the other bytes, the length and the
descriptor's position are as they were."
  (with-temp-directory (dir)
    (let* ((path (merge-pathnames "place.bin" dir))
           (fd (%open-rw path)))
      (unwind-protect
           (progn
             (graph-db::%posix-write-octets
              fd (make-array 20 :element-type '(unsigned-byte 8)
                                :initial-element 7))
             (graph-db::%posix-lseek fd 2 graph-db::+seek-set+)
             (is (= 8 (graph-db::%posix-pwrite-octets
                       fd (%octets 1 2 3 4 5 6 7 8) 10)))
             ;; The position is still 2: this lands there.
             (graph-db::%posix-write-octets fd (%octets 9)))
        (graph-db::%posix-close fd))
      (is (equalp (%octets 7 7 9 7 7 7 7 7 7 7 1 2 3 4 5 6 7 8 7 7)
                  (%file-octets path))))))

;;; ---------------------------------------------------------------------------
;;; GH #10003.  What a port must keep, asked of every platform.
;;; ---------------------------------------------------------------------------

(test w32-pread-past-four-gigabytes-moves-nothing
  "Read from past 4 GiB, and across the end there; the descriptor's
position is as it was (GH #10091)."
  (with-temp-directory (dir)
    (let* ((path (merge-pathnames "far.bin" dir))
           (at (+ (ash 1 32) 5))
           (buf (%octets 0 0 0 0))
           (fd (%open-rw path)))
      (unwind-protect
           (progn
             (graph-db::%mark-sparse fd)
             (graph-db::%posix-pwrite-octets fd (%octets 1 2 3) at)
             (is (= 3 (graph-db::%posix-pread-octets fd buf at)))
             (is (equalp (%octets 1 2 3 0) buf))
             (is (= 0 (graph-db::%posix-pread-octets fd buf (+ at 9))))
             ;; Written at the position, which is still 0.
             (graph-db::%posix-write-octets fd (%octets 9))
             (is (= 2 (graph-db::%posix-pread-octets fd buf 0 2)))
             (is (equalp (%octets 9 0 3 0) buf)))
        (graph-db::%posix-close fd)))))

(test w32-pwrite-past-four-gigabytes
  "A file offset is 64 bits wide: octets written past 4 GiB land there,
and not at the offset's low half."
  (with-temp-directory (dir)
    (let* ((path (merge-pathnames "far.bin" dir))
           (at (+ (ash 1 32) 5))
           (fd (%open-rw path)))
      (unwind-protect
           (progn
             (graph-db::%mark-sparse fd)
             (is (= 3 (graph-db::%posix-pwrite-octets
                       fd (%octets 1 2 3) at)))
             (is (= (+ at 3) (graph-db::%posix-file-size-fd fd))))
        (graph-db::%posix-close fd))
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (is (= 0 (read-byte in)))
        (file-position in at)
        (is (= 1 (read-byte in)))))))

(test w32-extending-never-shortens
  "Extending a file to less than its length leaves the length alone."
  (with-temp-directory (dir)
    (let ((fd (%open-rw (merge-pathnames "long.bin" dir))))
      (unwind-protect
           (progn
             (graph-db::%posix-write-octets
              fd (make-array 100 :element-type '(unsigned-byte 8)
                                 :initial-element 7))
             (graph-db::%posix-extend-file-backing fd 50)
             (is (= 100 (graph-db::%posix-file-size-fd fd)))
             (graph-db::%posix-extend-file-backing fd 150)
             (is (= 150 (graph-db::%posix-file-size-fd fd))))
        (graph-db::%posix-close fd)))))

(test w32-rename-replaces-a-file-that-is-open
  "The name has the new octets, and a descriptor on the replaced file
still works."
  (with-temp-directory (dir)
    (let* ((old (merge-pathnames "old.bin" dir))
           (new (merge-pathnames "new.bin" dir))
           (held (%open-rw old)))
      (unwind-protect
           (progn
             (graph-db::%posix-write-octets held (%octets 1 1))
             (let ((fd (%open-rw new)))
               (graph-db::%posix-write-octets fd (%octets 2 2 2))
               (graph-db::%posix-close fd))
             (graph-db::%posix-rename new old)
             (is (equalp (%octets 2 2 2) (%file-octets old)))
             (is (null (probe-file new)))
             (is (= 2 (graph-db::%posix-file-size-fd held))))
        (graph-db::%posix-close held)))))

(defun %w32-octet-file (path &rest octets)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out))
  path)

(defun %w32-bare (directory)
  "DIRECTORY's native path without its last slash, as backup.lisp has it."
  (string-right-trim "/" (graph-db::%native-path directory)))

(test w32-rename-takes-a-name-outside-the-bmp
  "Such a character is two 16-bit units on Windows, not one."
  (with-temp-directory (dir)
    (let* ((from (%w32-octet-file (merge-pathnames "from.bin" dir) 1 2))
           (name (concatenate 'string "graph-" (string (code-char #x1F33B))
                              "-end.bin"))
           (to (concatenate 'string (%w32-bare dir) "/" name)))
      (graph-db::%posix-rename from to)
      (is (equal (list name) (graph-db::%posix-directory-names dir)))
      ;; Back, as SBCL's own streams on Windows cannot open such a name.
      (graph-db::%posix-rename to from)
      (is (equalp (%octets 1 2) (%file-octets from))))))

(test w32-directory-names-are-whole
  "Every name but . and .., dotfiles and other alphabets too."
  (with-temp-directory (dir)
    (let ((names (list ".dot" "plain.txt" "Київ.txt")))
      (dolist (name names)
        (%w32-octet-file (merge-pathnames name dir) 1))
      (is (equal names (sort (graph-db::%posix-directory-names dir)
                             #'string<))))
    (is (null (let ((empty (merge-pathnames "empty/" dir)))
                (ensure-directories-exist empty)
                (graph-db::%posix-directory-names empty))))
    (signals error
      (graph-db::%posix-directory-names (merge-pathnames "none/" dir)))))

(test w32-realpath
  "A path without its . and .., and NIL for what does not exist."
  (with-temp-directory (dir)
    (let ((bare (%w32-bare dir)))
      (ensure-directories-exist (merge-pathnames "a/" dir))
      (%w32-octet-file (merge-pathnames "a/f.txt" dir) 1)
      (let ((real (graph-db::%posix-realpath
                   (concatenate 'string bare "/a/../a/./f.txt"))))
        (is (equal real (graph-db::%posix-realpath
                         (concatenate 'string bare "/a/f.txt"))))
        (is (uiop:string-suffix-p real "/a/f.txt"))
        (is (null (search ".." real)))
        (is (null (find #\? real)) "Windows' own prefix is still on: ~A" real)
        (is (null (find #\\ real))))
      (is (null (graph-db::%posix-realpath
                 (concatenate 'string bare "/none.txt")))))))

(test w32-links
  "A link's target is read, and removing the link leaves its target."
  (with-temp-directory (dir)
    (let* ((bare (%w32-bare dir))
           (target (concatenate 'string bare "/target"))
           (link (concatenate 'string bare "/link")))
      (ensure-directories-exist (merge-pathnames "target/" dir))
      (%w32-octet-file (merge-pathnames "target/kept.txt" dir) 1)
      (is (null (graph-db::%posix-readlink target)))
      (is (null (graph-db::%posix-readlink
                 (concatenate 'string target "/kept.txt"))))
      (is (null (graph-db::%posix-readlink
                 (concatenate 'string bare "/none"))))
      (if (not (%make-directory-link target link))
          (skip "this user may not make links here")
          (progn
            (is (equal target (graph-db::%posix-readlink link)))
            (is-true (graph-db::%posix-directory-p link))
            (is (equal (graph-db::%posix-realpath target)
                       (graph-db::%posix-realpath link)))
            (is (equal '("kept.txt")
                       (graph-db::%posix-directory-names link)))
            (graph-db::%posix-unlink link)
            (is (null (graph-db::%posix-readlink link)))
            (is (equal '("kept.txt")
                       (graph-db::%posix-directory-names target)))
            ;; and one whose target is gone
            (%make-directory-link (concatenate 'string bare "/gone") link)
            (is (equal (concatenate 'string bare "/gone")
                       (graph-db::%posix-readlink link)))
            (is-false (graph-db::%posix-directory-p link))
            (graph-db::%posix-unlink link)
            (is (equal '("target")
                       (graph-db::%posix-directory-names dir))))))))

(test w32-directory-p
  (with-temp-directory (dir)
    (%w32-octet-file (merge-pathnames "file" dir) 1)
    (let ((bare (%w32-bare dir)))
      (is-true (graph-db::%posix-directory-p bare))
      (is-true (graph-db::%posix-directory-p dir))
      (is-false (graph-db::%posix-directory-p
                 (concatenate 'string bare "/file")))
      (is-false (graph-db::%posix-directory-p
                 (concatenate 'string bare "/none"))))))

(test w32-unlink-and-rmdir
  "Each removes its own kind; a folder with a file in it stays."
  (with-temp-directory (dir)
    (let* ((bare (%w32-bare dir))
           (folder (concatenate 'string bare "/folder"))
           (file (concatenate 'string folder "/file.txt")))
      (ensure-directories-exist (merge-pathnames "folder/" dir))
      (%w32-octet-file (merge-pathnames "folder/file.txt" dir) 1)
      (signals error (graph-db::%posix-rmdir folder))
      (signals error (graph-db::%posix-unlink folder))
      (is (equal '("file.txt") (graph-db::%posix-directory-names folder)))
      (graph-db::%posix-unlink file)
      (is (null (graph-db::%posix-directory-names folder)))
      (signals error (graph-db::%posix-unlink file))
      (signals error (graph-db::%posix-unlink folder)
        "an empty folder is no file either")
      (is (equal '("folder") (graph-db::%posix-directory-names dir)))
      (graph-db::%posix-rmdir folder)
      (is (null (graph-db::%posix-directory-names dir))))))

(test w32-fsync-directory
  (with-temp-directory (dir)
    (finishes (graph-db::%posix-fsync-directory dir))
    (finishes (graph-db::%posix-fsync-directory (%w32-bare dir)))
    (signals error
      (graph-db::%posix-fsync-directory (merge-pathnames "none/" dir)))))

(test w32-random-bytes
  (let ((a (graph-db::get-random-bytes))
        (b (graph-db::get-random-bytes)))
    (is (= 16 (length a) (length b)))
    (is (typep a '(simple-array (unsigned-byte 8) (*))))
    (is (not (equalp a b)))
    (is (= 100 (length (graph-db::get-random-bytes 100))))))

(test w32-boot-identity-fits-a-count-journal
  "Its header holds 63 characters, one octet each (count-journal.lisp)."
  (let ((identity (graph-db::boot-identity)))
    (is (<= 1 (length identity) 63))
    (is (every (lambda (c) (< 31 (char-code c) 127)) identity))
    (is (equal identity (graph-db::boot-identity)))))

;;; ---------------------------------------------------------------------------
;;; Deletes and renames of a store's files (GH #10008): the Lisp's own fail
;;; at once on Windows while a virus scanner holds the file.
;;; ---------------------------------------------------------------------------

(defun %plain-delete-lines (file)
  "\"NAME:LINE\" for each line of FILE, comments aside, that deletes or
renames by the Lisp's or UIOP's own function."
  (with-open-file (in file :external-format :utf-8)
    (loop for line = (read-line in nil)
          for n from 1
          while line
          when (and (not (uiop:string-prefix-p
                          ";" (string-left-trim " " line)))
                    (some (lambda (call) (search call line))
                          '("(delete-file" "#'delete-file" "(rename-file"
                            "uiop:delete-directory-tree"
                            "uiop:delete-file-if-exists"
                            ;; This one loses a file's holes (#10066).
                            "uiop:copy-file")))
            collect (format nil "~A:~D" (pathname-name file) n))))

(test store-deletes-go-through-one-function
  "Not in the files whose deletes only tests call."
  (let ((files (remove-if
                (lambda (file)
                  (let ((name (pathname-name file)))
                    (or (uiop:string-prefix-p "test" name)
                        (member name '("posix" "win32" "linear-hash"
                                       "vev-index")
                                :test #'string=))))
                (directory (merge-pathnames
                            "*.lisp"
                            (asdf:system-source-directory :graph-db))))))
    (is (< 50 (length files)))
    (is (equal '() (mapcan #'%plain-delete-lines files)))))

(test delete-file-says-when-there-is-none
  (with-temp-directory (dir)
    (let ((file (merge-pathnames "a file.txt" dir)))
      (signals error (graph-db::%delete-file file))
      (dolist (name (list file (namestring file)))
        (with-open-file (out file :direction :output) (write-line "x" out))
        (graph-db::%delete-file name)
        (is (null (probe-file file)))))))

(test posix-pread-at-offset-and-eof
  (with-temp-directory (dir)
    (let* ((data (%octets 1 2 3 4 5 6 7 8))
           (buf (make-array 8 :element-type '(unsigned-byte 8)))
           (fd (%open-rw (merge-pathnames "pread.bin" dir))))
      (unwind-protect
           (progn
             (graph-db::%posix-pwrite-octets fd data 100)
             (is (= 8 (graph-db::%posix-pread-octets fd buf 100)))
             (is (equalp data buf))
             (is (= 3 (graph-db::%posix-pread-octets fd buf 105 8)))
             (is (equalp (%octets 6 7 8) (subseq buf 0 3)))
             (is (= 0 (graph-db::%posix-pread-octets fd buf 108)))
             (is (= 2 (graph-db::%posix-pread-octets fd buf 100 2)))
             (is (equalp (%octets 1 2 8) (subseq buf 0 3)))
             (signals error (graph-db::%posix-pread-octets fd buf 100 9)))
        (graph-db::%posix-close fd))
      (signals error (graph-db::%posix-pread-octets fd buf 100)))))

(test posix-fdatasync-open-and-closed
  (with-temp-directory (dir)
    (let ((fd (%open-rw (merge-pathnames "sync.bin" dir))))
      (unwind-protect
           (finishes (graph-db::%posix-fdatasync fd))
        (graph-db::%posix-close fd))
      (signals error (graph-db::%posix-fdatasync fd)))))
