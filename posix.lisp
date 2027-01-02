(in-package :graph-db)

;;;; Minimal direct-CFFI POSIX shim.
;;;;
;;;; Replaces the osicat dependency in the embeddable core (used by mmap.lisp,
;;;; transactions.lisp, node-id.lisp).  osicat ships a C grovel/wrapper that must
;;;; be cross-built per target; calling libc / Bionic directly via foreign-funcall
;;;; removes that native build step so graph-db/core cross-compiles to
;;;; aarch64-linux-android under ECL+NDK with nothing to compile but Lisp->C.
;;;; (The codebase already calls foreign-funcall "write" directly in mmap.lisp;
;;;; this just completes the set.)
;;;;
;;;; All targets are LP64 -- long = off_t = size_t = 64-bit -- on both the desktop
;;;; validation host (darwin-arm64) and the deployment target
;;;; (aarch64-linux-android).  Constants that differ between Darwin and
;;;; Linux/Bionic are gated on #+darwin; everything else assumes the Linux ABI
;;;; (which is what Bionic follows).

;;; ---------------------------------------------------------------------------
;;; Constants.  open(2) flags, lseek(2) whence, mmap(2) prot/flags, msync flags.
;;; Several differ between Darwin and Linux/Bionic.  CRUCIAL for cross-compiling:
;;; these are evaluated at COMPILE time against the HOST's *features*, so a plain
;;; #+darwin gate would bake Mac values into an Android (Linux) target.  Pick the
;;; Linux/Bionic values whenever the TARGET is Linux-like: either we're building
;;; for Android (the build pushes :graph-db-android) or the host itself isn't
;;; Darwin.  Only a native Darwin build (no android flag) takes the Darwin values.
;;; ---------------------------------------------------------------------------
(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (or (member :graph-db-android *features*)
            (not (member :darwin *features*)))
    (pushnew :graph-db-posix-linux *features*)))

(defconstant +o-rdonly+ 0)
(defconstant +o-wronly+ 1)
(defconstant +o-rdwr+   2)
(defconstant +o-creat+  #+graph-db-posix-linux #o100 #-graph-db-posix-linux #x0200)
(defconstant +o-trunc+
  #+graph-db-posix-linux #o1000 #-graph-db-posix-linux #x0400)

(defconstant +seek-set+ 0)
(defconstant +seek-end+ 2)

;;; flock(2).  Same values on Linux and Darwin, so unlike the mmap and open
;;; flags above these need no platform conditional.  No +LOCK-UN+: the clock
;;; releases by closing the fd (GH #182).
(defconstant +lock-ex+ 2)
(defconstant +lock-nb+ 4)

;;; EWOULDBLOCK == EAGAIN on both targets, but the value differs.
(defconstant +eagain+ #+graph-db-posix-linux 11 #-graph-db-posix-linux 35)

(defconstant +prot-none+  0)
(defconstant +prot-read+  1)
(defconstant +prot-write+ 2)

(defconstant +map-shared+    #x01)
(defconstant +map-private+   #x02)
(defconstant +map-fixed+     #x10)
(defconstant +map-anonymous+ #+graph-db-posix-linux #x20   #-graph-db-posix-linux #x1000)
(defconstant +map-noreserve+ #+graph-db-posix-linux #x4000 #-graph-db-posix-linux #x40)

;; MAP_FIXED_NOREPLACE (Linux 4.17+).  "Place the mapping at exactly ADDR, or
;; fail with EEXIST" -- the opposite of MAP_FIXED, which places it there by
;; EVICTING whatever was already mapped.  Used by %MAP-CLAIM.
;;
;; Darwin has no equivalent, so it contributes NO BIT there (0).  That is
;; deliberate and it is SAFE.  Do NOT be tempted to substitute +MAP-FIXED+ as a
;; fallback: MAP_FIXED would clobber whatever occupies the range, which is the
;; one outcome this whole mechanism exists to avoid.
;;
;; An unknown flag bit is simply IGNORED by the kernel, which leaves ADDR as an
;; ADVISORY HINT -- it does NOT degrade to MAP_FIXED.  Measured on two kernels
;; (a page mapped with a sentinel, then reclaimed at the same address with this
;; flag):
;;
;;   Linux 5.15.0-179 -- flag honoured: rejected with EEXIST, sentinel intact.
;;   Linux 4.15.0-213 -- flag ignored:  mapping landed at a DIFFERENT address,
;;                                      sentinel intact.
;;
;; So the flag is an efficiency win where it exists (a clean rejection instead
;; of a map-then-unmap), and the actual SAFETY property everywhere -- Darwin,
;; pre-4.17 Linux, 4.17+ Linux alike -- is the caller's post-hoc check that the
;; address it got back is exactly the address it asked for.  No version gate is
;; needed or wanted.
(defconstant +map-fixed-noreplace+
  #+graph-db-posix-linux #x100000 #-graph-db-posix-linux 0)

(defconstant +ms-sync+       #+graph-db-posix-linux #x04   #-graph-db-posix-linux #x10) ; Linux 4, Darwin 16

;; (void *)-1 as an unsigned 64-bit address: mmap's failure sentinel (MAP_FAILED).
(defconstant +map-failed-address+ (1- (expt 2 64)))

;;; ---------------------------------------------------------------------------
;;; Syscall wrappers.  size_t -> :unsigned-long, off_t -> :long, mode_t ->
;;; :unsigned-int (all correct on the LP64 targets above).
;;; ---------------------------------------------------------------------------
(declaim (inline %posix-close %posix-lseek %posix-fchmod %posix-munmap
                 %posix-msync))

;; %POSIX-OPEN's #+ecl c-inline needs open(2)'s declaration.
#+ecl
(ffi:clines "#include <fcntl.h>")

;; The commit log's tests swap these two (GH #10077).
(declaim (notinline %posix-open %posix-fsync-directory))
(defun %posix-open (path flags &optional (mode #o640))
  "open(2).  PATH is as %NATIVE-PATH reads it: a string goes as it is.
Returns the fd, signals on error.

MODE rides CFFI's VARARGS path, not a plain FOREIGN-FUNCALL.  open(2) is
`int open(const char *, int, ...)`, and Apple arm64 passes a variadic argument
differently from a fixed one, so a fixed-argument MODE is read from somewhere
the callee never wrote: the file is created with an arbitrary mode, and a
different one each run (0140 and 0200 both observed for this 0640 default).
When that mode omits owner read/write the next ordinary OPEN of the path fails
EACCES -- which is every graph in the image, since the type registry (#186) and
the system clock (#182) both create their files here.  GH #218.

ECL cannot use the varargs form: CFFI's ECL backend drops the variadic MODE
on Darwin/arm64 too (files created mode 000), so ECL compiles a direct C call
instead -- correct ABI by construction.  GH #306."
  (let ((fd #+ecl (ffi:c-inline ((%native-path path) flags mode)
                                (:cstring :int :int) :int
                                "open(#0,#1,#2)" :one-liner t)
            #-ecl (cffi:foreign-funcall-varargs
                   "open"
                   (:string (%native-path path) :int flags)
                   :unsigned-int mode
                   :int)))
    (when (minusp fd)
      (error "posix open failed for ~A (flags ~D)" path flags))
    fd))

;; ECL's C output has no implicit <errno.h>; without this CLINES, the bare
;; `errno` reference in %ERRNO below fails to compile ("errno undeclared"),
;; not merely misreports -- verified against ECL 26.5.5.
#+ecl
(ffi:clines "#include <errno.h>")

(defun %errno ()
  "The current errno, or NIL where this implementation cannot report one.
NIL is honest: a caller must not mistake an unknown failure for a held lock."
  #+sbcl (sb-alien:get-errno)
  ;; CCL returns it negated.
  #+ccl  (- (ccl::%get-errno))
  #+ecl  (ffi:c-inline () () :int "errno" :one-liner t)
  #-(or sbcl ecl ccl) nil)

(defun %posix-flock (fd operation)
  "flock(2).  Returns T when the lock was taken, NIL when OPERATION included
+LOCK-NB+ and the lock is held elsewhere.  Signals on any other failure: a
caller must not report 'another process holds this' for EBADF or ENOLCK."
  (let* ((r (cffi:foreign-funcall "flock" :int fd :int operation :int))
         (e (unless (zerop r) (%errno))))
    (cond ((zerop r) t)
          ((eql e +eagain+) nil)
          (t (error "posix flock failed for fd ~D (operation ~D, errno ~A)"
                    fd operation e)))))

(defun %posix-close (fd)
  (cffi:foreign-funcall "close" :int fd :int))

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline %posix-fsync-directory))
(defun %posix-fsync-directory (path)
  "fsync(2) on the directory at PATH: what was renamed or created in it is
on disk before what follows."
  (let ((fd (%posix-open (%native-path path) +o-rdonly+)))
    (unwind-protect
         (when (minusp (cffi:foreign-funcall "fsync" :int fd :int))
           (error "posix fsync failed: ~A (errno ~A)" path (%errno)))
      (%posix-close fd))))

(declaim (notinline %posix-fsync-file))
(defun %posix-fsync-file (path)
  "fsync(2) on the file at PATH: what was written to it is on disk before
what follows."
  (let ((fd (%posix-open (%native-path path) +o-rdonly+)))
    (unwind-protect
         (when (minusp (cffi:foreign-funcall "fsync" :int fd :int))
           (error "posix fsync failed: ~A (errno ~A)" path (%errno)))
      (%posix-close fd))))

(defun %posix-openable-file-p (path)
  "True when the file at PATH opens for reading and can be sought in:
not one this process may not read, nor a pipe, a socket or a name that
is gone.  Never blocks and never signals (GH #10118)."
  (let ((fd (cffi:foreign-funcall
             "open" :string (%native-path path)
             ;; O_RDONLY and O_NONBLOCK: a pipe opens at once.
             :int #+graph-db-posix-linux #o4000
                  #-graph-db-posix-linux #x0004
             :int)))
    (unless (minusp fd)
      (unwind-protect
           (not (minusp (cffi:foreign-funcall
                         "lseek" :int fd :long 0 :int 1 :long)))
        (%posix-close fd)))))

(defun %posix-lseek (fd offset whence)
  (let ((r (cffi:foreign-funcall "lseek" :int fd :long offset :int whence :long)))
    (when (minusp r)
      (error "posix lseek failed for fd ~D (offset ~D, whence ~D)" fd offset whence))
    r))

(defun %posix-write (fd ptr count)
  "write(2). FD is an open file descriptor, PTR is a foreign pointer, COUNT is size_t.
Returns the number of bytes written, or signals an error on failure."
  (let ((r (cffi:foreign-funcall "write"
                                 :int fd
                                 :pointer ptr
                                 :unsigned-long count
                                 :long)))
    (when (minusp r)
      (error "posix write failed for fd ~D (count ~D)" fd count))
    r))

(defun %posix-pwrite (fd ptr count offset)
  "pwrite(2): COUNT bytes from the foreign pointer PTR at OFFSET of FD,
whose file position is left alone.  Returns the bytes written, or
signals."
  (let ((r (cffi:foreign-funcall "pwrite"
                                 :int fd
                                 :pointer ptr
                                 :unsigned-long count
                                 :long offset
                                 :long)))
    (when (minusp r)
      (error "posix pwrite failed for fd ~D (count ~D, offset ~D)"
             fd count offset))
    r))

;; A commit writes its .txn file and its log entry through these (GH
;; #537, #556); tests swap them, so NOTINLINE as in mmap.lisp.
(declaim (notinline %posix-write %posix-write-octets
                   %posix-pwrite-octets %posix-ftruncate
                   %posix-fdatasync %posix-pread-octets))

(defun %posix-ftruncate (fd length)
  "ftruncate(2): make the file of FD LENGTH bytes long, or signal."
  (unless (zerop (cffi:foreign-funcall "ftruncate" :int fd :long length
                                       :int))
    (error "posix ftruncate failed for fd ~D (length ~D)" fd length)))

(defun %posix-fdatasync (fd)
  "Flush FD's data to disk or signal an error."
  (when (minusp
         #+graph-db-posix-linux
         (cffi:foreign-funcall "fdatasync" :int fd :int)
         #-graph-db-posix-linux
         (cffi:foreign-funcall "fcntl" :int fd :int 51 :int)) ; F_FULLFSYNC
    (error "posix fdatasync failed for fd ~D (errno ~A)" fd (%errno))))

(defun %posix-pread-octets (fd octets offset
                            &optional (count (length octets)))
  "Read at OFFSET of FD into OCTETS. Return COUNT or fewer bytes at EOF."
  (check-type octets (simple-array (unsigned-byte 8) (*)))
  (check-type count (integer 0 *))
  (when (> count (length octets))
    (error "Cannot read ~D bytes into ~D octets" count (length octets)))
  (let ((done 0))
    (cffi:with-pointer-to-vector-data (ptr octets)
      (loop while (< done count) do
        (let ((n (cffi:foreign-funcall "pread"
                                       :int fd
                                       :pointer (cffi:inc-pointer ptr done)
                                       :unsigned-long (- count done)
                                       :long (+ offset done)
                                       :long)))
          (when (minusp n)
            (error "posix pread failed for fd ~D (errno ~A)" fd (%errno)))
          (when (zerop n) (return))
          (incf done n))))
    done))

(defun %posix-write-octets (fd octets)
  "Write the whole of the simple octet vector OCTETS to FD at its file
position, in as many write(2) calls as it takes.  Returns its length."
  (let ((count (length octets))
        (done 0))
    (cffi:with-pointer-to-vector-data (ptr octets)
      (loop while (< done count)
            do (incf done (%posix-write fd (cffi:inc-pointer ptr done)
                                        (- count done)))))
    count))

(defun %posix-pwrite-octets (fd octets offset)
  "Write the simple octet vector OCTETS at OFFSET of FD with one
pwrite(2).  Returns its length; signals on a failure or a short write."
  (let ((count (length octets)))
    (cffi:with-pointer-to-vector-data (ptr octets)
      (let ((written (%posix-pwrite fd ptr count offset)))
        (unless (= written count)
          (error "posix pwrite to fd ~D wrote ~D of ~D bytes"
                 fd written count))))
    count))

(defun %posix-extend-file-backing (fd new-length)
  "Extends the file backed by FD to NEW-LENGTH bytes by seeking to (1- NEW-LENGTH) and writing a zero byte.
Signals an error if lseek or write fails (e.g. ENOSPC)."
  (%posix-lseek fd (1- new-length) +seek-set+)
  (cffi:with-foreign-string (null-buf (string (code-char 0)))
    (let ((written (%posix-write fd null-buf 1)))
      (unless (= written 1)
        (error "posix write failed to extend file fd ~D to ~D bytes (wrote ~D bytes)"
               fd new-length written)))))

(defun %mark-sparse (fd)
  "Let the file of FD have holes.  Returns T: every file here may.  On
Windows (win32.lisp) one must be asked."
  (declare (ignore fd))
  t)

(defun %create-sparse-file (path)
  "Make the file PATH, a pathname, empty, replacing what is there.  Returns
PATH.  Any file here can have holes; on Windows (win32.lisp) one is made to."
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (declare (ignorable out)))
  path)

(defun %posix-fchmod (fd mode)
  (cffi:foreign-funcall "fchmod" :int fd :unsigned-int mode :int))

;; ENOTSUP and EXDEV where clonefile(2) exists.
(defconstant +darwin-enotsup+ 45)
(defconstant +darwin-exdev+ 18)

;; Tests swap both with (SETF FDEFINITION).
(declaim (notinline %posix-clones-files-p %posix-clonefile))
(defun %posix-clones-files-p ()
  "True where the system has clonefile(2): macOS.  A volume there may
still refuse a clone."
  #+graph-db-posix-linux nil
  #-graph-db-posix-linux t)

(defun %posix-clonefile (source destination)
  "clonefile(2): make DESTINATION, which must not exist, a copy-on-write
clone of the file SOURCE, which shares its blocks until one of the two
is written.  => true; NIL where the system has no clones, or the volume
has none or is another one (APFS alone has them): the caller copies.
Signals for any other failure.  Native names, as %POSIX-RENAME's.  What
a process wrote through a mapping of SOURCE is flushed by its caller
first (SYNC-MAPPED-FILES-UNDER, GH #10128)."
  #+graph-db-posix-linux (declare (ignore source destination))
  #+graph-db-posix-linux nil
  #-graph-db-posix-linux
  (let ((r (cffi:foreign-funcall "clonefile"
                                 :string (%native-path source)
                                 :string (%native-path destination)
                                 :uint32 0
                                 :int)))
    (cond ((zerop r) t)
          ((member (%errno) (list +darwin-enotsup+ +darwin-exdev+)) nil)
          (t (error "posix clonefile failed (errno ~A): ~A -> ~A"
                    (%errno) source destination)))))

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline %posix-rename))
(defun %posix-rename (old new)
  "rename(2): atomic, overwrites an existing target.  Native names, as
%NATIVE-PATH reads them: see %RENAME-FILE and %RENAME-DIRECTORY."
  (let ((r (cffi:foreign-funcall "rename"
                                 :string (%native-path old)
                                 :string (%native-path new)
                                 :int)))
    (when (minusp r)
      (error "posix rename failed: ~A -> ~A" old new))
    r))

(defun %native-path (path)
  "PATH as the OS reads it: a string as it is, a pathname natively, so that
a * or [ in a name is a character, not a wildcard."
  (if (stringp path) path (uiop:native-namestring path)))

(defun %file-name-part (string)
  "STRING as part of a file's name: as it is.  Windows' differs
(win32.lisp)."
  string)

(defun %posix-readlink (path)
  "The target of the symbolic link at PATH, a string, or NIL when PATH is no
link.  A dangling link still has one."
  (cffi:with-foreign-pointer (buffer 4096)
    (let ((n (cffi:foreign-funcall "readlink"
                                   :string (%native-path path)
                                   :pointer buffer
                                   :unsigned-long 4096
                                   :long)))
      (when (plusp n)
        (cffi:foreign-string-to-lisp buffer :count n)))))

(defun %posix-realpath (path)
  "realpath(3): PATH with every link and . or .. resolved, a native string,
or NIL when it does not exist."
  (let ((resolved (cffi:foreign-funcall "realpath"
                                        :string (%native-path path)
                                        :pointer (cffi:null-pointer)
                                        :pointer)))
    (unless (cffi:null-pointer-p resolved)
      (unwind-protect (cffi:foreign-string-to-lisp resolved)
        (cffi:foreign-funcall "free" :pointer resolved :void)))))

(defun %posix-unlink (path)
  "unlink(2): removes the file or link at PATH itself, never what a link
points to."
  (when (minusp (cffi:foreign-funcall "unlink" :string (%native-path path)
                                      :int))
    (error "posix unlink failed: ~A (errno ~A)" path (%errno))))

;; Tests swap them with (SETF FDEFINITION).
(declaim (notinline %posix-reopen %delete-file))
(defun %posix-reopen (path flags)
  "%POSIX-OPEN of a file that may be there already.  On Windows
(win32.lisp) it waits up to a second for a program that holds the file."
  (%posix-open path flags))

(defun %delete-file (path &key (wait t))
  "Delete the file at PATH, a pathname or a namestring; signals when it
cannot, a missing file included.  WAIT is Windows' alone (win32.lisp)."
  (declare (ignore wait))
  (delete-file path))

(defun %posix-rmdir (path)
  "rmdir(2): removes the empty directory at PATH."
  (when (minusp (cffi:foreign-funcall "rmdir" :string (%native-path path)
                                      :int))
    (error "posix rmdir failed: ~A (errno ~A)" path (%errno))))

;; Where struct dirent keeps d_name: glibc and Bionic on 64 bits; 64-bit
;; Darwin; and x86-64 Darwin, whose unsuffixed readdir has 32-bit inodes.
(defconstant +dirent-name-offset+
  #+graph-db-posix-linux 19
  #+(and (not graph-db-posix-linux) x86-64) 8
  #+(and (not graph-db-posix-linux) (not x86-64)) 21)

(defun %posix-directory-p (path)
  "True when PATH is a directory, or a link to one."
  (let ((dir (cffi:foreign-funcall "opendir" :string (%native-path path)
                                   :pointer)))
    (unless (cffi:null-pointer-p dir)
      (cffi:foreign-funcall "closedir" :pointer dir :int)
      t)))

(defun %posix-directory-names (path)
  "Every name in the directory at PATH but . and .., read with readdir(3):
dangling links, link loops and dotfiles too, which CL:DIRECTORY and UIOP
leave out on some implementations."
  (let ((dir (cffi:foreign-funcall "opendir" :string (%native-path path)
                                   :pointer)))
    (when (cffi:null-pointer-p dir)
      (error "posix opendir failed: ~A (errno ~A)" path (%errno)))
    (unwind-protect
         (loop with names = '()
               for entry = (cffi:foreign-funcall "readdir" :pointer dir
                                                 :pointer)
               until (cffi:null-pointer-p entry)
               do (let ((name (cffi:foreign-string-to-lisp
                               (cffi:inc-pointer entry
                                                 +dirent-name-offset+))))
                    (unless (member name '("." "..") :test #'string=)
                      (push name names)))
               finally (return (nreverse names)))
      (cffi:foreign-funcall "closedir" :pointer dir :int))))

(defun %posix-mmap (addr length prot flags fd offset)
  "mmap(2).  ADDR is a foreign pointer (or null-pointer).  Returns the mapping
pointer, signals on MAP_FAILED."
  (let ((p (cffi:foreign-funcall "mmap"
                                 :pointer addr
                                 :unsigned-long length
                                 :int prot
                                 :int flags
                                 :int fd
                                 :long offset
                                 :pointer)))
    (when (= (cffi:pointer-address p) +map-failed-address+)
      (error "posix mmap failed (len=~D fd=~D prot=~D flags=~D)"
             length fd prot flags))
    p))

(defun %posix-munmap (addr length)
  (cffi:foreign-funcall "munmap" :pointer addr :unsigned-long length :int))

(defun %posix-msync (addr length flags)
  (cffi:foreign-funcall "msync" :pointer addr :unsigned-long length :int flags :int))

;;; The six operations mmap.lisp maps files with; win32-map.lisp has
;;; Windows' (GH #10003).  The first four signal on failure and leave what
;;; was mapped as it was.  NOTINLINE: tests swap them.
(declaim (notinline %map-reserve %map-file %map-grow %map-claim %map-flush
                    %map-release))

(defun %map-reserve (length)
  "Reserve LENGTH bytes of address space, without access or backing.
Returns the window's base."
  (%posix-mmap (cffi:null-pointer) length +prot-none+
               (logior +map-private+ +map-anonymous+ +map-noreserve+)
               -1 0))

(defun %map-file (base length fd)
  "Map the first LENGTH bytes of the file of FD at BASE, the head of a
reserved window.  Returns BASE."
  ;; MAP_FIXED replaces the window's pages there and keeps the address.
  (%posix-mmap base length
               (logior +prot-read+ +prot-write+)
               (logior +map-shared+ +map-fixed+)
               fd 0))

(defun %map-grow (base old-length new-length fd)
  "Map the file of FD, mapped at BASE for OLD-LENGTH bytes, for NEW-LENGTH.
Readers of the old bytes are not disturbed.  Returns BASE."
  (declare (ignore old-length))
  ;; Again from offset 0: MAP_FIXED's replacement is atomic, so no reader
  ;; sees an unmapped address (docs/mmap-remap-race-plan.md).
  (%map-file base new-length fd))

(defun %map-claim (address length)
  "Reserve LENGTH bytes at ADDRESS, page-aligned, for a window that ends
there.  Returns where the range landed.  Trap: that may be elsewhere, so
compare, and release it if so."
  ;; Never plain MAP_FIXED, which would silently replace whatever is there:
  ;; another graph's file, the Lisp heap, a shared library.  See
  ;; +MAP-FIXED-NOREPLACE+ for the platforms that only take a hint.
  (%posix-mmap (cffi:make-pointer address) length +prot-none+
               (logior +map-private+ +map-anonymous+ +map-noreserve+
                       +map-fixed-noreplace+)
               -1 0))

(defun %map-flush (base length fd)
  "Put what was written to the LENGTH bytes mapped at BASE from the file of
FD on disk.  Returns 0, or -1 on failure."
  (declare (ignore fd))
  (%posix-msync base length +ms-sync+))

(defun %map-release (base length)
  "Unmap the LENGTH bytes at BASE and give the range back.  Returns 0, or
-1 on failure."
  (%posix-munmap base length))

(defun %posix-page-size ()
  "getpagesize(3): the mapping granularity, in bytes.  Present on glibc, Bionic
and Darwin alike, unlike sysconf's _SC_PAGESIZE constant, whose VALUE differs
between Linux (30) and Darwin (29) and would therefore need yet another
platform conditional.  Not a constant: Darwin/arm64 is 16 KiB where
Linux/x86-64 is 4 KiB, and this file is compiled on one host per target."
  (cffi:foreign-funcall "getpagesize" :int))

;;; ---------------------------------------------------------------------------
;;; File size without stat(2).  Avoids mirroring the platform-specific struct
;;; stat layout (st_size offset differs across Darwin/glibc/Bionic): for an open
;;; fd, lseek to SEEK_END returns the size; for a path, CL file-length suffices.
;;; ---------------------------------------------------------------------------
(defun %posix-file-size-fd (fd)
  (%posix-lseek fd 0 +seek-end+))

;; SEEK_DATA/SEEK_HOLE are OS-specific AND swapped between the two
;; targets: Linux 3/4, Darwin 4/3 (GH #274).
(defconstant +seek-data+ #+graph-db-posix-linux 3 #-graph-db-posix-linux 4)
(defconstant +seek-hole+ #+graph-db-posix-linux 4 #-graph-db-posix-linux 3)

(defconstant +enxio+ 6)                 ; Linux and Darwin agree

(defun %posix-seek-data (fd pos)
  "lseek(FD, POS, SEEK_DATA): the next data offset at or after POS, :END
when there is none (ENXIO: at or past EOF, or inside a trailing hole),
NIL when the filesystem has no SEEK_DATA (#438)."
  (let* ((r (cffi:foreign-funcall "lseek" :int fd :long pos :int +seek-data+
                                  :long))
         (e (when (minusp r) (%errno))))
    (cond ((not (minusp r)) r)
          ((eql e +enxio+) :end)
          (t nil))))

(defun %posix-data-extents (path)
  "PATH's data runs: (values EXTENTS LENGTH SUPPORTED-P), EXTENTS a list
of (START . END) in file order.  SUPPORTED-P NIL means the filesystem
has no SEEK_DATA and EXTENTS is NIL; a caller then treats the whole
file as data (#434).  SEEK_DATA past the last run is ENXIO, the end of
the walk, not a failure (#438).  Signals when PATH cannot be opened."
  (let ((fd (%posix-open path 0)))      ; 0 = O_RDONLY on both targets
    (unwind-protect
         (let ((size (%posix-file-size-fd fd))
               (extents '())
               (pos 0))
           (loop
             (when (>= pos size)
               (return (values (nreverse extents) size t)))
             (let ((data (%posix-seek-data fd pos)))
               (cond ((null data) (return (values nil size nil)))
                     ((or (eq data :end) (>= data size))
                      (return (values (nreverse extents) size t))))
               (let ((hole (min size (%posix-lseek fd data +seek-hole+))))
                 (push (cons data hole) extents)
                 (setf pos hole)))))
      (%posix-close fd))))

(defun %posix-allocated-size (path)
  "Bytes PATH actually occupies -- the sum of its data extents -- or NIL
where the filesystem does not support the probe (caller falls back to
the apparent size).  Sparse mmap stores report GiB of apparent size
for MiB of data (GH #274)."
  (handler-case
      (multiple-value-bind (extents length supported)
          (%posix-data-extents path)
        (declare (ignore length))
        (when supported
          (loop for (start . end) in extents sum (- end start))))
    (error () nil)))

(defun %file-size (path)
  (with-open-file (s path :element-type '(unsigned-byte 8) :if-does-not-exist :error)
    (file-length s)))

;;; ---------------------------------------------------------------------------
;;; gettimeofday(2) -> (values seconds microseconds).  struct timeval is
;;; {time_t tv_sec; suseconds_t tv_usec}; tv_sec is 64-bit on both targets, but
;;; tv_usec is 32-bit on Darwin and 64-bit (long) on LP64 Linux/Bionic.
;;; ---------------------------------------------------------------------------
(defun %posix-gettimeofday ()
  (cffi:with-foreign-object (tv :uint8 16)
    (cffi:foreign-funcall "gettimeofday" :pointer tv :pointer (cffi:null-pointer) :int)
    (values (cffi:mem-ref tv :int64 0)
            #-graph-db-posix-linux (cffi:mem-ref tv :int32 8)  ; Darwin suseconds_t = 32-bit
            #+graph-db-posix-linux (cffi:mem-ref tv :int64 8)))) ; LP64 Linux = 64-bit

;;; ---------------------------------------------------------------------------
;;; Random octets.  Nothing is kept between calls: a saved image carries
;;; a random state, and draws the same from it at each start (GH #10028).
;;; ---------------------------------------------------------------------------
(declaim (notinline %system-random-bytes))   ; the tests swap it

(defun %system-random-bytes (count)
  "COUNT random octets from the system, in a fresh vector.  Safe from any
thread."
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (cffi:with-pointer-to-vector-data (pointer octets)
      ;; getentropy(3) gives 256 at most in one call
      (loop for done from 0 below count by 256
            for size = (min 256 (- count done))
            unless (zerop (cffi:foreign-funcall
                           "getentropy" :pointer (cffi:inc-pointer pointer done)
                                        :unsigned-long size :int))
              do (error "the system gave no ~D random octets" size)))
    octets))

;;; ---------------------------------------------------------------------------
;;; The boot identity (GH #521, the count journal's design C7).
;;; ---------------------------------------------------------------------------

(defun %boot-session-uuid ()
  "macOS's kern.bootsessionuuid, or NIL: elsewhere, or when the call
fails."
  #+darwin
  (cffi:with-foreign-objects ((buffer :char 128)
                              (length :unsigned-long))
    (setf (cffi:mem-ref length :unsigned-long) 128)
    (when (zerop (cffi:foreign-funcall
                  "sysctlbyname"
                  :string "kern.bootsessionuuid"
                  :pointer buffer :pointer length
                  :pointer (cffi:null-pointer) :unsigned-long 0
                  :int))
      (cffi:foreign-string-to-lisp buffer)))
  #-darwin
  nil)

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline %disk-room))
(defun %disk-room (path)
  "The octets free on the disk of the directory PATH, or NIL: not known
here.  win32.lisp asks.  Every commit calls it (CHECK-DISK-ROOM): what
asks the system here is %VOLUME-ROOM."
  (declare (ignore path))
  nil)

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline %volume-room))
(defun %volume-room (path)
  "The octets this user may still write to the volume of PATH, or NIL
where the system does not say: statvfs(3)'s f_frsize times f_bavail.
A checkpoint asks before it copies a store (checkpoint.lisp, GH
#10119).  The places in struct statvfs are those of 64-bit Linux and
of macOS; another system answers NIL."
  (declare (ignorable path))
  #+(or linux darwin)
  (cffi:with-foreign-object (buffer :uint8 512)
    (when (zerop (cffi:foreign-funcall "statvfs"
                                       :string (%native-path path)
                                       :pointer buffer :int))
      (* (cffi:mem-ref buffer :uint64 8)
         #+linux (cffi:mem-ref buffer :uint64 32)
         #+darwin (cffi:mem-ref buffer :uint32 24))))
  #-(or linux darwin)
  nil)

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline boot-identity))
(defun boot-identity ()
  "A string naming this boot of the machine, or NIL when none can be
read: Linux's boot_id file, else macOS's boot session.  Never signals;
a caller treats NIL as matching nothing."
  (let ((id (or (ignore-errors
                 (with-open-file (in "/proc/sys/kernel/random/boot_id"
                                     :if-does-not-exist nil)
                   (and in (read-line in nil nil))))
                (ignore-errors (%boot-session-uuid)))))
    (and (stringp id) (plusp (length id)) id)))
