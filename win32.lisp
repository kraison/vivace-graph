(in-package :graph-db)

;;;; The operating system on Windows: posix.lisp's functions over the
;;;; Windows API.  graph-db.asd loads this file in that one's place (GH
;;;; #10003).  What Windows needs is in docs/windows.md, and the design in
;;;; docs/superpowers/specs/2026-12-23-windows-port-design.md.
;;;;
;;;; A descriptor is an open file handle's value, an integer, and -1 is
;;;; none, as on POSIX.  C's long is 32 bits wide here: sizes and offsets
;;;; are :INT64 or :UINT64.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (cffi:load-foreign-library "kernel32.dll")
  (cffi:load-foreign-library "advapi32.dll")  ; the registry
  (cffi:load-foreign-library "bcrypt.dll")    ; random bytes
  (cffi:load-foreign-library "ws2_32.dll"))   ; sockets

;;; ---------------------------------------------------------------------------
;;; Constants.  The first group is this engine's own, passed only to the
;;; functions below; the values are Linux's.
;;; ---------------------------------------------------------------------------

(defconstant +o-rdonly+ 0)
(defconstant +o-wronly+ 1)
(defconstant +o-rdwr+   2)
(defconstant +o-creat+  #o100)
(defconstant +o-trunc+  #o1000)

(defconstant +seek-set+ 0)              ; FILE_BEGIN, FILE_END
(defconstant +seek-end+ 2)

(defconstant +lock-ex+ 2)
(defconstant +lock-nb+ 4)

(defconstant +generic-read+  #x80000000)
(defconstant +generic-write+ #x40000000)
(defconstant +delete-access+ #x00110000) ; DELETE and SYNCHRONIZE

(defconstant +share-all+ 7)             ; read, write, delete

(defconstant +create-always+     2)
(defconstant +open-existing+     3)
(defconstant +open-always+       4)
(defconstant +truncate-existing+ 5)

(defconstant +attribute-normal+   #x00000080)
(defconstant +open-reparse-point+ #x00200000) ; a link itself
(defconstant +backup-semantics+   #x02000000) ; lets a directory open

(defconstant +fsctl-set-sparse+             #x000900C4)
(defconstant +fsctl-get-reparse-point+      #x000900A8)
(defconstant +fsctl-query-allocated-ranges+ #x000940CF)

(defconstant +attribute-directory+     #x010)
(defconstant +attribute-reparse-point+ #x400)
(defconstant +invalid-attributes+ #xFFFFFFFF)

(defconstant +reparse-tag-symlink+  #xA000000C)
(defconstant +reparse-tag-junction+ #xA0000003)

(defconstant +file-end-of-file-info+  6)
(defconstant +file-rename-info-ex+   22)

(defconstant +error-access-denied+      5)
(defconstant +error-no-more-files+     18)
(defconstant +error-sharing-violation+ 32)
(defconstant +error-lock-violation+    33)
(defconstant +error-handle-eof+        38)
(defconstant +error-more-data+        234)
(defconstant +error-user-mapped-file+ 1224)
(defconstant +error-log-file-full+   1502) ; NTFS's own journal

;;; ---------------------------------------------------------------------------
;;; Errors
;;; ---------------------------------------------------------------------------

(define-condition win32-error (error)
  ((call :initarg :call :reader win32-error-call)
   (path :initarg :path :initform nil :reader win32-error-path)
   (code :initarg :code :reader win32-error-code))
  (:report (lambda (c stream)
             (format stream "~A failed~@[ for ~A~]: Windows error ~D"
                     (win32-error-call c) (win32-error-path c)
                     (win32-error-code c))))
  (:documentation "A Windows call failed.  CALL is its name, PATH the file
or files it was for, or NIL, and CODE what GetLastError answered."))

(defmacro %win32 (name &rest arguments)
  "Call the Windows function NAME, with FOREIGN-FUNCALL's ARGUMENTS.
Returns its result and the last error, read before anything else can
change it: freeing a foreign string is enough to."
  `(values (cffi:foreign-funcall ,name ,@arguments)
           (cffi:foreign-funcall "GetLastError" :uint32)))

(defmacro %win32-checked ((name &key path (failure 0)) &rest arguments)
  "%WIN32's result; signals a WIN32-ERROR when that is FAILURE.  PATH is
evaluated only then."
  (let ((result (gensym "RESULT")) (code (gensym "CODE")))
    `(multiple-value-bind (,result ,code) (%win32 ,name ,@arguments)
       (when (eql ,result ,failure)
         (error 'win32-error :call ,name :path ,path :code ,code))
       ,result)))

(defun %call-retrying (function
                       &key (codes (list +error-sharing-violation+))
                         (seconds 1))
  "Call FUNCTION.  While it signals one of the Windows errors CODES, call it
again, every 50 ms for up to SECONDS: another program, such as a virus
scanner, may hold a new file for a moment (spec 4.3).  Any other error goes
on."
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (loop
      (handler-case (return (funcall function))
        (win32-error (e)
          (unless (and (member (win32-error-code e) codes)
                       (< (get-internal-real-time) deadline))
            (error e))
          (sleep 0.05))))))

;;; ---------------------------------------------------------------------------
;;; Names
;;; ---------------------------------------------------------------------------

(defun %file-name (path)
  "PATH, a pathname or a Lisp namestring, as Windows reads it.  A string
that would parse as a wild pathname is a plain name already."
  (let ((pathname (if (stringp path)
                      (ignore-errors (pathname path))
                      path)))
    (if (and (stringp path)
             (or (null pathname) (wild-pathname-p pathname)))
        path
        (uiop:native-namestring pathname))))

(defmacro %with-wide-string ((var string) &body body)
  "Bind VAR, or (VAR SIZE), to STRING as Windows takes it, and SIZE to its
octets with the closing null."
  `(cffi:with-foreign-string (,var ,string :encoding :utf-16le)
     ,@body))

(defun %wide-string (pointer &optional octets)
  "The Lisp string of OCTETS octets at POINTER, or up to a null."
  (cffi:foreign-string-to-lisp
   pointer :encoding :utf-16le
           :count (or octets
                      (loop for i from 0 by 2
                            until (zerop (cffi:mem-ref pointer :uint16 i))
                            finally (return i)))))

(defun %plain-path (path)
  "PATH, a full name from Windows, as this engine writes one: forward
slashes, and without the prefix that turns name parsing off."
  (let ((path (substitute #\/ #\\ path)))
    (cond ((uiop:string-prefix-p "//?/UNC/" path)
           (concatenate 'string "//" (subseq path 8)))
          ((and (or (uiop:string-prefix-p "//?/" path)
                    (uiop:string-prefix-p "/??/" path))
                (< 5 (length path))
                (char= #\: (char path 5)))
           (subseq path 4))
          (t path))))

(defun %native-path (path)
  "PATH as Windows reads it, with forward slashes: a string as it is, a
pathname natively, so that a [ in a name is a character, not a wildcard."
  (if (stringp path)
      (substitute #\/ #\\ path)
      ;; SBCL gives a long one the prefix of %EXTENDED-NAME.
      (%plain-path (uiop:native-namestring path))))

(defun %file-name-part (string)
  "STRING as part of a file's name: each character that Windows refuses
there, or that SBCL reads as a wildcard or an escape, and % itself, as % and
two hex digits.  Two strings never give one name."
  (with-output-to-string (out)
    (loop for char across string
          do (if (or (find char "<>|:*?\"\\/[]^%")
                     (< (char-code char) 32))
                 (format out "%~2,'0X" (char-code char))
                 (write-char char out)))))

(defun %extended-name (name)
  "The native name NAME for a call of Windows', which takes one of 260
characters or more only with a prefix that turns parsing off."
  (if (<= (length name) 120)            ; at most 240 of Windows' units
      name
      (let ((full (cffi:with-foreign-object (buffer :uint16 32768)
                    (%with-wide-string (wide name)
                      (%win32-checked ("GetFullPathNameW" :path name)
                                      :pointer wide :uint32 32768
                                      :pointer buffer
                                      :pointer (cffi:null-pointer) :uint32))
                    (%wide-string buffer))))
        (cond ((uiop:string-prefix-p "\\\\?\\" full) full)
              ((uiop:string-prefix-p "\\\\" full) ; //server/share
               (concatenate 'string "\\\\?\\UNC\\" (subseq full 2)))
              (t (concatenate 'string "\\\\?\\" full))))))

(defmacro %with-wide-name ((var name) &body body)
  "%WITH-WIDE-STRING of the name of a file or directory, however long."
  `(%with-wide-string (,var (%extended-name ,name))
     ,@body))

;;; ---------------------------------------------------------------------------
;;; Files
;;; ---------------------------------------------------------------------------

(defun %create-file (name access disposition flags)
  "CreateFileW on the native NAME, shared with everyone.  Returns the
handle's value, or signals.  A handle that asks for delete access keeps
every Lisp stream out of the file: only a rename or delete may."
  (%with-wide-name (wide name)
    (%win32-checked ("CreateFileW" :path name :failure -1)
                    :pointer wide
                    :uint32 access
                    :uint32 +share-all+
                    :pointer (cffi:null-pointer)
                    :uint32 disposition
                    :uint32 flags
                    :pointer (cffi:null-pointer)
                    :int64)))

(defun %posix-open (path flags &optional mode)
  "Open the file PATH, a pathname or a Lisp namestring, as open(2) does
with FLAGS.  Returns a descriptor, or signals.  MODE is ignored: a file
here has the permissions of its folder."
  (declare (ignore mode))
  (%create-file (%file-name path)
                (ecase (logand flags 3)
                  (#.+o-rdonly+ +generic-read+)
                  (#.+o-wronly+ +generic-write+)
                  (#.+o-rdwr+ (logior +generic-read+ +generic-write+)))
                (if (logtest flags +o-creat+)
                    (if (logtest flags +o-trunc+) +create-always+ +open-always+)
                    (if (logtest flags +o-trunc+)
                        +truncate-existing+
                        +open-existing+))
                +attribute-normal+))

(defun %posix-close (fd)
  "Returns 0, or -1 when FD is no open handle."
  (if (zerop (cffi:foreign-funcall "CloseHandle" :int64 fd :int)) -1 0))

(defmacro %with-overlapped ((var offset) &body body)
  "Bind VAR to an OVERLAPPED that names the file offset OFFSET."
  `(cffi:with-foreign-object (,var :uint64 4)
     (dotimes (i 4)
       (setf (cffi:mem-aref ,var :uint64 i) 0))
     (setf (cffi:mem-aref ,var :uint64 2) ,offset)
     ,@body))

(defun %posix-flock (fd operation)
  "Lock the file of FD, exclusively whatever OPERATION asks.  Returns T, or
NIL when OPERATION included +LOCK-NB+ and the lock is held elsewhere.
Signals on any other failure.  Closing FD, or the death of the process,
releases it.  Taking it twice through one FD is refused, unlike flock(2)."
  ;; A lock keeps others from reading the bytes it covers, and a registry
  ;; reads the file it has locked: so one byte, far past any data.
  (%with-overlapped (overlapped (ash 1 62))
    (multiple-value-bind (taken code)
        (%win32 "LockFileEx"
                :int64 fd
                ;; exclusive; and fail at once
                :uint32 (if (logtest operation +lock-nb+) 3 2)
                :uint32 0
                :uint32 1 :uint32 0
                :pointer overlapped
                :int)
      (cond ((not (zerop taken)) t)
            ((= code +error-lock-violation+) nil)
            (t (error 'win32-error :call "LockFileEx" :code code))))))

(defun %posix-lseek (fd offset whence)
  (cffi:with-foreign-object (position :int64)
    (%win32-checked ("SetFilePointerEx")
                    :int64 fd :int64 offset :pointer position
                    :uint32 whence :int)
    (cffi:mem-ref position :int64)))

(defun %write-file (fd ptr count overlapped)
  "WriteFile, of at most 1 GiB, as its count is 32 bits wide."
  (cffi:with-foreign-object (written :uint32)
    (%win32-checked ("WriteFile")
                    :int64 fd :pointer ptr :uint32 (min count (ash 1 30))
                    :pointer written :pointer overlapped :int)
    (cffi:mem-ref written :uint32)))

(defun %posix-write (fd ptr count)
  "Write COUNT bytes from the foreign pointer PTR to FD at its position.
Returns the number written, which may be fewer, or signals."
  (%write-file fd ptr count (cffi:null-pointer)))

(defun %posix-pwrite (fd ptr count offset)
  "COUNT bytes from the foreign pointer PTR at OFFSET of FD, whose file
position is left alone.  Returns the bytes written, or signals.  The
position moves meanwhile: two threads may not share FD."
  (let ((position (%posix-lseek fd 0 1))) ; FILE_CURRENT
    (unwind-protect
         (%with-overlapped (overlapped offset)
           (%write-file fd ptr count overlapped))
      (%posix-lseek fd position +seek-set+))))

(defun %read-file (fd ptr count offset)
  "ReadFile at OFFSET, of at most 1 GiB.  Returns the bytes read, 0 at the
end of the file, or signals."
  (%with-overlapped (overlapped offset)
    (cffi:with-foreign-object (read :uint32)
      (multiple-value-bind (done code)
          (%win32 "ReadFile"
                  :int64 fd :pointer ptr :uint32 (min count (ash 1 30))
                  :pointer read :pointer overlapped :int)
        (cond ((not (zerop done)) (cffi:mem-ref read :uint32))
              ((= code +error-handle-eof+) 0)
              (t (error 'win32-error :call "ReadFile" :code code)))))))

;; NOTINLINE for the same reasons as in posix.lisp: tests swap them.
(declaim (notinline %posix-open %posix-fsync-directory
                    %posix-write %posix-write-octets
                    %posix-pwrite-octets %posix-ftruncate %posix-rename
                    %posix-fdatasync %posix-pread-octets))

(defun %posix-fdatasync (fd)
  "Flush FD's data to disk or signal an error.  FD must be open for
writing."
  ;; Not tried again, whatever the error: the commit log takes a flush
  ;; that failed for data that may be gone (its spec, section 5).
  (%win32-checked ("FlushFileBuffers") :int64 fd :int))

(defun %posix-pread-octets (fd octets offset
                            &optional (count (length octets)))
  "Read at OFFSET of FD into OCTETS. Return COUNT or fewer bytes at EOF.
The file position moves meanwhile: two threads may not share FD."
  (check-type octets (simple-array (unsigned-byte 8) (*)))
  (check-type count (integer 0 *))
  (when (> count (length octets))
    (error "Cannot read ~D bytes into ~D octets" count (length octets)))
  (let ((done 0)
        (position (%posix-lseek fd 0 1))) ; FILE_CURRENT
    (unwind-protect
         (cffi:with-pointer-to-vector-data (ptr octets)
           (loop while (< done count)
                 do (let ((n (%read-file fd (cffi:inc-pointer ptr done)
                                         (- count done) (+ offset done))))
                      (when (zerop n) (return))
                      (incf done n))))
      (%posix-lseek fd position +seek-set+))
    done))

(defun %posix-ftruncate (fd length)
  "Make the file of FD LENGTH bytes long, or signal.  Its position stays."
  (cffi:with-foreign-object (end :int64)
    (setf (cffi:mem-ref end :int64) length)
    ;; Refused while another program has the file mapped.
    (%call-retrying
     (lambda ()
       (%win32-checked ("SetFileInformationByHandle")
                       :int64 fd :int +file-end-of-file-info+
                       :pointer end :uint32 8 :int))
     :codes (list +error-user-mapped-file+))))

(defun %posix-write-octets (fd octets)
  "Write the whole of the simple octet vector OCTETS to FD at its file
position, in as many writes as it takes.  Returns its length."
  (let ((count (length octets))
        (done 0))
    (cffi:with-pointer-to-vector-data (ptr octets)
      (loop while (< done count)
            do (incf done (%posix-write fd (cffi:inc-pointer ptr done)
                                        (- count done)))))
    count))

(defun %posix-pwrite-octets (fd octets offset)
  "Write the simple octet vector OCTETS at OFFSET of FD in one write.
Returns its length; signals on a failure or a short write."
  (let ((count (length octets)))
    (cffi:with-pointer-to-vector-data (ptr octets)
      (let ((written (%posix-pwrite fd ptr count offset)))
        (unless (= written count)
          (error "write to fd ~D wrote ~D of ~D bytes" fd written count))))
    count))

(defun %posix-extend-file-backing (fd new-length)
  "Extend the file of FD to NEW-LENGTH bytes by writing a zero as its last.
A longer file keeps its length.  Mark the file sparse first, or Windows
writes out all that lies between.  Trap: that zero may stay a hole, so
success does not say the disk has room."
  (%posix-lseek fd (1- new-length) +seek-set+)
  (cffi:with-foreign-object (zero :uint8)
    (setf (cffi:mem-ref zero :uint8) 0)
    (unless (= 1 (%posix-write fd zero 1))
      (error "could not extend file fd ~D to ~D bytes" fd new-length))))

(defun %mark-sparse (fd)
  "Let the file of FD have holes, which take no room on the disk.  Returns
T; signals where the volume has no sparse files."
  (cffi:with-foreign-object (returned :uint32)
    (%win32-checked ("DeviceIoControl")
                    :int64 fd :uint32 +fsctl-set-sparse+
                    :pointer (cffi:null-pointer) :uint32 0
                    :pointer (cffi:null-pointer) :uint32 0
                    :pointer returned :pointer (cffi:null-pointer) :int)
    t))

(defun %create-sparse-file (path)
  "Make the file PATH, a pathname, empty and able to have holes, replacing
what is there.  Returns PATH.  Trap: open it with :IF-EXISTS :OVERWRITE;
:SUPERSEDE makes another file, which can have none."
  (let ((fd (%posix-open path (logior +o-rdwr+ +o-creat+ +o-trunc+))))
    (unwind-protect
         (handler-case (%mark-sparse fd)
           (error (e)
             (error "~A: its disk has no sparse files, and a copy of a store ~
there would take its whole length: ~A" (%native-path path) e)))
      (%posix-close fd)))
  path)

(defun %posix-fchmod (fd mode)
  "Nothing: a file here has the permissions of its folder."
  (declare (ignore fd mode))
  0)

(defun %rename-handle (handle old new)
  "Rename the open file of HANDLE, named OLD, to NEW, native names,
replacing what is there even while it is open or mapped."
  ;; FILE_RENAME_INFO: the flags at 0 (replace, POSIX semantics), a null
  ;; directory at 8, the name's length in bytes at 16, the name at 20.
  (%with-wide-name ((wide octets) new)
    (cffi:with-foreign-object (info :uint8 (+ 20 octets))
      (dotimes (i 20)
        (setf (cffi:mem-aref info :uint8 i) 0))
      (setf (cffi:mem-ref info :uint32 0) 3
            (cffi:mem-ref info :uint32 16) (- octets 2))
      (dotimes (i octets)
        (setf (cffi:mem-aref info :uint8 (+ 20 i))
              (cffi:mem-aref wide :uint8 i)))
      (%win32-checked ("SetFileInformationByHandle"
                       :path (format nil "~A -> ~A" old new))
                      :int64 handle :int +file-rename-info-ex+
                      :pointer info :uint32 (+ 20 octets) :int))))

;; Tests swap both with (SETF FDEFINITION).
(declaim (notinline %posix-clones-files-p %posix-clonefile))
(defun %posix-clones-files-p ()
  "False: Windows has no clonefile (posix.lisp's twin, GH #10128)."
  nil)

(defun %posix-clonefile (source destination)
  "NIL: the caller copies (posix.lisp's twin, GH #10128)."
  (declare (ignore source destination))
  nil)

(defun %posix-rename (old new)
  "Rename OLD to NEW, native names as %NATIVE-PATH reads them, replacing
NEW: atomic,
and what has the old NEW open or mapped keeps it.  Returns 0.  Waits up to
a second for a program that holds either, then signals; for one that holds
anything in a directory OLD, up to *FOLDER-WAIT*."
  (let ((old (%native-path old))
        (new (%native-path new)))
    (flet ((rename ()
             (let ((handle (%create-file old +delete-access+ +open-existing+
                                         (logior +backup-semantics+
                                                 +open-reparse-point+))))
               (unwind-protect (%rename-handle handle old new)
                 (%posix-close handle)))
             0))
      (if (= +attribute-directory+      ; and no link
             (logand (or (%file-attributes old) 0)
                     (logior +attribute-directory+
                             +attribute-reparse-point+)))
          ;; Windows refuses with 5 while a file in it is open.
          (%call-retrying #'rename
                          :codes (list +error-sharing-violation+
                                       +error-access-denied+)
                          :seconds *folder-wait*)
          (%call-retrying #'rename)))))

(defun %posix-page-size ()
  "The step, in bytes, in which address space is reserved.  Memory pages
are smaller, 4096."
  65536)

(defun %posix-file-size-fd (fd)
  "The length of the file of FD, whose position is left alone."
  (cffi:with-foreign-object (size :int64)
    (%win32-checked ("GetFileSizeEx") :int64 fd :pointer size :int)
    (cffi:mem-ref size :int64)))

(defun %file-size (path)
  (with-open-file (s path :element-type '(unsigned-byte 8)
                          :if-does-not-exist :error)
    (file-length s)))

;;; ---------------------------------------------------------------------------
;;; Directories and links.  Paths here are native: strings go as they are.
;;; ---------------------------------------------------------------------------

(defun %open-existing (name access &rest flags)
  "A handle on the existing file or directory NAME."
  (%create-file name access +open-existing+
                (apply #'logior +backup-semantics+ flags)))

(defun %flush-path (path)
  (let* ((name (%native-path path))
         (fd (%call-retrying
              (lambda () (%open-existing name +generic-write+)))))
    (unwind-protect
         (%win32-checked ("FlushFileBuffers" :path name) :int64 fd :int)
      (%posix-close fd))))

(defun %posix-openable-file-p (path)
  "True when the file at PATH opens as %FLUSH-PATH opens it.  Never
signals.  Not run on a Windows host yet (GH #10118)."
  (handler-case
      (let ((fd (%open-existing (%native-path path) +generic-write+)))
        (%posix-close fd)
        t)
    (error () nil)))

(declaim (notinline %posix-fsync-file))
(defun %posix-fsync-file (path)
  "What was written to the file at PATH is on disk before what follows."
  (%flush-path path))

(declaim (notinline %posix-fsync-directory))
(defun %posix-fsync-directory (path)
  "What was renamed or created in the directory at PATH is on disk before
what follows."
  (%flush-path path))

(defun %file-attributes (name)
  "The attribute bits of what is at NAME, a link itself; NIL for nothing."
  (let ((attributes (%with-wide-name (wide name)
                      (cffi:foreign-funcall "GetFileAttributesW"
                                            :pointer wide :uint32))))
    (unless (= attributes +invalid-attributes+)
      attributes)))

(defun %reparse-target (buffer)
  "The target in the REPARSE_DATA_BUFFER at BUFFER, or NIL when it is no
link's: a cloud file has such data too."
  (let ((names (let ((tag (cffi:mem-ref buffer :uint32 0)))
                 (cond ((= tag +reparse-tag-symlink+) 20)
                       ((= tag +reparse-tag-junction+) 16)))))
    (when names
      ;; Two names, by offset and length: the one to show, which some
      ;; tools leave empty, and the one the kernel follows.
      (flet ((name (at)
               (%wide-string (cffi:inc-pointer
                              buffer (+ names (cffi:mem-ref buffer :uint16
                                                            at)))
                             (cffi:mem-ref buffer :uint16 (+ at 2)))))
        (let ((shown (name 12)))
          (%plain-path (if (string= shown "") (name 8) shown)))))))

(defun %posix-readlink (path)
  "The target of the symbolic link or junction at PATH, a string, or NIL
when PATH is no link.  A dangling link still has one."
  (let* ((name (%native-path path))
         (attributes (%file-attributes name)))
    (when (and attributes (logtest attributes +attribute-reparse-point+))
      (let ((fd (%open-existing name 0 +open-reparse-point+)))
        (unwind-protect
             (cffi:with-foreign-objects ((buffer :uint8 16384)
                                         (returned :uint32))
               (%win32-checked ("DeviceIoControl" :path name)
                               :int64 fd :uint32 +fsctl-get-reparse-point+
                               :pointer (cffi:null-pointer) :uint32 0
                               :pointer buffer :uint32 16384
                               :pointer returned
                               :pointer (cffi:null-pointer) :int)
               (%reparse-target buffer))
          (%posix-close fd))))))

(defun %posix-realpath (path)
  "PATH with every link and . or .. resolved, a native string, or NIL when
it does not exist."
  (let ((fd (handler-case (%open-existing (%native-path path) 0)
              (win32-error () nil))))
    (when fd
      (unwind-protect
           (cffi:with-foreign-object (buffer :uint16 32768)
             (%win32-checked ("GetFinalPathNameByHandleW" :path path)
                             :int64 fd :pointer buffer :uint32 32768
                             :uint32 0 :uint32)
             (%plain-path (%wide-string buffer)))
        (%posix-close fd)))))

(defun %posix-unlink (path &key (wait t))
  "Remove the file or link at PATH itself, never what a link points to.
Waits up to a second for a program that holds it, if WAIT, then signals."
  (let* ((name (%native-path path))
         (attributes (or (%file-attributes name) 0)))
    (%with-wide-name (wide name)
      (flet ((remove-it ()
               ;; A link to a directory is removed as one.  DeleteFileW
               ;; refuses it, and a real directory too.
               (if (and (logtest attributes +attribute-directory+)
                        (logtest attributes +attribute-reparse-point+))
                   (%win32-checked ("RemoveDirectoryW" :path name)
                                   :pointer wide :int)
                   (%win32-checked ("DeleteFileW" :path name)
                                   :pointer wide :int))))
        (if wait (%call-retrying #'remove-it) (remove-it))))))

;; Tests swap them with (SETF FDEFINITION).
(declaim (notinline %posix-reopen %delete-file))
(defun %posix-reopen (path flags)
  "%POSIX-OPEN of a file that may be there already.  Waits up to a second
for a program that holds it, then signals."
  (%call-retrying (lambda () (%posix-open path flags))))

(defun %delete-file (path &key (wait t))
  "Delete the file at PATH, a pathname or a Lisp namestring; signals when
it cannot, a missing file included.  Unless WAIT is NIL it waits up to a
second for a program that holds the file."
  (%posix-unlink (%file-name path) :wait wait)
  t)

(defun %posix-rmdir (path)
  "Remove the empty directory at PATH.  Waits as %POSIX-UNLINK does."
  (let ((name (%native-path path)))
    (%with-wide-name (wide name)
      (%call-retrying
       (lambda ()
         (%win32-checked ("RemoveDirectoryW" :path name)
                         :pointer wide :int))))))

(defun %posix-directory-p (path)
  "True when PATH is a directory, or a link to one."
  (let ((real (%posix-realpath path)))
    (and real
         (logtest (or (%file-attributes real) 0) +attribute-directory+))))

(defun %posix-directory-names (path)
  "Every name in the directory at PATH but . and ..: dangling links and
dotfiles too."
  (let ((name (%native-path path))
        (names '()))
    ;; WIN32_FIND_DATAW: 592 octets, the name at 44.
    (cffi:with-foreign-object (data :uint8 592)
      (let ((search (%with-wide-name
                        (wide (concatenate 'string
                                           (string-right-trim "/" name)
                                           "/*"))
                      (%win32-checked ("FindFirstFileW" :path name
                                                        :failure -1)
                                      :pointer wide :pointer data
                                      :int64))))
        (unwind-protect
             (loop
               (let ((entry (%wide-string (cffi:inc-pointer data 44))))
                 (unless (member entry '("." "..") :test #'string=)
                   (push entry names)))
               (multiple-value-bind (more code)
                   (%win32 "FindNextFileW" :int64 search :pointer data :int)
                 (when (zerop more)
                   (if (= code +error-no-more-files+)
                       (return (nreverse names))
                       (error 'win32-error :call "FindNextFileW"
                                           :path name :code code)))))
          (cffi:foreign-funcall "FindClose" :int64 search :int))))))

;;; ---------------------------------------------------------------------------
;;; Holes
;;; ---------------------------------------------------------------------------

(defun %data-runs-from (fd start end)
  "The data runs of FD's file between START and END, as many as one call
gives, and whether there are more.  :UNSUPPORTED on a volume without
sparse files."
  (let* ((room 256)                     ; runs, of an offset and a length
         (size (* 16 room)))
    (cffi:with-foreign-objects ((query :int64 2)
                                (runs :int64 (* 2 room))
                                (returned :uint32))
      (setf (cffi:mem-aref query :int64 0) start
            (cffi:mem-aref query :int64 1) (- end start))
      (multiple-value-bind (all code)
          (%win32 "DeviceIoControl"
                  :int64 fd :uint32 +fsctl-query-allocated-ranges+
                  :pointer query :uint32 16
                  :pointer runs :uint32 size
                  :pointer returned :pointer (cffi:null-pointer) :int)
        (let ((more (and (zerop all) (= code +error-more-data+))))
          (if (and (zerop all) (not more))
              :unsupported
              (values
               (loop for i below (floor (cffi:mem-ref returned :uint32) 16)
                     for from = (cffi:mem-aref runs :int64 (* 2 i))
                     collect (cons from
                                   (min end
                                        (+ from (cffi:mem-aref
                                                 runs :int64
                                                 (1+ (* 2 i)))))))
               more)))))))

(defun %posix-data-extents (path)
  "PATH's data runs: (values EXTENTS LENGTH SUPPORTED-P), EXTENTS a list of
\(START . END) in file order.  SUPPORTED-P NIL means a volume without
sparse files, and EXTENTS is NIL.  Signals when PATH cannot be opened."
  (let ((fd (%posix-open path +o-rdonly+)))
    (unwind-protect
         (let ((size (%posix-file-size-fd fd))
               (extents '())
               (at 0))
           (loop
             (when (>= at size)
               (return (values extents size t)))
             (multiple-value-bind (runs more) (%data-runs-from fd at size)
               (when (eq runs :unsupported)
                 (return (values nil size nil)))
               (setf extents (append extents runs)
                     at (if more (cdr (first (last runs))) size)))))
      (%posix-close fd))))

(defun %posix-allocated-size (path)
  "Bytes PATH actually occupies, the sum of its data runs, or NIL where the
volume cannot tell or PATH cannot be opened."
  (handler-case
      (multiple-value-bind (extents length supported)
          (%posix-data-extents path)
        (declare (ignore length))
        (when supported
          (loop for (start . end) in extents sum (- end start))))
    (error () nil)))

;;; ---------------------------------------------------------------------------
;;; Random bytes, and the boot identity (GH #521)
;;; ---------------------------------------------------------------------------

(declaim (notinline %system-random-bytes))   ; the tests swap it

(defun %system-random-bytes (count)
  "COUNT random octets from the system, in a fresh vector.  Safe from any
thread."
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (cffi:with-pointer-to-vector-data (pointer octets)
      ;; no algorithm of ours: 2, the system's own
      (let ((status (cffi:foreign-funcall
                     "BCryptGenRandom"
                     :pointer (cffi:null-pointer) :pointer pointer
                     :uint32 count :uint32 2 :uint32)))
        (unless (zerop status)
          (error 'win32-error :call "BCryptGenRandom" :code status))))
    octets))

(defun %machine-id ()
  "The id Windows' setup gave this machine, from the registry, or NIL."
  (cffi:with-foreign-objects ((buffer :uint16 64)
                              (size :uint32))
    (setf (cffi:mem-ref size :uint32) 128)
    (%with-wide-string (key "SOFTWARE\\Microsoft\\Cryptography")
      (%with-wide-string (value "MachineGuid")
        (when (zerop (cffi:foreign-funcall
                      "RegGetValueW"
                      :int64 (- #x80000002 (ash 1 32)) ; HKEY_LOCAL_MACHINE
                      :pointer key :pointer value
                      :uint32 #x10002   ; a string, in the 64-bit view
                      :pointer (cffi:null-pointer)
                      :pointer buffer :pointer size :int32))
          (%wide-string buffer))))))

(defun %boot-number ()
  "How many times this machine has started, which Windows keeps in the page
it shares with every process (KUSER_SHARED_DATA's BootId)."
  (cffi:mem-ref (cffi:make-pointer #x7FFE02C4) :uint32))

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline %disk-room))
(defun %disk-room (path)
  "The octets this user may still write to the disk of the directory PATH;
signals when Windows cannot tell."
  (cffi:with-foreign-object (room :uint64)
    (%with-wide-name (wide (%native-path path))
      (%win32-checked ("GetDiskFreeSpaceExW" :path path)
                      :pointer wide :pointer room
                      :pointer (cffi:null-pointer)
                      :pointer (cffi:null-pointer) :int))
    (cffi:mem-ref room :uint64)))

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline %volume-room))
(defun %volume-room (path)
  "The octets this user may still write to the volume of PATH: here
%DISK-ROOM's answer (posix.lisp has the reason for two names)."
  (%disk-room path))

;; Tests swap it with (SETF FDEFINITION).
(declaim (notinline boot-identity))
(defun boot-identity ()
  "A string naming this boot of the machine, or NIL when none can be read.
Never signals; a caller treats NIL as matching nothing."
  ;; Two machines may have the same boot number, so the machine's id is in
  ;; it, hashed: a store's files travel (spec 4.5).
  (ignore-errors
   (let ((machine (%machine-id)))
     (when machine
       (format nil "~(~{~2,'0X~}~)"
               (coerce (md5:md5sum-string
                        (format nil "~A ~D" machine (%boot-number)))
                       'list))))))

(defun %socket-ready-p (handle seconds)
  "Wait up to SECONDS for the socket HANDLE to have something to read, its
end or an error included, or a connection to accept.  => true then, and
when the call fails: the read that follows says why."
  (cffi:with-foreign-object (poll :uint8 16) ; a WSAPOLLFD
    (setf (cffi:mem-ref poll :uint64) handle
          (cffi:mem-ref poll :int16 8) #x300 ; POLLRDNORM and POLLRDBAND
          (cffi:mem-ref poll :int16 10) 0)
    (/= 0 (cffi:foreign-funcall "WSAPoll" :pointer poll :uint32 1
                                :int (ceiling (* 1000 seconds)) :int))))
