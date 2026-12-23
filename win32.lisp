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
  (cffi:load-foreign-library "kernel32.dll"))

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

(defconstant +fsctl-set-sparse+ #x000900C4)

(defconstant +file-end-of-file-info+  6)
(defconstant +file-rename-info-ex+   22)

(defconstant +error-sharing-violation+ 32)
(defconstant +error-lock-violation+    33)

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

(defun %call-retrying (function)
  "Call FUNCTION.  While it signals a sharing violation, call it again,
every 50 ms for up to a second: another program, such as a virus scanner,
may hold a new file for a moment (spec 4.3).  Any other error goes on."
  (let ((deadline (+ (get-internal-real-time) internal-time-units-per-second)))
    (loop
      (handler-case (return (funcall function))
        (win32-error (e)
          (unless (and (= (win32-error-code e) +error-sharing-violation+)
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
  `(cffi:with-foreign-string (,var ,string :encoding :utf-16le)
     ,@body))

;;; ---------------------------------------------------------------------------
;;; Files
;;; ---------------------------------------------------------------------------

(defun %create-file (name access disposition flags)
  "CreateFileW on the native NAME, shared with everyone.  Returns the
handle's value, or signals.  A handle that asks for delete access keeps
every Lisp stream out of the file: only a rename or delete may."
  (%with-wide-string (wide name)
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

;; NOTINLINE for the same reasons as in posix.lisp: tests swap them.
(declaim (notinline %posix-write %posix-write-octets
                    %posix-pwrite-octets %posix-ftruncate %posix-rename))

(defun %posix-ftruncate (fd length)
  "Make the file of FD LENGTH bytes long, or signal.  Its position stays."
  (cffi:with-foreign-object (end :int64)
    (setf (cffi:mem-ref end :int64) length)
    (%win32-checked ("SetFileInformationByHandle")
                    :int64 fd :int +file-end-of-file-info+
                    :pointer end :uint32 8 :int)))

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
  "Extend the file of FD to NEW-LENGTH bytes by writing a zero as its last,
so a full disk is found here.  A longer file keeps its length.  Mark the
file sparse first, or Windows writes out all that lies between."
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

(defun %posix-fchmod (fd mode)
  "Nothing: a file here has the permissions of its folder."
  (declare (ignore fd mode))
  0)

(defun %rename-handle (handle old new)
  "Rename the open file of HANDLE, named OLD, to NEW, native names,
replacing what is there even while it is open or mapped."
  ;; FILE_RENAME_INFO: the flags at 0 (replace, POSIX semantics), a null
  ;; directory at 8, the name's length in bytes at 16, the name at 20.
  (let* ((octets (* 2 (length new)))
         (size (+ 20 octets 2)))
    (%with-wide-string (wide new)
      (cffi:with-foreign-object (info :uint8 size)
        (dotimes (i 20)
          (setf (cffi:mem-aref info :uint8 i) 0))
        (setf (cffi:mem-ref info :uint32 0) 3
              (cffi:mem-ref info :uint32 16) octets)
        (dotimes (i (+ octets 2))
          (setf (cffi:mem-ref info :uint8 (+ 20 i))
                (cffi:mem-ref wide :uint8 i)))
        (%win32-checked ("SetFileInformationByHandle"
                         :path (format nil "~A -> ~A" old new))
                        :int64 handle :int +file-rename-info-ex+
                        :pointer info :uint32 size :int)))))

(defun %posix-rename (old new)
  "Rename OLD to NEW, pathnames or Lisp namestrings, replacing NEW: atomic,
and what has the old NEW open or mapped keeps it.  Returns 0.  Waits up to
a second for a program that holds either, then signals."
  (let ((old (%file-name old))
        (new (%file-name new)))
    (%call-retrying
     (lambda ()
       (let ((handle (%create-file old +delete-access+ +open-existing+
                                   (logior +backup-semantics+
                                           +open-reparse-point+))))
         (unwind-protect (%rename-handle handle old new)
           (%posix-close handle)))
       0))))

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
;;; Mapping.  For now only what mmap.lisp needs to compile.
;;; ---------------------------------------------------------------------------

(defconstant +prot-none+  0)
(defconstant +prot-read+  1)
(defconstant +prot-write+ 2)
(defconstant +map-shared+    #x01)
(defconstant +map-private+   #x02)
(defconstant +map-fixed+     #x10)
(defconstant +map-anonymous+ #x20)
(defconstant +map-noreserve+ #x4000)
(defconstant +map-fixed-noreplace+ #x100000)
(defconstant +ms-sync+ #x04)

(defun %posix-mmap (addr length prot flags fd offset)
  (declare (ignore addr length prot flags fd offset))
  (error "Mapping a file on Windows is not written yet (GH #10003)."))
(defun %posix-munmap (addr length)
  (declare (ignore addr length))
  -1)
(defun %posix-msync (addr length flags)
  (declare (ignore addr length flags))
  -1)
