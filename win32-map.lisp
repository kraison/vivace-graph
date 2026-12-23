(in-package :graph-db)

;;;; Mapping files on Windows: the six operations of posix.lisp that
;;;; mmap.lisp works through (GH #10003, the design's section 4.2).
;;;;
;;;; A window is a placeholder: address space that nothing can take, and
;;;; that can be split, joined, and replaced by a view of a file.  A file
;;;; mapped at a window's base is one or more views, one for each growth;
;;;; what is left is a placeholder still.  Nothing keeps a list of them:
;;;; %WINDOW-REGIONS asks Windows.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (cffi:load-foreign-library "kernelbase.dll")) ; the placeholder calls

(defconstant +mapping-page+ 4096
  "Views and splits come in these; windows in %POSIX-PAGE-SIZE's 64 KiB.")

(defconstant +mem-reserve-placeholder+  #x42000)
(defconstant +mem-replace-placeholder+  #x04000)
(defconstant +mem-release+              #x08000)
(defconstant +mem-split-placeholder+    #x08002)
(defconstant +mem-join-placeholders+    #x08001)

(defconstant +page-noaccess+  1)
(defconstant +page-readwrite+ 4)

(defconstant +current-process+ -1)

(declaim (notinline %map-reserve %map-file %map-grow %map-claim %map-flush
                    %map-release))

;;; ---------------------------------------------------------------------------
;;; What is where.  Addresses are integers here.
;;; ---------------------------------------------------------------------------

(defun %region-at (address)
  "The region that holds ADDRESS: its start, the start of what it was made
as part of, its end, and its kind, :VIEW, :RESERVED, :FREE or :OTHER."
  ;; MEMORY_BASIC_INFORMATION: 48 octets.
  (cffi:with-foreign-object (info :uint64 6)
    (%win32-checked ("VirtualQuery")
                    :uint64 address :pointer info :uint64 48 :uint64)
    (let ((start (cffi:mem-ref info :uint64 0))
          (state (cffi:mem-ref info :uint32 32)))
      (values start
              (if (= state #x10000) start (cffi:mem-ref info :uint64 8))
              (+ start (cffi:mem-ref info :uint64 24))
              (cond ((= state #x10000) :free)
                    ((= state #x2000) :reserved)
                    ((= (cffi:mem-ref info :uint32 40) #x40000) :view)
                    (t :other))))))

(defun %window-regions (base length)
  "What the LENGTH bytes at BASE hold: a list of (START SIZE KIND) in
address order.  Each region is whole, so the first may start before BASE
and the last may end after the range."
  (let* ((address (cffi:pointer-address base))
         (end (+ address length))
         (regions '()))
    (loop while (< address end)
          do (multiple-value-bind (start whole next kind) (%region-at address)
               (declare (ignore start))
               ;; A view whose pages differ comes in pieces.
               (loop until (eq kind :free)
                     do (multiple-value-bind (s w n) (%region-at next)
                          (declare (ignore s))
                          (if (= w whole)
                              (setf next n)
                              (return))))
               (push (list whole (- next whole) kind) regions)
               (setf address next)))
    (nreverse regions)))

;;; ---------------------------------------------------------------------------
;;; Placeholders and views
;;; ---------------------------------------------------------------------------

(defun %virtual-free (address length how)
  (%win32-checked ("VirtualFree")
                  :uint64 address :uint64 length :uint32 how :int))

(defun %reserve-placeholder (address length)
  (cffi:make-pointer
   (%win32-checked ("VirtualAlloc2")
                   :int64 +current-process+ :uint64 address
                   :uint64 (%round-up length (%posix-page-size))
                   :uint32 +mem-reserve-placeholder+
                   :uint32 +page-noaccess+
                   :pointer (cffi:null-pointer) :uint32 0
                   :uint64)))

(defun %call-with-section (fd function)
  "Call FUNCTION on a section of the whole file of FD, closed after: a view
keeps what it needs of it."
  (let ((section (%win32-checked ("CreateFileMappingW")
                                 :int64 fd :pointer (cffi:null-pointer)
                                 :uint32 +page-readwrite+
                                 :uint32 0 :uint32 0
                                 :pointer (cffi:null-pointer) :int64)))
    (unwind-protect (funcall function section)
      (%posix-close section))))

(defun %place-view (address room length offset fd)
  "Map LENGTH bytes of the file of FD, from OFFSET, at ADDRESS, where a
placeholder of ROOM bytes starts.  What it does not use stays one.  On
failure the placeholder is as it was."
  (%call-with-section
   fd
   (lambda (section)
     (let ((size (%round-up length +mapping-page+))
           (placed nil))
       (when (< size room)
         (%virtual-free address size +mem-split-placeholder+))
       (unwind-protect
            ;; The view is LENGTH bytes long and not SIZE: Windows maps
            ;; nothing past the end of the file.
            (progn (%win32-checked ("MapViewOfFile3")
                                   :int64 section
                                   :int64 +current-process+
                                   :uint64 address
                                   :uint64 offset :uint64 length
                                   :uint32 +mem-replace-placeholder+
                                   :uint32 +page-readwrite+
                                   :pointer (cffi:null-pointer) :uint32 0
                                   :uint64)
                   (setf placed t))
         (when (and (not placed) (< size room))
           (%virtual-free address room +mem-join-placeholders+)))))))

;;; ---------------------------------------------------------------------------
;;; The six operations
;;; ---------------------------------------------------------------------------

(defun %map-reserve (length)
  "Reserve LENGTH bytes of address space, without access or backing.
Returns the window's base."
  (%reserve-placeholder 0 length))

(defun %map-file (base length fd)
  "Map the first LENGTH bytes of the file of FD at BASE, the head of a
reserved window.  Returns BASE."
  (let ((address (cffi:pointer-address base)))
    (destructuring-bind (start size kind) (first (%window-regions base 1))
      (unless (and (= start address) (eq kind :reserved))
        (error "no window starts at ~D" address))
      (%place-view address size length 0 fd))
    base))

(defun %views-end (base address)
  "Where the views in the window at BASE end, at or before ADDRESS.  A
growth that failed left the file longer than what is mapped."
  (loop with start = (cffi:pointer-address base)
        while (< start address)
        do (multiple-value-bind (from whole next kind)
               (%region-at (1- address))
             (declare (ignore from next))
             (if (eq kind :reserved)
                 (setf address whole)
                 (return))))
  address)

(defun %map-grow (base old-length new-length fd)
  "Map the file of FD, mapped at BASE for OLD-LENGTH bytes, for NEW-LENGTH.
Readers of the old bytes are not disturbed.  Returns BASE."
  ;; The old views stay: a new one goes after them, from the first page
  ;; they do not hold.
  (let* ((start (cffi:pointer-address base))
         (address (%views-end base (+ start (%round-up old-length
                                                       +mapping-page+))))
         (offset (- address start))
         (need (- (%round-up new-length +mapping-page+) offset)))
    (when (plusp need)
      (let* ((regions (%window-regions (cffi:make-pointer address) need))
             (room (reduce #'+ regions :key #'second)))
        (unless (and (= address (first (first regions)))
                     (every (lambda (region) (eq :reserved (third region)))
                            regions))
          (error "the window at ~A is not free from ~D to ~D"
                 base offset (+ offset need)))
        ;; A claimed range is a placeholder of its own.
        (when (rest regions)
          (%virtual-free address room +mem-join-placeholders+))
        (%place-view address room (- new-length offset) offset fd)))
    base))

(defun %map-claim (address length)
  "Reserve LENGTH bytes at ADDRESS, a multiple of %POSIX-PAGE-SIZE, for a
window that ends there.  Returns ADDRESS as a pointer; signals when any of
the range is taken."
  (%reserve-placeholder address length))

(defconstant +flush-piece+ (* 64 1024 1024)
  "The most of a mapped file handed over in one call.")

(defun %flush-pieces (low high)
  "The addresses from LOW up to HIGH as a list of (START SIZE), in order,
none longer than +FLUSH-PIECE+."
  (loop for start from low below high by +flush-piece+
        collect (list start (min +flush-piece+ (- high start)))))

;; Tests swap these with (SETF FDEFINITION).
(declaim (notinline %flush-view %flush-file))
(defun %flush-view (start size)
  "Hand the pages of the SIZE bytes mapped at the address START to their
file."
  (%win32-checked ("FlushViewOfFile") :uint64 start :uint64 size :int))

(defun %flush-file (fd)
  "Put what the file of FD was handed on disk."
  (%win32-checked ("FlushFileBuffers") :int64 fd :int))

(defun %map-flush (base length fd)
  "Put what was written to the LENGTH bytes mapped at BASE from the file of
FD on disk.  Returns 0, or -1 on failure."
  ;; In pieces, and again while NTFS's journal is full: a guess at what keeps
  ;; clear of the crash in docs/windows.md, "Running the tests".  It costs
  ;; nothing.
  (flet ((retrying (function)
           ;; A lock violation: Windows is writing the same pages itself.
           (%call-retrying function :codes (list +error-lock-violation+
                                                 +error-log-file-full+))))
    (handler-case
        (let* ((from (cffi:pointer-address base))
               (to (+ from length)))
          (loop for (start size kind) in (%window-regions base length)
                when (eq kind :view)
                  do (loop for (low size)
                             in (%flush-pieces (max from start)
                                               (min to (+ start size)))
                           do (retrying (lambda () (%flush-view low size)))))
          (retrying (lambda () (%flush-file fd)))
          0)
      (win32-error (e)
        (log:error "flushing ~D bytes at ~A: ~A" length base e)
        -1))))

(defun %map-release (base length)
  "Unmap the views and free the placeholders that start in the LENGTH bytes
at BASE.  Returns 0, or -1 on failure.  A range may start inside a
placeholder, and only the rest of that goes.  One that starts inside a view,
or in memory that is no window's, is left as it is."
  (let ((address (cffi:pointer-address base)))
    (handler-case
        (progn
          (destructuring-bind (start size kind)
              (first (%window-regions base 1))
            (when (and (< start address) (eq kind :reserved))
              (%virtual-free address (- (+ start size) address)
                             +mem-split-placeholder+)
              (setf start address))
            (unless (and (= start address) (member kind '(:view :reserved)))
              (return-from %map-release -1)))
          (loop for (start nil kind) in (%window-regions base length)
                do (case kind
                     (:view (%win32-checked ("UnmapViewOfFile")
                                            :uint64 start :int))
                     (:reserved (%virtual-free start 0 +mem-release+))))
          0)
      (win32-error (e)
        (log:error "releasing ~D bytes at ~A: ~A" length base e)
        -1))))
