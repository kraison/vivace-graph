;;;; Tests for the binned mmap heap allocator (allocator.lisp).

(in-package #:graph-db/test)

(def-suite allocator-suite
  :description "create-memory / allocate / free / map-memory."
  :in graph-db-suite)

(in-suite allocator-suite)

(test normalize-size
  "Sizes <=16 round to 16; <=512 round up to a multiple of 8; larger sizes
pass through unchanged."
  (is (= 16 (normalize-allocation-data-size 1)))
  (is (= 16 (normalize-allocation-data-size 16)))
  (is (= 24 (normalize-allocation-data-size 17)))
  (is (= 24 (normalize-allocation-data-size 24)))
  (is (= 512 (normalize-allocation-data-size 512)))
  (is (= 513 (normalize-allocation-data-size 513)))
  (is (= 4096 (normalize-allocation-data-size 4096))))

(test allocate-returns-usable-offset
  "Allocations land in the usable region (>= data-offset) and report the
normalized size as the second value."
  (with-temp-memory (mem)
    (multiple-value-bind (offset size) (allocate mem 10)
      (is (>= offset (memory-data-offset mem)))
      (is (= 16 size)))))

(test allocations-do-not-overlap
  "Sequential allocations of the same size are spaced by header + data
and never collide."
  (with-temp-memory (mem)
    (let ((offsets (loop repeat 50 collect (allocate mem 64))))
      ;; all distinct
      (is (= 50 (length (remove-duplicates offsets))))
      ;; monotonically increasing, gap = data-size (64) + 8-byte header
      (loop for (a b) on (sort (copy-list offsets) #'<)
            while b do (is (= 72 (- b a)))))))

(test write-then-read-bytes
  "Bytes written into an allocation read back unchanged."
  (with-temp-memory (mem)
    (let ((offset (allocate mem 8))
          (payload #(1 2 3 4 5 6 7 8)))
      (dotimes (i (length payload))
        (set-byte mem (+ offset i) (aref payload i)))
      (is (equalp payload (get-bytes mem offset (length payload)))))))

(test active-serialize-header-preserves-payload
  "serialize-header with :active-p t must preserve user payload bytes and not overwrite them with zeroes."
  (with-temp-memory (mem)
    (let ((p (allocate mem 32))
          (payload #(255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255)))
      (dotimes (i (length payload))
        (set-byte mem (+ p i) (aref payload i)))
      (graph-db::serialize-header (memory-mmap mem) (- p 8) 32 :active-p t)
      (is (equalp payload (get-bytes mem p (length payload)))))))

(test free-then-reallocate-reuses-block
  "Freeing an allocation returns its block to the size's free list, and the
next same-size allocation reuses that exact offset."
  (with-temp-memory (mem)
    (let ((p1 (allocate mem 32)))
      (free mem p1)
      (let ((p2 (allocate mem 32)))
        (is (= p1 p2))))))

(test free-rejects-double-free
  "Freeing an already-free block signals an error."
  (with-temp-memory (mem)
    (let ((p (allocate mem 32)))
      (free mem p)
      (signals error (free mem p)))))

(test free-rejects-unsafe-pointer
  "Freeing a pointer below the usable region signals an error."
  (with-temp-memory (mem)
    (signals error (free mem 0))))

(test map-memory-visits-live-allocations
  "map-memory visits each live allocation exactly once (free blocks are
skipped unless include-free-p is set)."
  (with-temp-memory (mem)
    (let ((live (loop repeat 5 collect (allocate mem 100)))
          (doomed (allocate mem 100)))
      (declare (ignore live))
      (free mem doomed)
      (let ((seen (map-memory (lambda (offset size free-p)
                                (declare (ignore size free-p))
                                offset)
                              mem :collect-p t)))
        (is (= 5 (length seen)))
        ;; with include-free-p, the freed block shows up too
        (let ((seen-all (map-memory (lambda (offset size free-p)
                                      (declare (ignore offset size free-p))
                                      t)
                                    mem :collect-p t :include-free-p t)))
          (is (= 6 (length seen-all))))))))

(test free-list-tracks-freed-blocks
  "free-list reports freed blocks as (offset . size) pairs."
  (with-temp-memory (mem)
    (is (null (free-list mem)))
    (let ((p (allocate mem 48)))
      (free mem p)
      (let ((fl (free-list mem)))
        (is (= 1 (length fl)))
        (is (= 48 (cdr (first fl))))))))

(test reopen-memory-preserves-data
  "Data written before close-memory is visible after open-memory."
  (with-temp-directory (dir)
    (let* ((path (namestring (merge-pathnames "heap.dat" dir)))
           (mem (create-memory path (* 1024 1024)))
           offset)
      (setf offset (allocate mem 8))
      (dotimes (i 8) (set-byte mem (+ offset i) (+ 10 i)))
      (close-memory mem)
      (let ((mem2 (open-memory path)))
        (unwind-protect
             (is (equalp #(10 11 12 13 14 15 16 17)
                         (get-bytes mem2 offset 8)))
          (close-memory mem2))))))

;;; ---------------------------------------------------------------------------
;;; The paths no other test takes (GH #604)
;;; ---------------------------------------------------------------------------

(defun %al-blocks (memory)
  "The address of every block a walk of MEMORY sees, live and free."
  (map-memory (lambda (address size free-p)
                (declare (ignore size free-p))
                address)
              memory :collect-p t :include-free-p t))

(defun %al-reopen (memory)
  "Close MEMORY and open its file again."
  (close-memory memory)
  (open-memory (graph-db::memory-location memory)))

(test a-heap-grows-by-whole-extents
  "An allocation the heap has no room for grows its file by as many
extents as it needs.  What was written stays, the new room takes writes
to its last byte, and a reopen sees every block."
  (with-temp-directory (dir)
    (let* ((extent 65536)
           (mem (create-memory (namestring (merge-pathnames "heap.dat" dir))
                               8192 :extent-size extent))
           (file (+ 8192 graph-db::+memory-usable-offset+ 1)))
      (unwind-protect
           (let ((first (allocate mem 64)) second third)
             (set-byte mem first 42)
             (is (= 8192 (graph-db::memory-size mem)))
             (setf second (allocate mem 8000))
             (is (= (+ file extent) (graph-db::memory-size mem)))
             ;; Most of an extent is free, so two more are enough.
             (setf third (allocate mem (* 3 extent)))
             (is (= (+ file (* 3 extent)) (graph-db::memory-size mem)))
             (set-byte mem (+ third (* 3 extent) -1) 43)
             (setf mem (%al-reopen mem))
             (is (= 42 (get-byte mem first)))
             (is (= 43 (get-byte mem (+ third (* 3 extent) -1))))
             (is (equal (list first second third) (%al-blocks mem))))
        (ignore-errors (close-memory mem))))))

(test an-allocation-past-the-reservation-takes-nothing
  "An allocation larger than the address space kept for the file signals,
and the heap goes on as it was."
  (with-temp-memory (mem)
    (let ((address (allocate mem 64)) (pointer (memory-pointer mem)))
      (signals error (allocate mem (expt 2 40)))
      (is (= pointer (memory-pointer mem)))
      (is (equal (list address (allocate mem 64)) (%al-blocks mem))))))

(test a-write-below-the-usable-region-is-refused
  "SET-BYTE, SET-WORD and SERIALIZE-UINT64 refuse an offset inside the
file's header, and the header keeps its bytes."
  (with-temp-memory (mem)
    (let ((offset (1- (memory-data-offset mem))))
      (flet ((header ()
               (graph-db::get-bytes (memory-mmap mem) 0 (1+ offset))))
        (let ((before (header)))
          (signals error (set-byte mem offset 255))
          (signals error (graph-db::set-word mem offset 255))
          (signals error (graph-db::serialize-uint64 mem 255 offset))
          (is (equalp before (header))))))))

(test a-header-of-no-size-is-refused
  "SERIALIZE-HEADER refuses a size of 0: a walk would end there."
  (with-temp-memory (mem)
    (let ((address (allocate mem 64)))
      (signals error
        (graph-db::serialize-header
         (memory-mmap mem) (- address graph-db::+allocation-header-size+) 0))
      (is (equal (list address) (%al-blocks mem))))))

(defun %al-refusal (path)
  "Open the heap file at PATH; => (values MESSAGE UNMAPPED), the error's
text or NIL, and how many mappings the open let go."
  (let ((original (fdefinition 'graph-db::munmap-file)) (unmapped 0))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::munmap-file)
                 (lambda (&rest args)
                   (incf unmapped)
                   (apply original args)))
           (values (handler-case
                       (progn (close-memory (open-memory path)) nil)
                     (error (c) (princ-to-string c)))
                   unmapped))
      (setf (fdefinition 'graph-db::munmap-file) original))))

(test a-file-that-is-no-heap-is-refused
  "OPEN-MEMORY refuses a file without the magic byte and lets its mapping
go."
  (with-temp-directory (dir)
    (let ((path (namestring (merge-pathnames "zeros.dat" dir))))
      (with-open-file (out path :direction :output
                                :element-type '(unsigned-byte 8))
        (write-sequence (make-array 8192 :element-type '(unsigned-byte 8)
                                         :initial-element 0)
                        out))
      (multiple-value-bind (message unmapped) (%al-refusal path)
        (is (search "is not a memory file" message))
        (is (= 1 unmapped))))))

;;; ---------------------------------------------------------------------------
;;; The free list under two threads (GH #659, #660)
;;; ---------------------------------------------------------------------------

(defun %al-listed (memory size)
  "The addresses of the blocks of SIZE that MEMORY's free list holds."
  (mapcar (lambda (offset) (+ offset graph-db::+allocation-header-size+))
          (gethash size (graph-db::memory-free-list memory))))

(defun %al-behind-held-bins (memory &rest functions)
  "Call each of FUNCTIONS in a thread of its own while this thread holds
every bin lock of MEMORY, then let them go; => what each answered, or
:SIGNALLED."
  (let ((results (make-array (length functions) :initial-element :unset))
        (started (bt:make-semaphore))
        (threads nil))
    (labels ((call-holding (locks fn)
               (if locks
                   (bt:with-recursive-lock-held ((first locks))
                     (call-holding (rest locks) fn))
                   (funcall fn))))
      (call-holding
       (coerce (graph-db::memory-bin-locks memory) 'list)
       (lambda ()
         (loop for function in functions
               for i from 0
               do (let ((function function) (i i))
                    (push (bt:make-thread
                           (lambda ()
                             (bt:signal-semaphore started)
                             (setf (aref results i)
                                   (handler-case (funcall function)
                                     (error () :signalled)))))
                          threads)))
         (loop repeat (length functions)
               do (bt:wait-on-semaphore started :timeout 10))
         ;; Time for each to reach its lock.
         (sleep 0.2))))
    (mapc #'bt:join-thread threads)
    (coerce results 'list)))

(test a-free-waits-for-its-bin
  "GH #659: a FREE that meets a held bin lock puts its block on the free
list once the lock is let go.  It gave up, and the block was lost until
the next open.  An ALLOCATE waits too, and takes the block."
  (with-temp-memory (mem)
    (let ((address (allocate mem 64)))
      (is (equal (list (- address graph-db::+allocation-header-size+))
                 (%al-behind-held-bins mem (lambda () (free mem address)))))
      (is (equal (list address) (%al-listed mem 64)))
      (is (equal (list address)
                 (%al-behind-held-bins
                  mem (lambda () (values (allocate mem 64))))))
      (is (null (%al-listed mem 64))))))

(test two-frees-of-one-block-are-one-free
  "GH #660: of two threads that free one block together, one is refused,
and the block is on the free list once."
  (with-temp-memory (mem)
    (let* ((address (allocate mem 64))
           (free (lambda () (free mem address))))
      (is (= 1 (count :signalled (%al-behind-held-bins mem free free))))
      (is (equal (list address) (%al-listed mem 64))))))

;;; ---------------------------------------------------------------------------
;;; The heap walk and the allocation pointer (GH #661 to #663)
;;; ---------------------------------------------------------------------------

(test a-heap-full-to-a-page-boundary-opens
  "GH #661: a walk ends at the allocation pointer, so a heap whose last
block ends with its file, on a page boundary, opens and goes on growing."
  ;; 64 KiB is a whole number of pages wherever a page is 4 or 16 KiB.
  (with-temp-memory (mem :size (- 65536 graph-db::+memory-usable-offset+ 1))
    (setf mem (%al-reopen mem))         ; its size is now the whole file's
    (let ((address (allocate mem (- (unallocated-memory-available mem)
                                    graph-db::+allocation-header-size+))))
      (is (= 65536 (memory-pointer mem) (graph-db::memory-size mem))
          "an exact fit does not grow the file")
      (is (equal (list address) (%al-blocks mem)))
      (setf mem (%al-reopen mem))
      (is (equal (list address) (%al-blocks mem)))
      (is (equal (list address (allocate mem 16)) (%al-blocks mem))))))

(test a-heap-file-cut-short-is-refused
  "GH #662: OPEN-MEMORY refuses a file that ends before its allocation
pointer, inside a page or at the end of one, and lets its mapping go.
Cut inside a page it opened, and the blocks past the cut read as zeros."
  (dolist (length '(20000 16384))
    (with-temp-memory (mem)
      (dotimes (i 400) (allocate mem 64))
      (let ((path (graph-db::memory-location mem))
            (pointer (memory-pointer mem)))
        (is (< length pointer))
        (close-memory mem)
        (%truncate-file path length)
        (multiple-value-bind (message unmapped) (%al-refusal path)
          (is (search "is damaged" message))
          (is (search (princ-to-string pointer) message))
          (is (search (princ-to-string length) message))
          (is (= 1 unmapped)))))))

(test a-heap-pointer-below-its-blocks-is-refused
  "GH #662: OPEN-MEMORY refuses an allocation pointer below the usable
region, and the file keeps its header.  It opened, and the first ALLOCATE
wrote over the magic byte.  An empty heap's pointer is the lowest one."
  (with-temp-memory (mem)
    (let ((path (graph-db::memory-location mem))
          (lowest (memory-data-offset mem)))
      (is (= lowest (memory-pointer mem)))
      (setf mem (%al-reopen mem))
      (is (null (%al-blocks mem)))
      (dolist (pointer (list 0 (1- lowest)))
        (graph-db::set-memory-pointer mem pointer)
        (close-memory mem)
        (multiple-value-bind (message unmapped) (%al-refusal path)
          (is (search "is damaged" message))
          (is (= 1 unmapped)))
        ;; Put right by hand, the file is a heap again.
        (with-open-file (out path :direction :io :if-exists :overwrite
                                  :element-type '(unsigned-byte 8))
          (is (= graph-db::+data-magic-byte+ (read-byte out)))
          (file-position out graph-db::+memory-memory-pointer-offset+)
          (dotimes (i 8) (write-byte (ldb (byte 8 (* 8 i)) lowest) out)))
        (setf mem (open-memory path))
        (is (= lowest (memory-pointer mem)))))))

(defun %al-allocate-killed-in (function memory size)
  "Allocate SIZE bytes of MEMORY, stopped as FUNCTION is called, as a
process killed there would be; => whether it was stopped."
  (let ((original (fdefinition function)))
    (unwind-protect
         (catch 'killed
           (setf (fdefinition function)
                 (lambda (&rest args)
                   (declare (ignore args))
                   (throw 'killed t)))
           (allocate memory size)
           nil)
      (setf (fdefinition function) original))))

(test a-kill-inside-allocate-hides-no-block
  "GH #663: whichever of its two writes a killed ALLOCATE did not reach,
the next open's walk still sees every block, and the free list holds the
free ones."
  (dolist (function '(graph-db::set-memory-pointer
                      graph-db::serialize-header))
    (with-temp-memory (mem)
      (let ((before (loop repeat 3 collect (allocate mem 64)))
            after)
        (is-true (%al-allocate-killed-in function mem 64))
        (setf mem (%al-reopen mem)
              after (loop repeat 5 collect (allocate mem 64)))
        (is (equal (append before after) (%al-blocks mem))
            "~A: the walk sees every block" function)
        (dolist (address after) (free mem address))
        (setf mem (%al-reopen mem))
        (is (equal after (sort (%al-listed mem 64) #'<))
            "~A: the freed blocks are listed again" function)))))

(test a-walk-ends-at-a-hole
  "A heap an older version was killed in holds a header of 0 inside its
used region (GH #663).  A walk ends there, and the heap opens and
allocates."
  (with-temp-memory (mem)
    (let ((address (allocate mem 64)))
      (graph-db::set-memory-pointer mem (+ (memory-pointer mem) 72))
      (setf mem (%al-reopen mem))
      (is (equal (list address) (%al-blocks mem)))
      (is (= (+ address 144) (allocate mem 64)))
      (is (equal (list address) (%al-blocks mem))))))

;;; ---------------------------------------------------------------------------
;;; The region's lock (GH #664)
;;; ---------------------------------------------------------------------------

(defun %al-write-locks-taken (function)
  "How many read-write locks FUNCTION takes for writing in this thread."
  (let ((original (fdefinition 'graph-db::acquire-write-lock))
        (self (bt:current-thread))
        (taken 0))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::acquire-write-lock)
                 (lambda (&rest args)
                   (when (eq self (bt:current-thread)) (incf taken))
                   (apply original args)))
           (funcall function)
           taken)
      (setf (fdefinition 'graph-db::acquire-write-lock) original))))

(defun %al-beside-an-allocation (memory function)
  "Call FUNCTION in a thread of its own while another is stopped inside an
ALLOCATE of 64 bytes of MEMORY; => (values EARLY-P RESULT ADDRESS):
whether it ended before that allocation did, what it answered, and the
allocation's address.  Either of the last two is :SIGNALLED on an error."
  (let ((original (fdefinition 'graph-db::set-memory-pointer))
        (inside (bt:make-semaphore))
        (go-on (bt:make-semaphore))
        (allocator nil) (other nil) (early nil) (result :unset) (address nil))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::set-memory-pointer)
                 (lambda (&rest args)
                   (when (eq allocator (bt:current-thread))
                     (bt:signal-semaphore inside)
                     (bt:wait-on-semaphore go-on))
                   (apply original args)))
           (let ((ready (bt:make-semaphore)))
             (setf allocator (bt:make-thread
                              (lambda ()
                                (bt:wait-on-semaphore ready)
                                ;; Unhandled, an error would end the run.
                                (setf address
                                      (handler-case (allocate memory 64)
                                        (error () :signalled))))))
             (bt:signal-semaphore ready))
           (bt:wait-on-semaphore inside :timeout 10)
           (setf other (bt:make-thread
                        (lambda ()
                          (setf result (handler-case (funcall function)
                                         (error () :signalled))))))
           (sleep 0.2)
           (setf early (not (eq :unset result))))
      (bt:signal-semaphore go-on)
      (when allocator (bt:join-thread allocator))
      (when other (bt:join-thread other))
      (setf (fdefinition 'graph-db::set-memory-pointer) original))
    (values early result address)))

(test an-allocation-takes-no-read-write-lock
  "GH #664: ALLOCATE holds a mutex, on a heap just made and on one opened.
It took a read-write lock for writing, which nothing took for reading."
  (with-temp-memory (mem)
    (is (= 0 (%al-write-locks-taken (lambda () (allocate mem 64)))))
    (setf mem (%al-reopen mem))
    (is (= 0 (%al-write-locks-taken (lambda () (allocate mem 64)))))
    (is (= 0 (%al-write-locks-taken (lambda () (close-memory mem)))))))

(test an-allocation-waits-for-another
  "While one thread is inside ALLOCATE a second one's waits, on a heap just
made and on one opened, and the two get blocks of their own."
  (with-temp-memory (mem)
    (dotimes (i 2)
      (multiple-value-bind (early second first)
          (%al-beside-an-allocation mem (lambda ()
                                          (values (allocate mem 64))))
        (is-false early)
        (is (eql (+ first 72) second)))
      (setf mem (%al-reopen mem)))
    (is (= 4 (length (%al-blocks mem))))))

(test a-close-waits-for-an-allocation
  "CLOSE-MEMORY waits for an ALLOCATE under way: the block is in the file."
  (with-temp-memory (mem)
    (multiple-value-bind (early result address)
        (%al-beside-an-allocation mem (lambda () (close-memory mem) :closed))
      (is-false early)
      (is (eq :closed result))
      (setf mem (open-memory (graph-db::memory-location mem)))
      (is (equal (list address) (%al-blocks mem))))))

(test threads-that-allocate-together-share-no-block
  "Four threads that allocate and free at once, in a heap that grows
meanwhile, are never given one block twice, and the walk sees them all."
  (with-temp-directory (dir)
    (let* ((mem (create-memory (namestring (merge-pathnames "heap.dat" dir))
                               8192 :extent-size 65536))
           (kept (make-array 4 :initial-element nil))
           (threads
             (loop for i below 4
                   collect
                   (let ((i i))
                     (bt:make-thread
                      (lambda ()
                        (setf (aref kept i)
                              (handler-case
                                  (loop for n below 1000
                                        for address = (allocate mem 64)
                                        if (zerop (mod n 3))
                                          do (free mem address)
                                        else collect address)
                                (error (c) (list c))))))))))
      (unwind-protect
           (progn
             (mapc #'bt:join-thread threads)
             (let ((all (reduce #'append kept)))
               (is (= (* 4 666) (length all)))
               (is (every #'integerp all))
               (is (= (length all) (length (remove-duplicates all))))
               (is (equal (sort (append all (%al-listed mem 64)) #'<)
                          (%al-blocks mem)))))
        (ignore-errors (close-memory mem))))))
