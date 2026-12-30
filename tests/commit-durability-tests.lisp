;;;; tests/commit-durability-tests.lisp -- a store's commits on its log:
;;;; the record, the flush before the return, the replay by the mark, the
;;;; stamp, and a store that stops (GH #10077).  docs/superpowers/specs/
;;;; 2026-12-24-durable-commit-log-design.md, sections 2, 5, 6 and 9.

(in-package #:graph-db/test)

(def-suite commit-durability-suite
  :description "A commit is in the store's log, flushed, when it returns."
  :in graph-db-suite)

(in-suite commit-durability-suite)

(defun %du-files (g type)
  "The files of TYPE in G's tx directory."
  (directory (make-pathname
              :name :wild :type type
              :defaults (graph-db::persistent-transaction-directory g))))

(defun %du-version (path)
  "The storage version in the heap of the store at PATH."
  (let ((heap (graph-db::mmap-file (concatenate 'string path "heap.dat")
                                   :create-p nil)))
    (unwind-protect
         (graph-db::get-byte heap
                             graph-db::+memory-storage-version-offset+)
      (graph-db::munmap-file heap))))

(defun %du-stamp (path version)
  (let ((heap (graph-db::mmap-file (concatenate 'string path "heap.dat")
                                   :create-p nil)))
    (unwind-protect
         (graph-db::set-byte heap
                             graph-db::+memory-storage-version-offset+
                             version)
      (graph-db::munmap-file heap))))

(defun %du-mark (g)
  (graph-db::load-highest-transaction-id g))

(defun %du-after ()
  "What a store reads as after %CS-COMMIT that nothing stopped."
  (nth-value 2 (%cs-run :commit :none nil)))

(defmacro %du-with-store ((g path) &body body)
  "BODY with G a new store at PATH, filled, and *GRAPH* too; closed after
it when BODY left it open."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,path (namestring ,dir))
              (,g (%cs-make :commit ,path))
              (*graph* ,g))
         (unwind-protect (progn ,@body)
           (when (graph-db::graph-open-p ,g)
             (ignore-errors (%cs-close ,g))))))))

(defmacro %du-with-open ((g path &optional (role :commit)) &body body)
  "BODY with G the store at PATH, opened as ROLE and closed after it."
  `(let* ((,g (%cs-open ,role ,path)) (*graph* ,g))
     (unwind-protect (progn ,@body)
       (%cs-close ,g))))

(defun %du-signals-p (type thunk)
  (handler-case (progn (funcall thunk) nil)
    (error (c) (typep c type))))

(test a-commit-is-in-the-log-and-on-the-disk-when-it-returns
  (with-cs-store (g before)
    (let* ((log (graph-db::commit-log g))
           (position (graph-db::commit-log-position log))
           (flushes (%lg-call-with-flushes #'identity #'%cs-commit)))
      (is (<= 1 flushes))
      (is (< position (graph-db::commit-log-position log)))
      (is (= (graph-db::commit-log-position log)
             (graph-db::commit-log-flushed log)))
      ;; The record's id is the mark.
      (is (= (%du-mark g) (graph-db::commit-log-highest-id log))))))

(test a-store-has-one-log-and-no-txn-file
  (with-cs-store (g before)
    (dotimes (i 10)
      (with-transaction () (%cs-new (format nil "n~D" i) (+ 10 i))))
    (is (null (%du-files g "txn")))
    (is (null (%du-files g "tmp")))
    (is (= 1 (length (%du-files g "vgl"))))
    ;; The fill, and the ten.
    (is (= 11 (length (%lg-ids (graph-db::commit-log g)))))))

(test a-transaction-that-only-reads-appends-nothing
  (with-cs-store (g before)
    (let* ((log (graph-db::commit-log g))
           (position (graph-db::commit-log-position log))
           (hooked 0)
           (graph-db::*after-commit-hooks*
             (list (lambda (tx) (declare (ignore tx)) (incf hooked)))))
      (is (zerop (%lg-call-with-flushes
                  #'identity
                  (lambda ()
                    (is (= 1 (with-transaction ()
                               (slot-value (%cs-find "a") 'size))))))))
      (is (= position (graph-db::commit-log-position log)))
      ;; Its hooks are called as before.
      (is (= 1 hooked)))))

(test an-open-applies-the-record-above-the-mark
  "An error in the apply leaves part of the transaction, until #10045;
the open then applies its record."
  (multiple-value-bind (outcome now then)
      (%cs-run :commit :error '(graph-db::store-view-plans 1))
    (declare (ignore now))
    (is (eq :error outcome))
    (is (equal (%du-after) then))))

(defun %du-spoil-last-record (file)
  "Turn every octet of the body of the last record of the segment FILE,
and give it the CRC that goes with that."
  (let* ((octets (%rl-octets file))
         (start 40))
    (loop for next = (+ start 8 (graph-db::%log-get octets start 8))
          while (< next (length octets))
          do (setf start next))
    (let ((body (subseq octets (+ start 21))))
      (map-into body (lambda (octet) (logxor 255 octet)) body)
      (replace octets body :start1 (+ start 21))
      (graph-db::%log-put
       octets (+ start 8) 4
       (graph-db::record-crc (graph-db::crc32c body)
                             (aref octets (+ start 12))
                             (graph-db::%log-get octets (+ start 13) 8))))
    (%lg-write octets file)))

(test an-open-applies-nothing-at-or-below-the-mark
  (%du-with-store (g path)
    (%cs-commit)
    (let ((after (%cs-state g))
          (file (first (%du-files g "vgl"))))
      (%cs-close g)
      ;; A whole record that no apply can read.
      (%du-spoil-last-record file)
      (%du-with-open (g path)
        (is (equal after (%cs-state g)))))))

(test an-older-store-is-settled-and-stamped
  (let ((after (%du-after)))
    (%du-with-store (g path)
      (is (= 4 (%du-version path)))
      (multiple-value-bind (octets place) (%cs-log-file g)
        (%cs-close g)
        ;; As an engine before the log left it, killed in a commit.
        (mapc #'delete-file (%du-files g "vgl"))
        (%du-stamp path 3)
        (%rl-write-file octets place)
        (%du-with-open (g path)
          (is (equal after (%cs-state g)))
          (is (null (%du-files g "txn"))))
        (is (= 4 (%du-version path)))
        ;; And a second open has nothing left to do.
        (let ((segments nil))
          (%du-with-open (g path)
            (is (equal after (%cs-state g)))
            (setf segments (length (%du-files g "vgl"))))
          (%du-with-open (g path)
            (is (= segments (length (%du-files g "vgl"))))))))))

(test a-store-of-an-older-format-is-left-as-it-was
  "MIGRATE-GRAPH opens its source to read it: no stamp, no log (GH #543)."
  (%du-with-store (g path)
    (%cs-close g)
    (mapc #'delete-file (%du-files g "vgl"))
    (%du-stamp path 2)
    (let* ((g (open-graph :cs-graph path :buffer-pool-size 1000
                                         :accept-versions '(2 3 4)))
           (*graph* g))
      (unwind-protect
           (progn (is (null (graph-db::commit-log g)))
                  (is (= 1 (slot-value (%cs-find "a") 'size))))
        (%cs-close g)))
    (is (= 2 (%du-version path)))
    (is (null (%du-files g "vgl")))))

(defun %du-open-master (path)
  (open-graph :cs-graph path :buffer-pool-size 1000
                             :if-not-closed :recover
                             :master-p t :replication-port 0
                             :replication-key "k"))

(test a-store-of-the-files-engine-keeps-its-files
  "A master as an engine before the commit log made it
\(*COMMITS-TO-FILES-P*): no log, and the older storage version.  A
master of today: tests/commit-feed-tests.lisp."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (g (let ((graph-db::*commits-to-files-p* t))
                (make-graph :cs-graph path :buffer-pool-size 1000
                                           :master-p t :replication-port 0
                                           :replication-key "k")))
           (*graph* g))
      (unwind-protect
           (progn
             (%cs-fill)
             (is (null (graph-db::commit-log g)))
             (is (null (%du-files g "vgl")))
             (is (= 1 (length (%du-files g "log")))))
        (%cs-close g))
      (is (= 3 (%du-version path))))))

(test a-store-opened-in-another-role-applies-its-log-first
  "The role is the open's: a plain store's record that is not applied
must not wait for the next open as a plain one."
  (let ((after (%du-after)))
    (%du-with-store (g path)
      (multiple-value-bind (octets place id) (%cs-log-file g)
        (declare (ignore place))
        (let ((directory
                (graph-db::persistent-transaction-directory g)))
          (%cs-close g)
          (let ((log (graph-db::open-commit-log directory))
                (body (copy-seq octets)))
            (graph-db::serialize-uint64
             body 0 graph-db::+tx-header-id-offset+)
            (graph-db::commit-log-append log id body
                                         (graph-db::crc32c body))
            (graph-db::close-commit-log log))))
      ;; By the files' engine, which keeps no log: it is closed again
      ;; once it is applied.
      (let* ((g (let ((graph-db::*commits-to-files-p* t))
                  (%du-open-master path)))
             (*graph* g))
        (unwind-protect
             (progn (is (equal after (%cs-state g)))
                    (is (null (graph-db::commit-log g))))
          (%cs-close g))))))

(test a-plain-store-opened-as-a-master-applies-its-log-and-keeps-it
  (let ((after (%du-after)))
    (%du-with-store (g path)
      (%cs-commit)
      (%cs-close g)
      (leave-last-commit-to-replay g)
      (let* ((g (%du-open-master path)) (*graph* g))
        (unwind-protect
             (progn (is (equal after (%cs-state g)))
                    (is (not (null (graph-db::commit-log g)))))
          (%cs-close g))))))

(defun %du-call-with-failing-log-writes (g function)
  "Call FUNCTION while nothing can be written to the log of G."
  (let ((fd (graph-db::commit-log-fd (graph-db::commit-log g))))
    (%lg-call-with-writes
     (lambda (old descriptor octets offset)
       (when (= fd descriptor)
         (error "no room"))
       (funcall old descriptor octets offset))
     function)))

(test a-refused-append-refuses-the-commit
  (%du-with-store (g path)
    (let ((before (%cs-state g)))
      (%du-call-with-failing-log-writes
       g (lambda ()
           (is (%du-signals-p 'graph-db:log-append-error #'%cs-commit))))
      (is (equal before (%cs-state g)))
      ;; And on.
      (with-transaction () (%cs-new "e" 9))
      (is (not (null (%cs-find "e"))))
      (%cs-close g)
      (%du-with-open (g path)
        (is (not (null (%cs-find "e"))))
        (is (null (%cs-find "d")))))))

(defun %du-call-with-failing-log-flushes (g function)
  "Call FUNCTION while the log of G cannot be flushed."
  (let* ((log (graph-db::commit-log g))
         (fds (list (graph-db::commit-log-flush-fd log)
                    (graph-db::commit-log-fd log))))
    (%lg-call-with-flushes (%lg-failing-flush-of (lambda () fds))
                           function)))

(test a-stopped-store-takes-no-transaction-and-still-reads
  (let ((after (%du-after)))
    (%du-with-store (g path)
      (let* ((hooked 0)
             (graph-db::*after-commit-hooks*
               (list (lambda (tx) (declare (ignore tx)) (incf hooked)))))
        (%du-call-with-failing-log-flushes
         g (lambda ()
             (handler-case (progn (%cs-commit) (fail "it returned"))
               (graph-db:commit-not-durable (c)
                 (is (eq :cs-graph (graph-db::commit-not-durable-store c)))
                 (is (= (%du-mark g)
                        (graph-db::commit-not-durable-transaction-id
                         c)))))))
        ;; It took effect, and no hook was called for it.
        (is (equal after (%cs-state g)))
        (is (zerop hooked))
        (handler-case (progn (with-transaction () (%cs-new "e" 9))
                             (fail "a transaction began"))
          (graph-db:store-not-accepting-error (c)
            (is (eq :stopped (graph-db::store-not-accepting-reason c)))))
        (is (= 1 (graph-db::with-read-snapshot (g)
                   (slot-value (%cs-find "a") 'size))))
        (is (equal after (%cs-state g)))
        (%cs-close g)
        ;; It opens again, with the commit.
        (%du-with-open (g path)
          (is (equal after (%cs-state g)))
          (with-transaction () (%cs-new "e" 9))
          (is (not (null (%cs-find "e")))))))))

(test a-store-whose-log-is-in-doubt-does-not-open
  (%du-with-store (g path)
    (%lg-call-with-flushes
     (lambda (fd) (declare (ignore fd)) (error "the disk is gone"))
     (lambda ()
       (is (%du-signals-p 'graph-db:commit-not-durable #'%cs-commit))))
    (%cs-close g)
    (is (%du-signals-p 'graph-db:log-behind-data-error
                       (lambda () (%cs-close (%cs-open :commit path)))))))

;;; --- The three levels -----------------------------------------------------

(defmacro %du-with-level-store ((g path level) &body body)
  "As %DU-WITH-STORE, for a store made with the level LEVEL."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,path (namestring ,dir))
              (,g (make-graph :cs-graph ,path :buffer-pool-size 1000
                                              :durability ,level))
              (*graph* ,g))
         (declare (ignorable ,path))
         (unwind-protect (progn (%cs-fill) ,@body)
           (when (graph-db::graph-open-p ,g)
             (ignore-errors (%cs-close ,g))))))))

(defun %du-unflushed-p (g)
  (let ((log (graph-db::commit-log g)))
    (< (graph-db::commit-log-flushed log)
       (graph-db::commit-log-position log))))

(defun %du-records (log)
  "How many records LOG's last segment holds."
  (graph-db::log-segment-records
   (first (last (graph-db::commit-log-segments log)))))

(defun %du-store-threads ()
  "The threads that flush a store's log for its relaxed commits."
  (remove-if-not (lambda (thread)
                   (search "commit log" (bt:thread-name thread)))
                 (bt:all-threads)))

(test a-strict-commit-is-flushed-before-it-is-applied
  (%du-with-store (g path)
    (let* ((log (graph-db::commit-log g))
           (seen nil)
           (graph-db::*after-apply-tx-writes-hook*
             (lambda ()
               (setf seen (list (graph-db::commit-log-flushed log)
                                (graph-db::commit-log-position log))))))
      (with-transaction (:durability :strict) (%cs-new "e" 9))
      (is (not (null seen)))
      (is (= (first seen) (second seen)))
      ;; And at the default level it is not: the flush comes after.
      (setf seen nil
            graph-db::*after-apply-tx-writes-hook*
            (lambda ()
              (setf seen (list (graph-db::commit-log-flushed log)
                               (graph-db::commit-log-position log)))))
      (with-transaction () (%cs-new "f" 10))
      (is (< (first seen) (second seen)))
      (is (not (%du-unflushed-p g))))))

(test a-strict-commit-flushes-those-before-it
  (%du-with-store (g path)
    (%tl-with ((graph-db::*log-flush-interval* 60))
      (with-transaction (:durability :relaxed) (%cs-new "e" 9))
      (with-transaction (:durability :relaxed) (%cs-new "f" 10))
      (is (%du-unflushed-p g))
      (is (= 1 (%lg-call-with-flushes
                #'identity
                (lambda ()
                  (with-transaction (:durability :strict)
                    (%cs-new "h" 11))))))
      (is (not (%du-unflushed-p g))))))

(test a-relaxed-commit-returns-unflushed
  (%du-with-store (g path)
    (%tl-with ((graph-db::*log-flush-interval* 60))
      (is (zerop (%lg-call-with-flushes
                  #'identity
                  (lambda ()
                    (with-transaction (:graph g :durability :relaxed)
                      (%cs-new "e" 9))))))
      (is (not (null (%cs-find "e"))))
      (is (%du-unflushed-p g)))))

(test a-relaxed-commit-is-flushed-in-time
  "By the log's own thread, at the default interval."
  (%du-with-store (g path)
    (dotimes (i 3)
      (with-transaction (:durability :relaxed)
        (%cs-new (format nil "r~D" i) (+ 30 i)))
      ;; Nothing else flushes it; a slow disk may take long over it.
      (is (%lg-wait-until (lambda () (not (%du-unflushed-p g))) 60)))))

(test a-store-s-level-and-a-transaction-s
  (dolist (store '(:strict :flushed :relaxed))
    (%du-with-level-store (g path store)
      (is (eq store (graph-db::graph-durability g)))
      (%tl-with ((graph-db::*log-flush-interval* 60))
        (dolist (level '(nil :strict :flushed :relaxed))
          (let ((tag (format nil "~A-~A" store level))
                (flushes 0)
                (flushed-in-the-apply nil)
                (log (graph-db::commit-log g)))
            (setf graph-db::*after-apply-tx-writes-hook*
                  (lambda ()
                    (setf flushed-in-the-apply
                          (= (graph-db::commit-log-flushed log)
                             (graph-db::commit-log-position log))))
                  flushes
                  (%lg-call-with-flushes
                   #'identity
                   (lambda ()
                     (if level
                         (with-transaction (:durability level)
                           (%cs-new tag 9))
                         (with-transaction () (%cs-new tag 9))))))
            (ecase (or level store)
              (:strict (is-true flushed-in-the-apply "~A" tag)
               (is (not (%du-unflushed-p g)) "~A" tag))
              (:flushed (is-false flushed-in-the-apply "~A" tag)
               (is (not (%du-unflushed-p g)) "~A" tag))
              (:relaxed (is-false flushed-in-the-apply "~A" tag)
               (is (zerop flushes) "~A" tag)
               (is (%du-unflushed-p g) "~A" tag)))))))))

(test an-open-takes-a-level-too
  (%du-with-store (g path)
    (is (eq :flushed (graph-db::graph-durability g)))
    (%cs-close g)
    (let* ((g (open-graph :cs-graph path :buffer-pool-size 1000
                                         :durability :relaxed))
           (*graph* g))
      (unwind-protect
           (%tl-with ((graph-db::*log-flush-interval* 60))
             (is (eq :relaxed (graph-db::graph-durability g)))
             (with-transaction () (%cs-new "e" 9))
             (is (%du-unflushed-p g)))
        (%cs-close g)))))

(test a-close-flushes-a-relaxed-commit
  (let ((threads (length (%du-store-threads))))
    (%du-with-store (g path)
      (let ((log (graph-db::commit-log g)))
        (%tl-with ((graph-db::*log-flush-interval* 60))
          (with-transaction (:durability :relaxed) (%cs-new "e" 9))
          (is (%du-unflushed-p g))
          (is (= (1+ threads) (length (%du-store-threads))))
          (is (= 1 (%lg-call-with-flushes #'identity
                                          (lambda () (%cs-close g))))))
        (is (= (graph-db::commit-log-flushed log)
               (graph-db::commit-log-position log))))
      ;; Its thread is gone.
      (is (%lg-wait-until
           (lambda () (= threads (length (%du-store-threads)))) 5))
      (%du-with-open (g path)
        (is (not (null (%cs-find "e"))))))))

(test a-flush-that-fails-under-a-strict-commit
  (let ((after (%du-after)))
    (%du-with-level-store (g path :strict)
      (let ((before (%cs-state g)))
        (%du-call-with-failing-log-flushes
         g (lambda ()
             (is (%du-signals-p 'graph-db:commit-not-durable
                                #'%cs-commit))))
        ;; Nothing of it was applied, and nobody could read it.
        (is (equal before (%cs-state g)))
        (is (%du-signals-p 'graph-db:store-not-accepting-error
                           (lambda ()
                             (with-transaction () (%cs-new "e" 9)))))
        (%cs-close g)
        ;; Its record was written again: the open applies it.
        (%du-with-open (g path)
          (is (equal after (%cs-state g))))))))

(test a-flush-that-fails-after-the-lock
  "Two commits wait for it: both are told, and both are there after."
  (%du-with-store (g path)
    (let* ((unsure 0) (lock (bt:make-lock))
           (system graph-db::*system-directory*)
           (log (graph-db::commit-log g))
           (fds (list (graph-db::commit-log-flush-fd log)
                      (graph-db::commit-log-fd log)))
           (start (%du-records log))
           (gate (bt:make-semaphore))
           (back nil))
      (%lg-call-with-flushes
       ;; The flush waits until both have appended, and then fails.
       (lambda (fd)
         (when (member fd fds)
           (bt:wait-on-semaphore gate :timeout 30)
           (error "the disk does not answer")))
       (lambda ()
         (%lg-thread
          (lambda ()
            (setf back
                  (%tl-threads
                   2 (lambda (i)
                       (let ((*graph* g)
                             (graph-db::*system-directory* system))
                         (handler-case
                             (with-transaction ()
                               (%cs-new (format nil "w~D" i) (+ 20 i)))
                           (graph-db:commit-not-durable ()
                             (bt:with-lock-held (lock)
                               (incf unsure))))))))))
         ;; Both are past the lock: their records are appended, and
         ;; one of them is in the flush.
         (is (%lg-wait-until
              (lambda () (= 2 (- (%du-records log) start)))
              10))
         (sleep 0.2)
         (bt:signal-semaphore gate)
         (is (%lg-wait-until (lambda () back) 20))))
      (is (= 2 unsure))
      (%cs-close g)
      (%du-with-open (g path)
        (is (not (null (%cs-find "w0"))))
        (is (not (null (%cs-find "w1"))))))))

(test a-level-that-is-not-one-signals
  (with-temp-directory (dir)
    (is (%du-signals-p 'error
                       (lambda ()
                         (make-graph :cs-graph (namestring dir)
                                     :buffer-pool-size 1000
                                     :durability :durable)))))
  (%du-with-store (g path)
    (is (%du-signals-p 'error
                       (lambda ()
                         (with-transaction (:durability :sometimes)
                           (%cs-new "e" 9)))))
    (is (null (%cs-find "e")))
    (%cs-close g)
    (is (%du-signals-p 'error
                       (lambda ()
                         (open-graph :cs-graph path :buffer-pool-size 1000
                                                    :durability 3))))))

(test a-level-is-its-transaction-s-alone
  "A hook's commit, made in the same dynamic extent, has its store's."
  (%du-with-store (g path)
    (%tl-with ((graph-db::*log-flush-interval* 60))
      (let ((graph-db::*after-commit-hooks*
              (list (lambda (tx)
                      (declare (ignore tx))
                      (let ((graph-db::*after-commit-hooks* '()))
                        (with-transaction () (%cs-new "hook" 12)))))))
        (with-transaction (:durability :relaxed) (%cs-new "e" 9)))
      (is (not (null (%cs-find "hook"))))
      (is (not (%du-unflushed-p g))))))

;;; --- A power loss, as far as the log goes ---------------------------------

(defun %du-records-to (file offset)
  "The ids of the whole records of the segment FILE up to the octet
OFFSET, in the file's order; and whether they end there."
  (let ((octets (%rl-octets file)) (at 40) (ids '()))
    (loop while (<= (+ at 21) offset)
          do (let* ((length (graph-db::%log-get octets at 8))
                    (end (+ at 8 length)))
               (unless (and (<= 13 length)
                            (<= end (min offset (length octets)))
                            (= (graph-db::%log-get octets (+ at 8) 4)
                               (graph-db::record-crc
                                (graph-db::crc32c octets :start (+ at 21)
                                                         :end end)
                                (aref octets (+ at 12))
                                (graph-db::%log-get octets (+ at 13) 8))))
                 (return))
               (push (graph-db::%log-get octets (+ at 13) 8) ids)
               (setf at end)))
    (values (nreverse ids) (= at offset))))

(test what-returned-is-below-the-flushed-position
  "Cut back to its flushed position at any moment, the log holds the
record of every commit that has returned at :STRICT or :FLUSHED, whole
and in order (spec, section 11.3)."
  (%du-with-store (g path)
    (let* ((log (graph-db::commit-log g))
           (file (first (%du-files g "vgl")))
           (system graph-db::*system-directory*)
           (lock (bt:make-lock))
           (returned '())
           (back nil)
           (samples 0)
           (wrong '())
           (errors '())
           (stop nil)
           (nodes (loop for i below 8
                        collect (id (with-transaction ()
                                      (%cs-new (format nil "p~D" i) 0))))))
      (flet ((write-many (i)
               (let ((*graph* g)
                     (graph-db::*system-directory* system)
                     (level (nth (mod i 3) '(:strict :flushed :relaxed)))
                     (graph-db::*after-commit-hooks*
                       ;; Called once the commit's wait is over.
                       (list (lambda (tx)
                               (unless (eq :relaxed (graph-db::tx-level tx))
                                 (bt:with-lock-held (lock)
                                   (push (graph-db::transaction-id tx)
                                         returned)))))))
                 ;; An error ends this writer, not the image.
                 (handler-case
                     (dotimes (n 60)
                       (when stop (return))
                       (with-transaction (:durability level)
                         (let ((node (copy (lookup-vertex (nth i nodes)))))
                           (setf (slot-value node 'size) n)
                           (save node))))
                   (error (c)
                     (bt:with-lock-held (lock) (push c errors))))))
             (look ()
               ;; What has returned first, then how far the log is flushed.
               (let* ((now (bt:with-lock-held (lock)
                             (copy-list returned)))
                      (offset (- (graph-db::commit-log-flushed log)
                                 (graph-db::commit-log-origin log))))
                 (multiple-value-bind (ids whole-p)
                     (%du-records-to file offset)
                   (incf samples)
                   (unless (and whole-p
                                (or (null ids) (apply #'< ids))
                                (subsetp now ids))
                     (push (list offset (length ids)
                                 (set-difference now ids))
                           wrong))))))
        (%lg-thread (lambda () (setf back (%tl-threads 8 #'write-many
                                                       :timeout 900))))
        ;; The store is not closed under its writers, whatever a look
        ;; does.
        (unwind-protect (loop until back do (look) (sleep 0.002))
          (setf stop t)
          (%lg-wait-until (lambda () back) 900))
        (look))
      (is (null wrong) "~D of ~D looks: ~S" (length wrong) samples
          (first wrong))
      (is (null errors) "~A" (first errors))
      (is (<= 20 samples))
      ;; Six of the eight threads, 60 commits each.
      (is (= 360 (length returned)))
      (is (= 1 (length (%du-files g "vgl")))))))

;;; --- From the review of the branch (GH #10077) -----------------------------

(test an-error-in-the-apply-stops-the-store
  "Its record is in the log and the mark is below it: a later commit, or
a transaction that only read, would put the mark past it, and no open
would ever finish it.  So nothing more is committed until the store is
closed and opened (the rest of a stop is GH #10045's)."
  (let ((after (%du-after)))
    (%du-with-store (g path)
      (let ((reader nil) (began (bt:make-semaphore))
            (go-on (bt:make-semaphore)) (outcome nil)
            (system graph-db::*system-directory*))
        ;; A transaction that is under way when the store stops.
        (setf reader
              (%lg-thread
               (lambda ()
                 (let ((*graph* g) (graph-db::*system-directory* system))
                   (setf outcome
                         (handler-case
                             (with-transaction ()
                               (bt:signal-semaphore began)
                               (bt:wait-on-semaphore go-on :timeout 30)
                               (slot-value (%cs-find "a") 'size))
                           (graph-db:store-not-accepting-error (c)
                             (graph-db::store-not-accepting-reason c))))))))
        (is-true (bt:wait-on-semaphore began :timeout 30))
        (setf graph-db::*after-apply-tx-writes-hook*
              (lambda () (error 'cs-error)))
        (is (%du-signals-p 'cs-error #'%cs-commit))
        (let ((mark (%du-mark g)))
          (is (< mark (graph-db::commit-log-highest-id
                       (graph-db::commit-log g))))
          (is (%du-signals-p 'graph-db:store-not-accepting-error
                             (lambda ()
                               (with-transaction () (%cs-new "e" 9)))))
          (bt:signal-semaphore go-on)
          (is (%lg-wait-until (lambda () outcome)))
          (is (eq :stopped outcome))
          ;; A detach or a shadow's window puts ACCEPTING-P back: the
          ;; store stays stopped all the same.
          (graph-db::%set-accepting-p (graph-db::transaction-manager g) t)
          (is (%du-signals-p 'graph-db:store-not-accepting-error
                             (lambda ()
                               (with-transaction ()
                                 (slot-value (%cs-find "a") 'size)))))
          (is (= mark (%du-mark g)))
          ;; Reads without a transaction go on.
          (is (= 1 (graph-db::with-read-snapshot (g)
                     (slot-value (%cs-find "a") 'size)))))
        (%cs-close g)
        (%du-with-open (g path)
          (is (equal after (%cs-state g))))))))

(def-vertex du-other () ((n :type integer)) :du-other-graph)

(test one-stopped-store-leaves-another-alone
  (with-temp-directory (dir)
    (let ((other (make-graph :du-other-graph (namestring dir)
                             :buffer-pool-size 1000)))
      (unwind-protect
           (%du-with-store (g path)
             (%du-call-with-failing-log-flushes
              g (lambda ()
                  (is (%du-signals-p 'graph-db:commit-not-durable
                                     #'%cs-commit))))
             (is (%du-signals-p 'graph-db:store-not-accepting-error
                                (lambda ()
                                  (with-transaction () (%cs-new "e" 9)))))
             (finishes (with-transaction (:graph other)
                         (make-du-other :n 1)))
             (is (null (graph-db::commit-log-stopped-p
                        (graph-db::commit-log other)))))
        (let ((*graph* other)) (close-graph other :snapshot-p nil))))))

(test a-store-whose-log-is-in-doubt-says-so-at-every-open
  "And before the open has touched the store: the next one is not told
that the store was not closed."
  (%du-with-store (g path)
    (%lg-call-with-flushes
     (lambda (fd) (declare (ignore fd)) (error "the disk is gone"))
     (lambda ()
       (is (%du-signals-p 'graph-db:commit-not-durable #'%cs-commit))))
    (%cs-close g)
    (dotimes (i 2)
      (is (%du-signals-p 'graph-db:log-behind-data-error
                         (lambda ()
                           (%cs-close
                            (open-graph :cs-graph path
                                        :buffer-pool-size 1000))))))
    (is (graph-db:store-closed-cleanly-p path))))

(test no-level-is-the-store-s
  (%du-with-level-store (g path :relaxed)
    (%tl-with ((graph-db::*log-flush-interval* 60))
      (let ((level nil))
        (with-transaction (:durability level) (%cs-new "e" 9))
        (is (%du-unflushed-p g))))))

;;; --- What the coverage of the branch showed no test ran (GH #601) ---------

(test which-stores-keep-a-commit-log
  (with-temp-directory (dir)
    (dolist (role '(:commit :peer :files :memory))
      (let ((g (%cs-make role (format nil "~A~(~A~)/" dir role))))
        (unwind-protect
             (progn
               ;; Every store, a memory graph too since GH #10079,
               ;; but one made as an engine before the log made it.
               (is (eq (not (eq role :files))
                       (not (null (graph-db::uses-commit-log-p g))))
                   "~A" role)
               (is (eq (not (eq role :files))
                       (not (null (graph-db::commit-log g))))
                   "~A" role))
          (%cs-close g))))))

(test a-record-above-the-mark-that-cannot-be-read-refuses-the-open
  "Its CRC is right and its body is no transaction: nothing is applied,
and the open says so."
  (%du-with-store (g path)
    (%cs-commit)
    (let ((file (first (%du-files g "vgl"))))
      (%cs-close g)
      (%du-spoil-last-record file)
      (leave-last-commit-to-replay g)
      (is (%du-signals-p 'error
                         (lambda ()
                           (%cs-close
                            (open-graph :cs-graph path
                                        :buffer-pool-size 1000
                                        :if-not-closed :recover))))))))

(test with-transaction-refuses-a-spec-it-does-not-know
  (flet ((refused-p (spec)
           (handler-case
               (progn (macroexpand-1 `(with-transaction ,spec t)) nil)
             (error () t))))
    (is (refused-p '(:graph)))
    (is (refused-p '(:durability)))
    (is (refused-p '(:graph nil)))
    (is (refused-p '(:graph g :graph h)))
    (is (refused-p '(:level :strict)))
    (is (refused-p '(a b)))
    (is (not (refused-p '(:graph g))))
    (is (not (refused-p '(:durability :strict :graph g))))
    (is (not (refused-p '((transaction-manager g)))))))

;;; --- The size of its log that a store keeps (GH #10080) -------------------

(test a-keep-size-is-checked
  "Octets, or NIL for every segment: anything else is refused before
anything is made."
  (dolist (size '(-1 :all 2.5))
    (with-temp-directory (dir)
      (flet ((refused-p (function &rest arguments)
               (and (handler-case
                        (progn (apply function :cs-graph (namestring dir)
                                      :log-keep-size size arguments)
                               nil)
                      (error (c)
                        (search "size to keep" (princ-to-string c))))
                    (null (uiop:directory-files dir))
                    (null (uiop:subdirectories dir)))))
        (is-true (refused-p #'make-graph :buffer-pool-size 1000) "~S" size)
        (is-true (refused-p #'open-graph :buffer-pool-size 1000) "~S" size)
        (is-true (refused-p #'graph-db::make-memory-graph) "~S" size)
        (is-true (refused-p #'graph-db::open-memory-graph) "~S" size))))
  ;; And what is taken is what the store goes by.
  (dolist (size '(0 4096 nil))
    (with-temp-directory (dir)
      (let ((g (make-graph :cs-graph (namestring dir)
                           :buffer-pool-size 1000 :log-keep-size size)))
        (unwind-protect
             (is (eql size (graph-db::graph-log-keep-size g)))
          (%cs-close g))))))
