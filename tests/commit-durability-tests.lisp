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

(test a-master-keeps-its-files
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (g (make-graph :cs-graph path :buffer-pool-size 1000
                                         :master-p t :replication-port 0
                                         :replication-key "k"))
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
      (let* ((g (%du-open-master path)) (*graph* g))
        (unwind-protect
             (progn (is (equal after (%cs-state g)))
                    (is (null (graph-db::commit-log g))))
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
