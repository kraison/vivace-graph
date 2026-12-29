;;;; tests/memory-log-tests.lisp -- a memory graph's journal is the commit
;;;; log (GH #10079): its open from an image and the log, its levels, its
;;;; checkpoint.  docs/superpowers/specs/
;;;; 2026-12-24-durable-commit-log-design.md, section 8; the rules are
;;;; docs/tla/Commit.tla's.
;;;;
;;;; The schema is memory-graph-tests' (M-PERSON, M-WIDGET), and for a
;;;; peer peer-unique-tests' (PU-USER, with peer-recovery-tests' %PK-).

(in-package #:graph-db/test)

(def-suite memory-log-suite
  :description "A memory graph on the commit log."
  :in graph-db-suite)

(in-suite memory-log-suite)

(defvar *ml-copies* '()
  "The copies %ML-CRASH made in this %ML-WITH-STORE.")

(defmacro %ml-with-store ((loc) &body body)
  "BODY with LOC the name of a scratch directory for a store; that and
every copy %ML-CRASH makes go at the end."
  (let ((dir (gensym "DIR")))
    `(let ((*ml-copies* '()))
       (reset-mem-view-registry)
       (with-temp-directory (,dir)
         (let ((,loc (namestring ,dir)))
           (unwind-protect (progn ,@body)
             (dolist (copy *ml-copies*)
               (ignore-errors (%delete-temp-directory copy)))
             (collect-garbage)))))))

(defmacro %ml-with-graph ((g form) &body body)
  "BODY with G and *GRAPH* the store FORM gives, closed without a
checkpoint at the end if BODY left it open."
  `(let* ((,g ,form) (*graph* ,g))
     (unwind-protect (progn ,@body)
       (when (graph-db::graph-open-p ,g)
         (close-graph ,g :snapshot-p nil)))))

(defun %ml-make (loc &rest keys)
  (apply #'graph-db::make-memory-graph *mem-test-graph-name* loc keys))

(defun %ml-open (loc &rest keys)
  (apply #'graph-db::open-memory-graph *mem-test-graph-name* loc keys))

(defun %ml-crash (g)
  "=> the name of a copy of G's directory as it is now: what a kill of
the process at this moment leaves."
  (let ((copy (make-temp-directory)))
    (push copy *ml-copies*)
    (graph-db::%copy-directory-tree (graph-db::location g) copy)
    (namestring copy)))

(defun %ml-person (name)
  (with-transaction () (id (make-m-person :name name :age 1))))

(defun %ml-rename (id name)
  (with-transaction ()
    (let ((copy (copy (lookup-vertex id))))
      (setf (slot-value copy 'name) name)
      (save copy))))

(defun %ml-files (loc pattern)
  (sort (mapcar #'file-namestring
                (directory (merge-pathnames pattern loc)))
        #'string<))

(defun %ml-segments (loc) (%ml-files loc "tx/log-*.vgl"))
(defun %ml-txn-files (loc) (%ml-files loc "tx/*.txn"))

(defun %ml-ids (g)
  "The ids of the records of G's commit log."
  (%lg-ids (graph-db::commit-log g)))

(defun %ml-by-name (g)
  (map-view (lambda (k id v) (declare (ignore id v)) k)
            'm-person 'ml-by-name :graph g :collect-p t))

(defun %ml-define-view ()
  (def-view ml-by-name :lessp (m-person :graph-db-memory-test)
    (:map (lambda (p) (yield (slot-value p 'name) nil)))))

;;; --- The commit -----------------------------------------------------------

(test a-memory-graph-commits-to-its-log
  (%ml-with-store (loc)
    (%ml-with-graph (g (%ml-make loc))
      (%ml-person "a")
      (is (= 1 (length (%ml-segments loc))))
      (is (null (%ml-txn-files loc)))
      (is (= 1 (length (%ml-ids g)))))))

;;; --- The open -------------------------------------------------------------

(defun %ml-check-killed (lazy image-p)
  "Commits, a checkpoint with IMAGE-P, more commits, a kill: the open has
them all, by its tables, a view and a unique index."
  (%ml-with-store (loc)
    (let ((copy nil))
      (%ml-with-graph (g (%ml-make loc :lazy lazy))
        (%ml-define-view)
        (let ((a (%ml-person "a")))
          (%ml-person "b")
          (with-transaction () (make-m-widget :sku "w1"))
          (when image-p
            (graph-db::checkpoint-memory-graph g))
          (%ml-person "c")
          (%ml-rename a "a2")
          (with-transaction () (make-m-widget :sku "w2")))
        (setf copy (%ml-crash g)))
      (%ml-with-graph (g (%ml-open copy :lazy lazy))
        (is (equal '("a2" "b" "c") (%m-names g))
            "lazy ~A, image ~A" lazy image-p)
        (is (equal '("a2" "b" "c") (%ml-by-name g))
            "the view, lazy ~A, image ~A" lazy image-p)
        (dolist (sku '("w1" "w2"))
          (is-true (unique-lookup g 'm-widget 'sku sku)
                   "~A, lazy ~A, image ~A" sku lazy image-p))))))

(test a-killed-memory-graph-opens-from-its-image-and-log
  (dolist (lazy '(nil t))
    (dolist (image-p '(t nil))
      (%ml-check-killed lazy image-p))))

(defun %ml-make-peer (path role &rest keys)
  "A memory peer of this engine: %PK-MAKE's is the files' engine's."
  (apply #'graph-db::make-memory-graph *pu-graph-name* path
         (append keys (%pk-role role))))

(defun %ml-open-peer (path role &rest keys)
  (apply #'graph-db::open-memory-graph *pu-graph-name* path
         (append keys (%pk-role role))))

(defun %ml-check-killed-peer (role)
  (%rl-with-store (path)
    (let ((*ml-copies* '()) (copy nil) (feed nil))
      (unwind-protect
           (progn
             (%rl-with-graph (g (%ml-make-peer path role))
               (is-true (graph-db::commit-log g))
               (%pk-commit "one")
               (%pk-commit "two")
               (graph-db::checkpoint-memory-graph g)
               (%pk-commit "three")
               (%pk-commit "four")
               (setf feed (%pk-feed g)
                     copy (%ml-crash g)))
             (is (= 4 (length feed)) "~A" role)
             (%rl-with-graph (g (%ml-open-peer copy role))
               (is (equal '("four" "one" "three" "two") (%pk-codes g))
                   "~A" role)
               (is (equalp feed (%pk-feed g))
                   "~A: an op keeps its identity" role)
               (is (every (lambda (op)
                            (graph-db::op-applied-p g (second op)))
                          feed)
                   "~A: each op is known when it comes back" role)
               ;; And the stamps of its fields, by a later edit's.
               (%pk-commit "five")
               (is (apply #'< (mapcar #'fourth (%pk-feed g))) "~A" role)))
        (dolist (c *ml-copies*)
          (ignore-errors (%delete-temp-directory c)))))))

(test a-killed-memory-peer-opens-from-its-image-and-log
  (%ml-check-killed-peer :hub)
  (%ml-check-killed-peer :device))

(test the-open-goes-by-the-image
  "Not by the mark: its file outlives the process, the nodes do not."
  (%ml-with-store (loc)
    (let ((copy nil) (last nil))
      (%ml-with-graph (g (%ml-make loc))
        (%ml-person "a")
        (graph-db::checkpoint-memory-graph g)
        (%ml-person "b")
        (%ml-person "c")
        (setf last (graph-db::load-highest-transaction-id g)
              copy (%ml-crash g))
        (is (< (graph-db::image-position g) last)))
      (%ml-with-graph (g (%ml-open copy))
        (is (= last (graph-db::load-highest-transaction-id g)))
        (is (equal '("a" "b" "c") (%m-names g)))))))

(defun %ml-check-mark-raised (clock-p)
  "An image, no log, and a mark below the image: what a power loss can
leave.  The next commit's id is above the image's position, so an open
after it applies it."
  (%ml-with-store (loc)
    (let ((keys (if clock-p '() '(:system-clock nil)))
          (position nil) (copy nil))
      (%ml-with-graph (g (apply #'%ml-make loc keys))
        (%ml-person "a")
        (%ml-person "b")
        (close-graph g)
        (setf position (graph-db::image-position g)))
      (is (plusp position))
      (with-open-file (out (merge-pathnames "transaction-id.dat" loc)
                           :direction :output :if-exists :supersede
                           :element-type '(unsigned-byte 8))
        (write-sequence (graph-db::make-byte-vector 8) out))
      (graph-db::delete-commit-log-segments (merge-pathnames "tx/" loc))
      (%ml-with-graph (g (apply #'%ml-open loc keys))
        (is (= position (graph-db::image-position g)))
        (%ml-person "late")
        (is (< position (first (last (%ml-ids g))))
            "clock ~A" clock-p)
        (setf copy (%ml-crash g)))
      (%ml-with-graph (g (apply #'%ml-open copy keys))
        (is (equal '("a" "b" "late") (%m-names g)) "clock ~A" clock-p)))))

(test an-open-raises-the-mark
  (%ml-check-mark-raised nil)
  (%ml-check-mark-raised t))

(test a-close-without-its-checkpoint-keeps-the-log
  "Segments go by the image on the disk, not by what was applied."
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-store (loc)
      (let ((names (loop for i from 1 to 6 collect (format nil "n~D" i))))
        (%ml-with-graph (g (%ml-make loc))
          (mapc #'%ml-person names))
        (is (< 2 (length (%ml-segments loc))))
        (dotimes (round 10)
          (%ml-with-graph (g (%ml-open loc))
            (is (equal names (%m-names g)) "round ~D" round)))
        ;; No pile of segments without a record.
        (let ((sizes (mapcar (lambda (name)
                               (%lg-size (merge-pathnames
                                          (format nil "tx/~A" name) loc)))
                             (%ml-segments loc))))
          (is (every (lambda (size) (< 40 size)) (butlast sizes))
              "~A" sizes))))))

;;; --- A store that an engine before the log wrote --------------------------

(defun %ml-make-older (loc)
  (let ((graph-db::*commits-to-files-p* t))
    (%ml-make loc)))

(test an-older-engines-memory-graph-opens
  (%ml-with-store (loc)
    (let ((copy nil))
      (%ml-with-graph (g (%ml-make-older loc))
        (%ml-person "a")
        (graph-db::checkpoint-memory-graph g)
        (%ml-person "b")
        (%ml-person "c")
        (is (= 2 (length (%ml-txn-files loc))))
        (is (null (%ml-segments loc)))
        (setf copy (%ml-crash g)))
      ;; This engine: the files once, then a log.
      (%ml-with-graph (g (%ml-open copy))
        (is (equal '("a" "b" "c") (%m-names g)))
        (is-true (graph-db::commit-log g))
        (%ml-person "d")
        (is (= 1 (length (%ml-ids g))))
        (is (= 2 (length (%ml-txn-files copy))))
        (setf copy (%ml-crash g)))
      (%ml-with-graph (g (%ml-open copy))
        (is (equal '("a" "b" "c" "d") (%m-names g)))
        ;; The next image takes the files' place.
        (graph-db::checkpoint-memory-graph g)
        (is (null (%ml-txn-files copy)))
        (setf copy (%ml-crash g)))
      (%ml-with-graph (g (%ml-open copy))
        (is (equal '("a" "b" "c" "d") (%m-names g)))))))

(test an-older-file-below-the-image-is-not-replayed
  "A file that a kill left behind a newer image: GH #10027's shape."
  (%ml-with-store (loc)
    (let ((kept (merge-pathnames "kept.txn" loc))
          (file nil) (id nil))
      (%ml-with-graph (g (%ml-make-older loc))
        (setf id (%ml-person "v0"))
        (graph-db::checkpoint-memory-graph g)
        (%ml-rename id "v1")
        (setf file (first (graph-db::transaction-files g)))
        (uiop:copy-file file kept))
      (%ml-with-graph (g (%ml-open loc))
        (is (equal '("v1") (%m-names g)))
        (%ml-rename id "v5")
        (graph-db::checkpoint-memory-graph g)
        (is (null (%ml-txn-files loc))))
      ;; As if the kill had come before the file was deleted.
      (uiop:copy-file kept file)
      (%ml-with-graph (g (%ml-open loc))
        (is (equal '("v5") (%m-names g)))))))

;;; --- A device's pull ------------------------------------------------------

(test a-pull-stays-pending-after-a-kill
  "What a device pulled has no record: the log's replay does not bring it
back, and the pull's marker still says so."
  (%rl-with-store (path)
    (let ((*ml-copies* '()) (copy nil))
      (unwind-protect
           (progn
             (%rl-with-graph (g (%ml-make-peer path :device))
               (%pk-commit "mine")
               (graph-db::note-peer-pull-pending g)
               (setf copy (%ml-crash g)))
             (%rl-with-graph (g (%ml-open-peer copy :device))
               (is (equal '("mine") (%pk-codes g)))
               (is-true (probe-file
                         (graph-db::peer-resync-needed-file g)))))
        (dolist (c *ml-copies*)
          (ignore-errors (%delete-temp-directory c)))))))

;;; --- The levels -----------------------------------------------------------

(defun %ml-waits-and-flushes (thunk)
  "Call THUNK.  => how often it waited for a flush of the log, and how
often it flushed the log itself."
  (let ((waits 0) (flushes 0))
    (%af-call-swapping
     'graph-db::commit-log-await
     (lambda (old)
       (lambda (&rest arguments) (incf waits) (apply old arguments)))
     (lambda ()
       (%af-call-swapping
        'graph-db::commit-log-flush
        (lambda (old)
          (lambda (&rest arguments) (incf flushes) (apply old arguments)))
        thunk)))
    (values waits flushes)))

(defun %ml-check-level (opener level waits-p flushes)
  (%ml-with-store (loc)
    (when (eq opener '%ml-open)
      (close-graph (%ml-make loc)))
    (%ml-with-graph (g (apply opener loc
                              (and level (list :durability level))))
      (is (eq (or level :flushed) (graph-db::graph-durability g)))
      (multiple-value-bind (waited flushed)
          (%ml-waits-and-flushes (lambda () (%ml-person "a")))
        (is (eq waits-p (plusp waited)) "~A ~A waits" opener level)
        (is (= flushes flushed) "~A ~A flushes" opener level)))))

(test a-memory-graph-takes-a-level
  (dolist (opener '(%ml-make %ml-open))
    (%ml-check-level opener nil t 0)
    (%ml-check-level opener :flushed t 0)
    (%ml-check-level opener :relaxed nil 0)
    ;; Its flush under the lock, before the apply.
    (%ml-check-level opener :strict t 1)
    (%ml-with-store (loc)
      (when (eq opener '%ml-open)
        (close-graph (%ml-make loc)))
      (signals error (funcall opener loc :durability :sometimes)))))
