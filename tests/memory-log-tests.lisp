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
        ;; Its first open wrote an image that an older engine refuses,
        ;; and that took the files' place (GH #10080).
        (is (null (%ml-txn-files copy)))
        (is-true (graph-db::image-stamped-p
                  (graph-db::memory-image-file copy)))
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

(defmacro %ml-with-peer-store ((path) &body body)
  "BODY with PATH a scratch directory's name; every copy %ML-CRASH makes
goes at the end."
  `(%rl-with-store (,path)
     (let ((*ml-copies* '()))
       (unwind-protect (progn ,@body)
         (dolist (copy *ml-copies*)
           (ignore-errors (%delete-temp-directory copy)))))))

(defun %ml-titles (g)
  (sort (map-vertices (lambda (v) (slot-value v 'title)) g
                      :collect-p t :vertex-type 'pv-doc)
        #'string<))

(test a-pull-stays-pending-after-a-kill
  "What a device pulled has no record: the log's replay brings back its
own op and not the pulled node, and the device knows that a pull is
lost.  The schema and the device are peer-compact-tests'."
  (%ml-with-peer-store (path)
    (let ((copy nil) (pulled nil))
      (%rl-with-graph (g (pcd-memory-device #'graph-db::make-memory-graph
                                            path))
        (is-true (graph-db::commit-log g))
        (setf pulled (pv-ship g (gen-id) (pv-data "pulled" 0.25 0.75)))
        (with-transaction () (make-pv-doc :title "mine"))
        (is (equal '("mine" "pulled") (%ml-titles g)))
        (is (= 1 (length (%ml-ids g))) "the pull has no record")
        (setf copy (%ml-crash g)))
      (%rl-with-graph (g (pcd-memory-device #'graph-db::open-memory-graph
                                            copy))
        (is (equal '("mine") (%ml-titles g)))
        (is (null (lookup-vertex pulled)))
        (is-true (probe-file (graph-db::peer-resync-needed-file g)))))))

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

;;; --- The checkpoint -------------------------------------------------------
;;; Its order is %WRITE-MEMORY-CHECKPOINT's: the flush, the image, a
;;; device's marker, an older engine's files, a new segment, the retiring.

(defun %ml-call-at (name during thunk)
  "Call THUNK while each call of the engine's NAME first calls DURING."
  (%af-call-swapping
   name
   (lambda (old)
     (lambda (&rest arguments)
       (funcall during)
       (apply old arguments)))
   thunk))

(defmacro %ml-with-slow-flusher (&body body)
  "BODY while no thread of a store flushes for a :RELAXED commit."
  `(%tl-with ((graph-db::*log-flush-interval* 300))
     ,@body))

(defun %ml-flushed-p (g)
  (let ((log (graph-db::commit-log g)))
    (= (graph-db::commit-log-flushed log)
       (graph-db::commit-log-appended log))))

(test a-checkpoint-flushes-first
  "Or its image holds a commit that a power loss takes from the log."
  (%ml-with-slow-flusher
    (%ml-with-store (loc)
      (%ml-with-graph (g (%ml-make loc :durability :relaxed))
        (%ml-person "a")
        (is (not (%ml-flushed-p g)))
        (let ((seen :not-called))
          (%ml-call-at 'graph-db::write-memory-image
                       (lambda () (setf seen (%ml-flushed-p g)))
                       (lambda () (graph-db::checkpoint-memory-graph g)))
          (is (eq t seen)))))))

(defun %ml-feed-ids (g upto)
  (let ((ids '()))
    (graph-db::map-peer-ops
     (lambda (meta header writes)
       (declare (ignore meta writes))
       (push (graph-db::transaction-id (%sv-header header)) ids))
     g :upto upto)
    (nreverse ids)))

(test an-image-holds-nothing-the-log-lacks
  "At every image of a :RELAXED hub that four threads commit to, what
may leave the process is all that was committed."
  (%rl-with-store (path)
    (let ((images 0) (behind 0) (done nil))
      (%rl-with-graph (g (%ml-make-peer path :hub :durability :relaxed))
        (%ml-call-at
         'graph-db::write-memory-image
         (lambda ()
           (incf images)
           (unless (equal (%ml-feed-ids g nil) (%ml-feed-ids g :appended))
             (incf behind)))
         (lambda ()
           (let ((writers
                   (loop for w below 4
                         collect
                         (let ((w w))
                           (%lg-thread
                            (lambda ()
                              (let ((*graph* g))
                                (dotimes (i 50)
                                  (%pk-commit
                                   (format nil "c~D-~D" w i)))))))))
                 (checkpointer
                   (%lg-thread
                    (lambda ()
                      (loop until done
                            do (graph-db::checkpoint-memory-graph g))))))
             (mapc #'bt:join-thread writers)
             (setf done t)
             (bt:join-thread checkpointer))))
        (is (null *lg-thread-error*))
        (is (plusp images))
        (is (zerop behind))
        (is (= 200 (length (%pk-codes g))))))))

(test a-checkpoint-leaves-one-segment
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-store (loc)
      (let ((copy nil))
        (%ml-with-graph (g (%ml-make loc))
          (mapc #'%ml-person '("a" "b" "c" "d"))
          (is (< 1 (length (%ml-segments loc))))
          (graph-db::checkpoint-memory-graph g)
          (is (= 1 (length (%ml-segments loc))))
          (is (null (%ml-ids g)))
          (%ml-person "e")
          (setf copy (%ml-crash g)))
        (%ml-with-graph (g (%ml-open copy))
          (is (equal '("a" "b" "c" "d" "e") (%m-names g))))))))

(test a-peer-keeps-its-segments
  "A hub that is told to keep every segment: its checkpoint begins
none, and lets none go (GH #10080 for the others)."
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%rl-with-store (path)
      (%rl-with-graph (g (%ml-make-peer path :hub :log-keep-size nil))
        (mapc #'%pk-commit '("one" "two" "three"))
        (let ((segments (%ml-segments path))
              (feed (%pk-feed g)))
          (is (< 2 (length segments)))
          (graph-db::checkpoint-memory-graph g)
          (is (equal segments (%ml-segments path)))
          (is (equalp feed (%pk-feed g))))))))

(defparameter *ml-checkpoint-steps*
  '(graph-db::commit-log-flush graph-db::write-memory-image
    graph-db::%rename-file graph-db::clear-memory-journal
    graph-db::%delete-journal-file graph-db::commit-log-begin-segment
    graph-db::commit-log-retire graph-db::%delete-file)
  "What a checkpoint calls, in its order: a kill may come before each.")

(defun %ml-crashes-of-a-checkpoint (g)
  "Checkpoint G.  => for each call of a step, the step and a copy of the
store as a kill before that call leaves it."
  (let ((crashes '()))
    (labels ((nest (steps)
               (if (null steps)
                   (graph-db::checkpoint-memory-graph g)
                   (%ml-call-at
                    (first steps)
                    (lambda ()
                      (push (cons (first steps) (%ml-crash g)) crashes))
                    (lambda () (nest (rest steps)))))))
      (nest *ml-checkpoint-steps*))
    (nreverse crashes)))

(defun %ml-check-checkpoint-crashes (maker image-p)
  "A store by MAKER with five commits, the first in an image if IMAGE-P,
then a checkpoint: a kill before each of its steps leaves a store that
opens with all five.  => the steps."
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-store (loc)
      (let ((crashes nil) (names '("a" "b" "c" "d" "e")))
        (%ml-with-graph (g (funcall maker loc))
          (%ml-person "a")
          (when image-p
            (graph-db::checkpoint-memory-graph g))
          (mapc #'%ml-person (rest names))
          (setf crashes (%ml-crashes-of-a-checkpoint g)))
        (loop for (step . copy) in crashes
              do (%ml-with-graph (g (%ml-open copy))
                   (is (equal names (%m-names g)) "before ~A" step)))
        (mapcar #'car crashes)))))

(test a-crash-at-each-step-of-a-checkpoint
  (let ((steps (%ml-check-checkpoint-crashes #'%ml-make t)))
    ;; Every step but an older engine's files was passed, and more than
    ;; one segment was deleted.
    (dolist (step (remove 'graph-db::%delete-journal-file
                          *ml-checkpoint-steps*))
      (is (member step steps) "~A" step))
    (is (< 1 (count 'graph-db::%delete-file steps)))))

(test a-crash-at-each-step-of-an-older-store-s-first-open
  "Its .txn files are older than the image that takes their place, and
that image is written by its first open under this engine (GH #10080):
a kill before each step of that open leaves a store that opens with
every commit."
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-store (loc)
      (let ((crashes '()) (names '("a" "b" "c")))
        (%ml-with-graph (g (%ml-make-older loc))
          (mapc #'%ml-person names))
        (is (= 3 (length (%ml-txn-files loc))))
        (labels ((crash ()
                   (let ((copy (make-temp-directory)))
                     (push copy *ml-copies*)
                     (graph-db::%copy-directory-tree loc copy)
                     (namestring copy)))
                 (nest (steps)
                   (if (null steps)
                       (close-graph (%ml-open loc) :snapshot-p nil)
                       (%ml-call-at
                        (first steps)
                        (lambda ()
                          (push (cons (first steps) (crash)) crashes))
                        (lambda () (nest (rest steps)))))))
          (nest *ml-checkpoint-steps*))
        (is (null (%ml-txn-files loc)))
        (loop for (step . copy) in crashes
              do (%ml-with-graph (g (%ml-open copy))
                   (is (equal names (%m-names g)) "before ~A" step)))
        (let ((steps (mapcar #'car crashes)))
          (is (member 'graph-db::write-memory-image steps))
          (is (member 'graph-db::%delete-journal-file steps)))))))

(defun %ml-image-octets (loc)
  (%m-octets (merge-pathnames "graph.img" loc)))

(defun %ml-commit-that-stops (name)
  "A commit of a person NAME whose apply fails after its writes: its
store stops.  => true when the commit signalled."
  (let ((graph-db::*after-apply-tx-writes-hook*
          (lambda () (error "the apply fails"))))
    (handler-case (progn (%ml-person name) nil)
      (error () t))))

(test a-stopped-store-writes-no-image
  "Part of a commit may be in its tables: the next open applies the
record whole, over the image as it was."
  (%ml-with-store (loc)
    (%ml-with-graph (g (%ml-make loc))
      (%ml-person "a")
      (graph-db::checkpoint-memory-graph g)
      (let ((image (%ml-image-octets loc)))
        (is-true (%ml-commit-that-stops "b"))
        (is-true (graph-db::store-stopped g))
        (signals graph-db:store-not-accepting-error
          (graph-db::checkpoint-memory-graph g))
        (is (equalp image (%ml-image-octets loc)))
        (close-graph g)
        (is (equalp image (%ml-image-octets loc)))))
    (%ml-with-graph (g (%ml-open loc))
      (is (equal '("a" "b") (%m-names g))))))

(test a-flush-that-fails-writes-no-image
  (%ml-with-slow-flusher
    (%ml-with-store (loc)
      (%ml-with-graph (g (%ml-make loc :durability :relaxed))
        ;; The image of its make, which holds nothing (GH #10080).
        (let ((image (%ml-image-octets loc)))
          (%ml-person "a")
          (%du-call-with-failing-log-flushes
           g (lambda ()
               (signals graph-db:commit-not-durable
                 (graph-db::checkpoint-memory-graph g))))
          (is (equalp image (%ml-image-octets loc))))
        (is-true (graph-db::store-stopped g))))))

(test an-image-that-cannot-be-written-leaves-the-old-one-and-the-log
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-store (loc)
      (let ((copy nil))
        (%ml-with-graph (g (%ml-make loc))
          (%ml-person "a")
          (graph-db::checkpoint-memory-graph g)
          (mapc #'%ml-person '("b" "c" "d"))
          (let ((image (%ml-image-octets loc))
                (segments (%ml-segments loc))
                (position (graph-db::image-position g)))
            (%m-call-with-failing
             'graph-db::write-memory-image
             (lambda ()
               (signals error (graph-db::checkpoint-memory-graph g))))
            (is (equalp image (%ml-image-octets loc)))
            (is (equal segments (%ml-segments loc)))
            (is (= position (graph-db::image-position g))))
          ;; The store goes on.
          (%ml-person "e")
          (setf copy (%ml-crash g)))
        (%ml-with-graph (g (%ml-open copy))
          (is (equal '("a" "b" "c" "d" "e") (%m-names g))))))))

(test a-checkpoint-beside-waiting-commits
  "Four writers at :FLUSHED and a thread that checkpoints: every commit
returns, and none is lost to a segment that went."
  (%ml-with-store (loc)
    (let ((copy nil) (done nil) (checkpoints 0))
      (%ml-with-graph (g (%ml-make loc))
        (let ((writers
                (loop for w below 4
                      collect
                      (let ((w w))
                        (%lg-thread
                         (lambda ()
                           (let ((*graph* g))
                             (dotimes (i 50)
                               (%ml-person (format nil "p~D-~2,'0D"
                                                   w i)))))))))
              (checkpointer
                (%lg-thread
                 (lambda ()
                   (loop until done
                         do (graph-db::checkpoint-memory-graph g)
                            (incf checkpoints))))))
          (mapc #'bt:join-thread writers)
          (setf done t)
          (bt:join-thread checkpointer))
        (is (null *lg-thread-error*))
        (is (plusp checkpoints))
        (is (= 200 (length (%m-names g))))
        (%ml-person "last")
        (setf copy (%ml-crash g)))
      (%ml-with-graph (g (%ml-open copy))
        (is (= 201 (length (%m-names g))))))))

;;; --- A fault in the apply --------------------------------------------------
;;; The roles and the faults are commit-steps-tests'; a kill at every
;;; step is tests/commit-kill.sh's, with CK_ROLE=memory and its two peers.

(test an-error-in-a-memory-graph-s-apply-is-finished-by-its-open
  "As on disk (docs/commit-steps.md, step 8): the record is in the log, the
store stops, and the next open applies it whole.  Before the append an
error changes nothing.  GH #10045 is to answer \"done\" for the first."
  (dolist (role '(:memory :memory-hub :memory-device))
    (is (null (%cs-broken :error :role role
                                 :steps '((graph-db::commit-log-append 1))))
        "~A" role)
    (let ((entries (%cs-broken :error :role role :steps *cs-few*)))
      (is (= (length *cs-few*) (length entries)) "~A: ~S" role entries)
      (loop for (step outcome nil then) in entries
            do (is (eq :error outcome) "~A ~S" role step)
               (is (eq :after then) "~A ~S" role step)))))

;;; --- What the coverage of the branch showed no test ran (GH #601) ---------

(test a-segment-that-cannot-be-made-leaves-the-checkpoint-done
  "The image is written; the records it holds stay in the log, and an
open leaves them out."
  (%ml-with-store (loc)
    (let ((copy nil))
      (%ml-with-graph (g (%ml-make loc))
        (%ml-person "a")
        (let ((segments (%ml-segments loc))
              (last (graph-db::load-highest-transaction-id g)))
          (%m-call-with-failing
           'graph-db::%write-segment
           (lambda ()
             (finishes (graph-db::checkpoint-memory-graph g))))
          (is (= last (graph-db::image-position g)))
          (is (equal segments (%ml-segments loc)))
          (is (= 1 (length (%ml-ids g)))))
        (%ml-person "b")
        (setf copy (%ml-crash g)))
      (%ml-with-graph (g (%ml-open copy))
        (is (equal '("a" "b") (%m-names g)))))))

(test a-store-that-keeps-files-applies-a-log-it-finds
  "As on disk: a store made as an engine before the log made it opens a
log's records for the replay alone, and goes on in files."
  (%ml-with-store (loc)
    (let ((copy nil))
      (%ml-with-graph (g (%ml-make loc))
        (%ml-person "a")
        (%ml-person "b")
        (setf copy (%ml-crash g)))
      (let ((graph-db::*commits-to-files-p* t))
        (%ml-with-graph (g (%ml-open copy))
          (is (equal '("a" "b") (%m-names g)))
          (is (null (graph-db::commit-log g)))
          (%ml-person "c")
          (is (= 1 (length (%ml-txn-files copy))))
          (setf copy (%ml-crash g)))
        (%ml-with-graph (g (%ml-open copy))
          (is (equal '("a" "b" "c") (%m-names g))))))))

;;; --- What the review of the branch found (GH #10079) ----------------------

(defun %ml-call-failing-once (name predicate thunk)
  "Call THUNK while the first call of the engine's NAME whose arguments
satisfy PREDICATE signals.  => true when one did."
  (let ((failed nil))
    (%af-call-swapping
     name
     (lambda (old)
       (lambda (&rest arguments)
         (when (and (not failed) (apply predicate arguments))
           (setf failed t)
           (error "~A fails once" name))
         (apply old arguments)))
     thunk)
    failed))

(defun %ml-check-segment-not-taken (what name predicate)
  "A checkpoint whose new segment is made, and not taken up for a fault
in NAME; then a commit, and a kill or a clean close: each open reads
both commits."
  (%ml-with-store (loc)
    (let ((copy nil))
      (%ml-with-graph (g (%ml-make loc))
        (%ml-person "a")
        (is-true (%ml-call-failing-once
                  name predicate
                  (lambda ()
                    (finishes (graph-db::checkpoint-memory-graph g))))
                 "~A: the fault was not reached" what)
        (is (null (graph-db::store-stopped g)) "~A" what)
        (%ml-person "b")
        (setf copy (%ml-crash g))
        (close-graph g))
      (%ml-with-graph (g (%ml-open copy))
        (is (equal '("a" "b") (%m-names g)) "~A, killed" what))
      (%ml-with-graph (g (%ml-open loc))
        (is (equal '("a" "b") (%m-names g)) "~A, closed" what)))))

(test a-new-segment-that-is-made-and-not-taken-up-loses-nothing
  "Its header says where the segment before it ends: no record may be
appended there afterwards (the append makes the segment again first)."
  (%ml-check-segment-not-taken
   "its directory's flush"
   'graph-db::%posix-fsync-directory
   (lambda (directory)
     (equal "tx" (first (last (pathname-directory
                               (uiop:ensure-directory-pathname
                                directory)))))))
  (%ml-check-segment-not-taken
   "its header's write"
   'graph-db::%posix-pwrite-octets
   (lambda (fd octets offset)
     (declare (ignore fd))
     (and (zerop offset) (= graph-db::+log-header-size+ (length octets)))))
  (%ml-check-segment-not-taken
   "its open"
   'graph-db::%posix-reopen
   (lambda (file flags)
     (and (= flags graph-db::+o-rdwr+)
          (equal "vgl" (pathname-type (pathname file)))))))

(test a-close-whose-flush-fails-still-closes
  "The store has stopped, and its log has written again what it had not
flushed: the close writes no image, and the open has the commit."
  (%ml-with-slow-flusher
    (%ml-with-store (loc)
      (let* ((g (%ml-make loc :durability :relaxed))
             ;; The image of its make, which holds nothing (GH #10080).
             (image (%ml-image-octets loc)))
        (let ((*graph* g))
          (%ml-person "a"))
        (%du-call-with-failing-log-flushes
         g (lambda () (finishes (close-graph g))))
        (is (not (graph-db::graph-open-p g)))
        (is (equalp image (%ml-image-octets loc))))
      (%ml-with-graph (g (%ml-open loc))
        (is (equal '("a") (%m-names g)))))))

#+win32
(test a-close-beside-a-held-image-writes-none
  "Another program has the image open, a virus scanner for instance, for
longer than the engine waits.  The log has all of it, so the store closes,
and is not left as one whose process was killed."
  (dolist (share '(1 3))
    (%ml-with-store (loc)
      (let* ((g (%ml-make loc))
             (*graph* g)
             (handle nil))
        (%ml-person "a")
        (graph-db::checkpoint-memory-graph g)
        (%ml-person "b")
        (setf handle (%w32-hold (merge-pathnames "graph.img" loc) share))
        (is (/= -1 handle))
        (unwind-protect (finishes (close-graph g))
          (graph-db::%posix-close handle))
        (is-false (graph-db::graph-open-p g))
        (is (null (probe-file (merge-pathnames ".dirty" loc))))
        (is (null (probe-file (merge-pathnames "graph.img.tmp" loc))))
        (when (graph-db::graph-open-p g)
          (close-graph g :snapshot-p nil)))
      (dotimes (n 2)                    ; the second reads a new image
        (%ml-with-graph (g (%ml-open loc))
          (is (equal '("a" "b") (%m-names g)))
          (close-graph g))))))

#+win32
(test another-error-of-the-image-still-fails-the-close
  "Only a held file is passed over."
  (%ml-with-store (loc)
    (let* ((g (%ml-make loc))
           (*graph* g))
      (%ml-person "a")
      (%af-call-swapping
       'graph-db::%rename-file
       (lambda (old)
         (declare (ignore old))
         (lambda (&rest arguments)
           (declare (ignore arguments))
           (error 'graph-db::win32-error :call "a test's" :code 112)))
       (lambda () (signals graph-db::win32-error (close-graph g))))
      (is-true (graph-db::graph-open-p g))
      (close-graph g))))

;;; The log's twins of tests that are the files' engine's since their
;;; makers bind *COMMITS-TO-FILES-P* (peer-recovery-tests,
;;; peer-stamps-tests): a memory hub and device of this engine, killed.

(test a-killed-memory-hub-s-replayed-op-is-its-authors
  "PU-USER's CODE is unique to each author: after the replay the hub may
use the code itself, and the author may not use it again."
  (dolist (image-p '(nil t))
    (%ml-with-peer-store (path)
      (let ((copy nil))
        (%rl-with-graph (g (%ml-make-peer path :hub))
          (when image-p
            (%pk-commit "first")
            (graph-db::checkpoint-memory-graph g))
          (graph-db::rehome-authored-op g (%pk-rehomed g "taken"))
          (setf copy (%ml-crash g)))
        (%rl-with-graph (g (%ml-open-peer copy :hub))
          (is (member "taken" (%pk-codes g) :test #'equal)
              "image ~A" image-p)
          (finishes (%pk-commit "taken"))
          (signals unique-constraint-violation
            (graph-db::rehome-authored-op g (%pk-rehomed g "taken"))))))))

(test a-killed-memory-peer-keeps-the-stamps-of-its-own-edits
  (dolist (role '(:hub :device))
    (dolist (image-p '(nil t))
      (%ml-with-peer-store (path)
        (let ((copy nil) (state nil))
          (%rl-with-graph (g (%ml-make-peer path role))
            (let ((user (%pk-commit "one")))
              (%ps-edit (id user) "a")
              (when image-p
                (graph-db::checkpoint-memory-graph g))
              (%ps-edit (id user) "b"))
            (setf state (%ps-state g)
                  copy (%ml-crash g)))
          (%rl-with-graph (g (%ml-open-peer copy role))
            (is (equalp state (%ps-state g))
                "~A, image ~A" role image-p)))))))

(test a-killed-memory-device-s-op-is-in-its-feed-once
  "Killed after its record is appended and before it is applied: the
open applies it, and the feed has it once, with its identity."
  (%ml-with-peer-store (path)
    (let ((copy nil))
      (%rl-with-graph (g (%ml-make-peer path :device))
        (%pk-commit "one")
        ;; As a kill before the apply leaves it.
        (%ml-call-at 'graph-db::apply-transaction
                     (lambda () (setf copy (or copy (%ml-crash g))))
                     (lambda () (%pk-commit "two"))))
      (let ((feed nil))
        (%rl-with-graph (g (%ml-open-peer copy :device))
          (setf feed (%pk-feed g))
          (is (equal '("one" "two") (%pk-codes g)))
          (is (= 2 (length feed)))
          (is (every (lambda (op) (graph-db::op-applied-p g (second op)))
                     feed))
          (%pk-commit "three")
          (setf copy (%ml-crash g)))
        (%rl-with-graph (g (%ml-open-peer copy :device))
          (is (equal '("one" "three" "two") (%pk-codes g)))
          (is (equalp feed (butlast (%pk-feed g)))
              "an op keeps its identity"))))))

(test a-limit-does-not-cut-a-checkpoint-s-new-segment
  "A time limit that comes when the new segment is to be begun waits
until the segments before it are gone: held off, as a commit's append
is."
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-store (loc)
      (let ((copy nil))
        (%ml-with-graph (g (%ml-make loc))
          (mapc #'%ml-person '("a" "b" "c" "d"))
          (is (< 1 (length (%ml-segments loc))))
          (is (eq :limit
                  (%ml-call-at
                   'graph-db::commit-log-begin-segment
                   (lambda () (%cs-fault :limit))
                   (lambda ()
                     (%cs-outcome
                      (lambda ()
                        (graph-db::checkpoint-memory-graph g)))))))
          (is (= 1 (length (%ml-segments loc))))
          (%ml-person "e")
          (setf copy (%ml-crash g)))
        (%ml-with-graph (g (%ml-open copy))
          (is (equal '("a" "b" "c" "d" "e") (%m-names g))))))))

;;; --- What a memory peer's checkpoint lets go of (GH #10080) ---------------
;;; The spec's section 17: by its image's position, and then as a peer on
;;; disk, by who reads and by what its hub has acknowledged.

(test a-memory-hub-s-checkpoint-lets-go-by-its-readers
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-peer-store (path)
      (let ((copy nil))
        (%rl-with-graph (g (%ml-make-peer path :hub :log-keep-size 0))
          (mapc #'%pk-commit '("one" "two" "three"))
          (is (< 2 (length (%ml-segments path))))
          (graph-db::checkpoint-memory-graph g)
          (is (= 1 (length (%ml-segments path))))
          (is (null (%pk-feed g)))
          (is (= 3 (graph-db::feed-starts-above g)))
          (%pk-commit "four")
          (setf copy (%ml-crash g)))
        (%rl-with-graph (g (%ml-open-peer copy :hub :log-keep-size 0))
          (is (equal '("four" "one" "three" "two") (%pk-codes g))))))))

(test a-memory-device-s-checkpoint-lets-go-by-its-push-ack
  (%tl-with ((graph-db::*log-segment-size* 100))
    (%rl-with-store (path)
      (%rl-with-graph (g (%ml-make-peer path :device))
        (mapc #'%pk-commit '("one" "two" "three" "four"))
        (let ((ids (mapcar #'first (%pk-feed g)))
              (segments (%ml-segments path)))
          (is (= 4 (length ids)))
          ;; Nothing is pushed: the image holds the four, and all stay.
          (graph-db::checkpoint-memory-graph g)
          (is (equal ids (mapcar #'first (%pk-feed g))))
          (is (subsetp segments (%ml-segments path) :test #'string=))
          ;; The hub has the first two.
          (graph-db::persist-peer-push-ack (second ids) g)
          (graph-db::checkpoint-memory-graph g)
          (is (equal (nthcdr 2 ids) (mapcar #'first (%pk-feed g))))
          (is (equal (nthcdr 2 ids)
                     (%pf-unpushed g :upto :appended))))))))

(test a-memory-hub-s-checkpoint-keeps-what-a-pull-reads
  "A pull that is being answered is a reader at its cursor: a
checkpoint beside it begins a segment and lets none go."
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%rl-with-store (path)
      (%rl-with-graph (g (%ml-make-peer path :hub :log-keep-size 0))
        (mapc #'%pk-commit '("one" "two" "three"))
        (let ((feed (%pk-feed g)))
          (graph-db::call-as-log-reader
           g (lambda () 0)
           (lambda (starts-above)
             (is (= 0 starts-above))
             (graph-db::checkpoint-memory-graph g)
             (is (equalp feed (%pk-feed g)))
             (is (= 0 (graph-db::feed-starts-above g)))))
          (graph-db::checkpoint-memory-graph g)
          (is (null (%pk-feed g)))
          (is (= 1 (length (%ml-segments path)))))))))

(test a-memory-graph-s-open-lets-go-of-what-its-image-holds
  "A checkpoint that was killed before it let its segments go: the open
does, after its replay."
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-store (loc)
      (let ((copy nil))
        (%ml-with-graph (g (%ml-make loc))
          (mapc #'%ml-person '("a" "b" "c" "d"))
          (%af-call-swapping
           'graph-db::commit-log-retire
           (lambda (old)
             (declare (ignore old))
             (lambda (&rest arguments)
               (declare (ignore arguments))
               (setf copy (%ml-crash g))
               0))
           (lambda () (graph-db::checkpoint-memory-graph g))))
        (is (< 2 (length (%ml-segments copy))))
        (%ml-with-graph (g (%ml-open copy))
          (is (equal '("a" "b" "c" "d") (%m-names g)))
          (is (= 1 (length (%ml-segments copy))))
          (is (null (%ml-ids g))))))))

(test a-memory-graph-draws-its-id-above-a-mark-with-no-record
  "AN-ID-IS-DRAWN-ABOVE-A-MARK-WITH-NO-RECORD's twin: the mark is a file
of a memory graph too, and its open raises it to the image's position
at least (GH #10080, the spec's section 17)."
  (%ml-with-store (loc)
    (let ((lost nil))
      (%ml-with-graph (g (%ml-make loc))
        (mapc #'%ml-person '("a" "b" "c"))
        (close-graph g :snapshot-p nil)
        (setf lost (%fd-without-last-record
                    (graph-db::persistent-transaction-directory g))))
      (%ml-with-graph (g (%ml-open loc))
        (is (equal '("a" "b") (%m-names g)))
        (is (= lost (graph-db::load-highest-transaction-id g)))
        (%ml-person "d")
        (is (< lost (graph-db::load-highest-transaction-id g)))
        (is (< lost (first (last (%ml-ids g)))))))))

;;; --- The stamp on an image (GH #10080) ------------------------------------
;;; The spec's section 17: an engine before the log restores graph.img and
;;; never looks at the log, so every image begins as one it refuses.

(defun %ml-image-head (loc)
  "The version in the head of the image at LOC, or NIL when the file does
not begin with the native format's four octets."
  (let ((octets (%ml-image-octets loc)))
    (and (<= 8 (length octets))
         (not (mismatch graph-db::*native-image-magic* octets :end2 4))
         (graph-db::%log-get octets 4 4))))

(defun %ml-image-stamped-p (loc)
  (graph-db::image-stamped-p (graph-db::memory-image-file loc)))

(test an-image-begins-as-an-older-engine-refuses
  (loop for (lazy version) in '((nil 11) (t 10))
        do (%ml-with-store (loc)
             (%ml-with-graph (g (%ml-make loc :lazy lazy))
               (%ml-person "a")
               (close-graph g))
             (is (eql version (%ml-image-head loc)) "lazy ~A" lazy)
             (is-true (%ml-image-stamped-p loc))
             (%ml-with-graph (g (%ml-open loc :lazy lazy))
               (is (equal '("a") (%m-names g)) "lazy ~A" lazy)))))

(test a-memory-graph-has-an-image-from-its-make
  "Killed before its first checkpoint, it has one to be refused by."
  (dolist (lazy '(nil t))
    (%ml-with-store (loc)
      (let ((copy nil))
        (%ml-with-graph (g (%ml-make loc :lazy lazy))
          (is-true (%ml-image-stamped-p loc) "lazy ~A" lazy)
          (mapc #'%ml-person '("a" "b"))
          (setf copy (%ml-crash g)))
        (is-true (%ml-image-stamped-p copy))
        (%ml-with-graph (g (%ml-open copy :lazy lazy))
          (is (equal '("a" "b") (%m-names g)) "lazy ~A" lazy))))))

(defun %ml-older-store (loc lazy)
  "A memory graph at LOC as an engine before the log left it: three
people in its image, a fourth in a .txn file."
  (let ((graph-db::*commits-to-files-p* t))
    (%ml-with-graph (g (%ml-make loc :lazy lazy))
      (mapc #'%ml-person '("a" "b" "c"))
      (graph-db::checkpoint-memory-graph g)
      (%ml-person "d"))))

(test an-image-of-version-nine-opens
  (%ml-with-store (loc)
    (%ml-older-store loc t)
    (is (eql 9 (%ml-image-head loc)))
    (is-false (%ml-image-stamped-p loc))
    (%ml-with-graph (g (%ml-open loc :lazy t))
      (is (equal '("a" "b" "c" "d") (%m-names g))))))

(test a-bare-cl-store-image-opens
  (%ml-with-store (loc)
    (%ml-older-store loc nil)
    (is (null (%ml-image-head loc)))
    (is-false (%ml-image-stamped-p loc))
    (%ml-with-graph (g (%ml-open loc))
      (is (equal '("a" "b" "c" "d") (%m-names g))))))

(test an-older-engine-s-image-is-stamped-at-its-first-open
  "Before the open returns: killed at once, the store is one that an
older engine refuses, and holds every node."
  (dolist (lazy '(nil t))
    (%ml-with-store (loc)
      (let ((copy nil))
        (%ml-older-store loc lazy)
        (%ml-with-graph (g (%ml-open loc :lazy lazy))
          (setf copy (%ml-crash g)))
        (is-true (%ml-image-stamped-p copy) "lazy ~A" lazy)
        ;; The image took the .txn file's place.
        (is (null (%ml-txn-files copy)) "lazy ~A" lazy)
        (%ml-with-graph (g (%ml-open copy :lazy lazy))
          (is (equal '("a" "b" "c" "d") (%m-names g)) "lazy ~A" lazy))))))

(test a-stamped-image-opens-again-and-is-not-written-twice
  (dolist (lazy '(nil t))
    (%ml-with-store (loc)
      (%ml-with-graph (g (%ml-make loc :lazy lazy))
        (%ml-person "a"))
      (let ((writes 0))
        (%af-call-swapping
         'graph-db::write-memory-image
         (lambda (old)
           (lambda (graph)
             (incf writes)
             (funcall old graph)))
         (lambda ()
           (%ml-with-graph (g (%ml-open loc :lazy lazy))
             (is (equal '("a") (%m-names g))))))
        (is (= 0 writes) "lazy ~A" lazy)))))

(test an-image-of-a-later-version-is-refused
  (dolist (lazy '(nil t))
    (%ml-with-store (loc)
      (%ml-with-graph (g (%ml-make loc :lazy lazy))
        (%ml-person "a")
        (close-graph g))
      (let ((octets (%ml-image-octets loc))
            (file (graph-db::memory-image-file loc)))
        (setf (aref octets 4) 12)
        (%lg-write octets file)
        (let ((said (handler-case (progn (%ml-open loc :lazy lazy) nil)
                      (error (c) (princ-to-string c)))))
          (is (search "Unsupported memory-image format v12" said)
              "lazy ~A: ~A" lazy said))
        (is (equalp octets (%ml-image-octets loc)) "lazy ~A" lazy)))))

;;; --- What the review of #10080 found --------------------------------------

(test an-older-device-s-pull-stays-pending-after-a-kill
  "A-PULL-STAYS-PENDING-AFTER-A-KILL's twin for a store whose image is
not stamped: its first open under this engine writes an image, and that
checkpoint must not take up the marker of a pull that the kill cut."
  (%ml-with-peer-store (path)
    (let ((copy nil) (pulled nil))
      (let ((graph-db::*commits-to-files-p* t))
        (%rl-with-graph (g (pcd-memory-device #'graph-db::make-memory-graph
                                              path))
          (with-transaction () (make-pv-doc :title "mine"))
          (graph-db::checkpoint-memory-graph g)
          (setf pulled (pv-ship g (gen-id) (pv-data "pulled" 0.25 0.75)))
          (is (equal '("mine" "pulled") (%ml-titles g)))
          (setf copy (%ml-crash g))))
      (is-false (%ml-image-stamped-p copy))
      (%rl-with-graph (g (pcd-memory-device #'graph-db::open-memory-graph
                                            copy))
        (is-true (%ml-image-stamped-p copy))
        (is (equal '("mine") (%ml-titles g)))
        (is (null (lookup-vertex pulled)))
        (is-true (probe-file (graph-db::peer-resync-needed-file g)))
        (is-true (probe-file (graph-db::peer-pull-pending-file g)))))))

(test a-crash-at-each-step-of-a-checkpoint-over-older-files
  "A kill between the first open's image and its deletes leaves a
stamped image beside an older engine's .txn files: the next checkpoint
deletes them, and a kill before each of its steps leaves a store that
opens with every commit."
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-store (loc)
      (let ((left nil) (names '("a" "b" "c")))
        (%ml-with-graph (g (%ml-make-older loc))
          (mapc #'%ml-person names))
        ;; The first open, killed before it deletes a file.
        (%ml-call-at 'graph-db::clear-memory-journal
                     (lambda ()
                       (unless left
                         (let ((copy (make-temp-directory)))
                           (push copy *ml-copies*)
                           (graph-db::%copy-directory-tree loc copy)
                           (setf left (namestring copy)))))
                     (lambda ()
                       (close-graph (%ml-open loc) :snapshot-p nil)))
        (is-true (%ml-image-stamped-p left))
        (is (= 3 (length (%ml-txn-files left))))
        (let ((crashes nil))
          (%ml-with-graph (g (%ml-open left))
            (is (equal names (%m-names g)))
            (is (= 3 (length (%ml-txn-files left))))
            (%ml-person "d")
            (setf crashes (%ml-crashes-of-a-checkpoint g))
            (is (null (%ml-txn-files left))))
          (loop for (step . copy) in crashes
                do (%ml-with-graph (g (%ml-open copy))
                     (is (equal '("a" "b" "c" "d") (%m-names g))
                         "before ~A" step)))
          (is (member 'graph-db::%delete-journal-file
                      (mapcar #'car crashes))))))))

;;; --- An older engine's empty replication logs (GH #10114) -----------------

(test an-older-memory-graph-lets-go-of-its-segments
  "An engine before the commit log made a replication log at each open
of a memory graph too.  Empty, it is no feed: a checkpoint lets go of
the segments its image holds, and of the file."
  (%tl-with ((graph-db::*log-segment-size* 200))
    (%ml-with-store (loc)
      (%ml-with-graph (g (%ml-make loc))
        (%ml-person "a")
        (%sv-write-file (graph-db::replication-log-pathname g 1)
                        (graph-db::make-byte-vector 0)))
      (%ml-with-graph (g (%ml-open loc))
        (mapc #'%ml-person '("b" "c" "d" "e"))
        (is (< 1 (length (%ml-segments loc))))
        (graph-db::checkpoint-memory-graph g)
        (is (= 1 (length (%ml-segments loc))))
        (is (null (%ml-files loc "tx/replication-*.log")))
        (is (equal '("a" "b" "c" "d" "e") (%m-names g)))))))

;;; A memory device's own op on a node that a lost pull brought: its
;;; replay reconciles (GH #10121).

(defun %ml-lost-pull-s-node (change check &key older)
  "A memory device pulls a node, CHANGE is called with its id in a
transaction, and the device is killed: CHECK is called with the graph
of the open after and the id.  With OLDER the store is one of an engine
that kept a .txn file for each commit."
  (%ml-with-peer-store (path)
    (let ((copy nil) (pulled nil))
      (let ((graph-db::*commits-to-files-p* older))
        (%rl-with-graph (g (pcd-memory-device
                            #'graph-db::make-memory-graph path))
          (setf pulled (pv-ship g (gen-id) (pv-data "pulled" 0.25 0.75)))
          (with-transaction () (funcall change pulled))
          (setf copy (%ml-crash g))))
      (%rl-with-graph (g (pcd-memory-device
                          #'graph-db::open-memory-graph copy))
        (funcall check g pulled)))))

(defun %ml-retitle (id)
  (let ((copy (copy (lookup-vertex id))))
    (setf (slot-value copy 'title) "edited")
    (save copy)))

(test a-memory-device-s-edit-of-a-lost-pull-s-node-is-in-its-scans
  (%ml-lost-pull-s-node
   #'%ml-retitle
   (lambda (g pulled)
     (is-true (lookup-vertex pulled))
     (is (equal '("edited") (%ml-titles g)))
     (is (= 1 (pcd-op-count g)))
     (is-true (probe-file (graph-db::peer-resync-needed-file g))))))

(test a-memory-device-s-delete-of-a-lost-pull-s-node-leaves-nothing
  (%ml-lost-pull-s-node
   (lambda (id) (mark-deleted (lookup-vertex id)))
   (lambda (g pulled)
     (is (null (lookup-vertex pulled)))
     (is (equal '() (%ml-titles g)))
     (is (= 1 (pcd-op-count g))))))

(test an-older-memory-device-s-edit-of-a-lost-pull-s-node-is-made
  "The .txn files' replay has the rule too."
  (%ml-lost-pull-s-node
   #'%ml-retitle
   (lambda (g pulled)
     (is-true (lookup-vertex pulled))
     (is (equal '("edited") (%ml-titles g))))
   :older t))
