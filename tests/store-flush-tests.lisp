;;;; tests/store-flush-tests.lisp -- a store that is whole on the disk
;;;; when its marker is gone, and a marker that knows its boot
;;;; (GH #10118; docs/superpowers/specs/2026-12-31-checkpoints-design.md,
;;;; sections 0, 6, 9 and 16).
;;;;
;;;; A flush cannot be seen by a test, so the two primitives every flush
;;;; goes through are swapped for ones that note their path first.

(in-package #:graph-db/test)

(def-suite store-flush-suite
  :description "What is flushed, in which order, and what a marker says."
  :in graph-db-suite)

(in-suite store-flush-suite)

(defun %sfl-call-with-flushes (note thunk)
  "Run THUNK with both flush primitives calling NOTE, with :FILE or
:DIRECTORY and the path, before they flush."
  (let ((file (fdefinition 'graph-db::%posix-fsync-file))
        (directory (fdefinition 'graph-db::%posix-fsync-directory)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%posix-fsync-file)
                 (lambda (path)
                   (funcall note :file path)
                   (funcall file path))
                 (fdefinition 'graph-db::%posix-fsync-directory)
                 (lambda (path)
                   (funcall note :directory path)
                   (funcall directory path)))
           (funcall thunk))
      (setf (fdefinition 'graph-db::%posix-fsync-file) file
            (fdefinition 'graph-db::%posix-fsync-directory) directory))))

(defmacro with-flushes-recorded ((var) &body body)
  "BODY with each flush pushed onto VAR as (:FILE PATH) or
(:DIRECTORY PATH), the newest first."
  `(%sfl-call-with-flushes
    (lambda (kind path) (push (list kind (namestring path)) ,var))
    (lambda () ,@body)))

(defmacro with-failing-flush ((substring) &body body)
  "BODY with a flush of a path that holds SUBSTRING signalling."
  `(%sfl-call-with-flushes
    (lambda (kind path)
      (declare (ignore kind))
      (when (search ,substring (namestring path))
        (error "a flush made to fail: ~A" path)))
    (lambda () ,@body)))

(defun %sfl-touch (root name)
  "Make the file NAME, a relative path, under ROOT, with one line."
  (let ((file (concatenate 'string root name)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede)
      (write-line "x" out))
    file))

(defun %sfl-relative (root paths)
  "PATHS without ROOT in front, in their order."
  (mapcar (lambda (path)
            (let ((path (namestring path)))
              (if (and (>= (length path) (length root))
                       (string= root path :end2 (length root)))
                  (subseq path (length root))
                  path)))
          paths))

(defparameter *sfl-names*
  '("heap.dat" ".dirty" "vertex/table.dat" "applied-ops/config.dat"
    "tx/log-1.vgl" "txn-log/snap-1" "checkpoints/0001/heap.dat"
    "deep/tx/kept.dat")
  "A store's directory in small: held and unheld names.")

(defparameter *sfl-held*
  '("applied-ops/config.dat" "deep/tx/kept.dat" "heap.dat"
    "vertex/table.dat")
  "The names of *SF-NAMES* that a checkpoint holds, sorted.")

(defun %sfl-populate (root)
  (dolist (name *sfl-names*) (%sfl-touch root name)))

(test the-walk-holds-all-but-the-unheld-names
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-populate root)
      (multiple-value-bind (files directories)
          (graph-db::%held-files root)
        (is (equal *sfl-held*
                   (sort (%sfl-relative root files) #'string<)))
        (let ((relative (%sfl-relative root directories)))
          (is (equal "" (car (last relative)))
              "the store's own directory comes last: ~S" relative)
          (is (equal '("applied-ops/" "deep/" "deep/tx/" "vertex/")
                     (sort (butlast (copy-list relative)) #'string<)))
          (is (< (position "deep/tx/" relative :test #'equal)
                 (position "deep/" relative :test #'equal))
              "a directory comes after those inside it"))))))

(test the-walk-takes-a-location-without-its-last-slash
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-populate root)
      (is (equal *sfl-held*
                 (sort (%sfl-relative
                        root (graph-db::%held-files
                              (string-right-trim "/" root)))
                       #'string<))))))

(test the-flush-reaches-every-held-file-then-every-directory
  (with-temp-directory (dir)
    (let ((root (namestring dir)) (events '()))
      (%sfl-populate root)
      (is (= 4 (with-flushes-recorded (events)
                 (graph-db::flush-store-files root))))
      (let* ((events (reverse events))
             (first-directory (position :directory events :key #'first)))
        (is (equal *sfl-held*
                   (sort (%sfl-relative
                          root
                          (mapcar #'second
                                  (subseq events 0 first-directory)))
                         #'string<)))
        (is (every (lambda (e) (eq :directory (first e)))
                   (subseq events first-directory))
            "no file is flushed after a directory: ~S" events)
        (is (= 5 (- (length events) first-directory)))
        (is (equal (list :directory root) (car (last events))))))))

(test the-walk-passes-a-file-that-went-away
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (gone (concatenate 'string root "heap.dat")))
      (%sfl-populate root)
      (is (= 3 (%sfl-call-with-flushes
                (lambda (kind path)
                  (declare (ignore kind))
                  (when (equal (namestring path) gone)
                    (delete-file gone)))
                (lambda () (graph-db::flush-store-files root))))))))

#-win32
(test the-walk-does-not-follow-a-link-to-a-directory
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-populate root)
      (uiop:run-program (list "ln" "-s" root
                              (concatenate 'string root "loop")))
      (multiple-value-bind (files directories)
          (graph-db::%held-files root)
        (is (member "loop" (%sfl-relative root files) :test #'equal))
        (is (= 5 (length directories)))))))

#-win32
(test the-flush-passes-a-link-that-leads-nowhere
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-populate root)
      (uiop:run-program (list "ln" "-s" "/nowhere/at/all"
                              (concatenate 'string root "dangling")))
      (is (= 4 (graph-db::flush-store-files root))))))

(test a-flush-error-goes-on-to-the-caller
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-populate root)
      (signals error
        (with-failing-flush ("vertex")
          (graph-db::flush-store-files root))))))

(test a-written-file-is-flushed-and-a-new-one-with-its-directory
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (file (%sfl-touch root "a.dat"))
           (events '()))
      (with-flushes-recorded (events)
        (graph-db::%flush-written file))
      (is (equal (list (list :file file)) events))
      (setf events '())
      (with-flushes-recorded (events)
        (graph-db::%flush-written file :new-p t))
      (is (equal (list (list :file file) (list :directory root))
                 (reverse events))))))

;;; The marker and its kinds (spec 6; the plan's task 3).

(defun %sfl-marker (root)
  (concatenate 'string root ".dirty"))

(defun %sfl-write-octets (file octets)
  (with-open-file (out file :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

(test a-marker-of-this-boot-reads-as-a-kill
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (is (eq :clean (graph-db:store-stop-kind root)))
      (with-cj-boot ("boot-a")
        (is (equal (%sfl-marker root)
                   (namestring (graph-db::%write-marker root))))
        (is (eq :killed (graph-db:store-stop-kind root))))
      (with-cj-boot ("boot-b")
        (is (eq :power-loss (graph-db:store-stop-kind root)))))))

(test a-machine-without-an-identity-reads-as-a-power-loss
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (with-cj-boot (nil) (graph-db::%write-marker root))
      (with-cj-boot ("boot-a")
        (is (eq :power-loss (graph-db:store-stop-kind root))))
      (with-cj-boot (nil)
        (is (eq :power-loss (graph-db:store-stop-kind root))))
      (with-cj-boot ("boot-a") (graph-db::%write-marker root))
      (with-cj-boot (nil)
        (is (eq :power-loss (graph-db:store-stop-kind root)))))))

(test an-older-engine-s-marker-reads-as-a-kill
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%oh-leave-marker root)
      (with-cj-boot ("boot-a")
        (is (eq :killed (graph-db:store-stop-kind root))))
      (with-cj-boot (nil)
        (is (eq :killed (graph-db:store-stop-kind root)))))))

(test a-marker-that-cannot-be-read-reads-as-a-kill
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (dolist (octets (list #()
                            (map 'vector #'char-code "#<")
                            (map 'vector #'char-code
                                 (format nil "12~%#<"))
                            (map 'vector #'char-code
                                 (format nil "12~%(1 2"))
                            (make-array 4096 :initial-element #xFF)))
        (%sfl-write-octets (%sfl-marker root) octets)
        (with-cj-boot ("boot-a")
          (is (eq :killed (graph-db:store-stop-kind root))
              "a marker of ~D octets" (length octets)))))))

(test a-marker-s-identity-is-never-evaluated
  (with-temp-directory (dir)
    (let ((root (namestring dir))
          (flag (intern "*SFL-READ-EVAL-RAN*" :graph-db/test)))
      (setf (symbol-value flag) nil)
      (%sfl-write-octets
       (%sfl-marker root)
       (map 'vector #'char-code
            (format nil "12~%#.(setf graph-db/test::*sfl-read-eval-ran* t)")))
      (with-cj-boot ("boot-a")
        (is (eq :killed (graph-db:store-stop-kind root))))
      (is-false (symbol-value flag)))))

(test a-log-in-doubt-comes-before-the-marker
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-touch root (concatenate 'string "tx/"
                                   graph-db::*log-in-doubt-name*))
      (is (eq :log-in-doubt (graph-db:store-stop-kind root)))
      (with-cj-boot ("boot-a") (graph-db::%write-marker root))
      (is (eq :log-in-doubt (graph-db:store-stop-kind root))))))

(test the-marker-is-flushed-with-its-directory
  (with-temp-directory (dir)
    (let ((root (namestring dir)) (events '()))
      (with-flushes-recorded (events)
        (graph-db::%write-marker root))
      (is (equal (list (list :file (%sfl-marker root))
                       (list :directory root))
                 (reverse events))))))

(test taking-away-a-marker-that-is-gone-flushes-all-the-same
  (with-temp-directory (dir)
    (let ((root (namestring dir)) (events '()))
      (%sfl-populate root)
      (delete-file (%sfl-marker root))
      (with-flushes-recorded (events)
        (graph-db::%take-marker-away root))
      (is (= 10 (length events))
          "four files, five directories, and the store's own again: ~S"
          events)
      (is (equal (list :directory root) (first events))))))

(test a-marker-holds-the-time-and-the-boot
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (with-cj-boot ("boot-a") (graph-db::%write-marker root))
      (with-open-file (in (%sfl-marker root))
        (is (integerp (read in)))
        (is (equal "boot-a" (read in))))
      (multiple-value-bind (present identity line-p)
          (graph-db::%read-marker root)
        (is-true present)
        (is (equal "boot-a" identity))
        (is-true line-p)))))

(test a-memory-graph-s-marker-holds-the-boot
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (with-cj-boot ("boot-a") (graph-db::%write-dirty-marker root))
      (with-cj-boot ("boot-b")
        (is (eq :power-loss (graph-db:store-stop-kind root)))))))

;;; The marker comes first (spec 16, point 1; the plan's task 4).

(def-vertex sfl-thing () ((label :type string)) :sfl-graph)
(def-vertex sfl-mem-thing () ((label :type string)) :sfl-mem-graph)

(defun %sfl-call-noting (symbol note thunk)
  "Run THUNK with the engine function SYMBOL calling NOTE on its
arguments before it runs."
  (let ((orig (fdefinition symbol)))
    (unwind-protect
         (progn
           (setf (fdefinition symbol)
                 (lambda (&rest args)
                   (apply note args)
                   (apply orig args)))
           (funcall thunk))
      (setf (fdefinition symbol) orig))))

(defun %sfl-events (thunk)
  "Run THUNK.  => what it flushed, renamed and deleted, the oldest
first: (:FILE PATH), (:DIRECTORY PATH), (:RENAME NEW), (:DELETE PATH)."
  (let ((events '()))
    (%sfl-call-noting
     'graph-db::%delete-file
     (lambda (path &rest keys)
       (declare (ignore keys))
       (push (list :delete (namestring path)) events))
     (lambda ()
       (%sfl-call-noting
        'graph-db::%rename-file
        (lambda (old new)
          (declare (ignore old))
          (push (list :rename (namestring new)) events))
        (lambda ()
          (with-flushes-recorded (events) (funcall thunk))))))
    (reverse events)))

(defun %sfl-ends-with (suffix string)
  (let ((start (- (length string) (length suffix))))
    (and (>= start 0) (string= suffix string :start2 start))))

(defun %sfl-position (events kind suffix &key from-end)
  "Where EVENTS has an event of KIND whose path ends with SUFFIX."
  (position-if (lambda (event)
                 (and (eq kind (first event))
                      (%sfl-ends-with suffix (second event))))
               events :from-end from-end))

(defun %sfl-reset ()
  "Close what an earlier test that failed left open, so that one
failure is not reported as many."
  (dolist (name '(:sfl-graph :sfl-mem-graph))
    (let ((left (graph-db:lookup-graph name)))
      (when left
        (ignore-errors (close-graph left :snapshot-p nil))))))

(defun %sfl-store (root &optional (labels '("kept")))
  "A cleanly closed store of SF-THINGs under ROOT."
  (%sfl-reset)
  (let ((g (make-graph :sfl-graph root :buffer-pool-size 1000)))
    (let ((*graph* g))
      (dolist (label labels)
        (with-transaction () (make-sfl-thing :label label))))
    (close-graph g :snapshot-p nil)))

(defun %sfl-labels (g)
  "The sorted labels of G's SF-THING vertices."
  (sort (map-vertices (lambda (v) (slot-value v 'label)) g
                      :collect-p t :vertex-type 'sfl-thing)
        #'string<))

(defun %sfl-names-at-the-marker (root thunk)
  "Run THUNK.  => the names ROOT held when its marker was first
flushed, or :NEVER."
  (let ((names :never))
    (%sfl-call-with-flushes
     (lambda (kind path)
       (when (and (eq kind :file) (eq names :never)
                  (%sfl-ends-with ".dirty" (namestring path)))
         (setf names (graph-db::%posix-directory-names root))))
     thunk)
    names))

(test a-make-writes-its-marker-before-any-other-file
  (with-temp-directory (dir)
    (%sfl-reset)
    (let ((root (namestring dir)) g)
      (is (equal '(".dirty")
                 (%sfl-names-at-the-marker
                  root (lambda ()
                         (setf g (make-graph :sfl-graph root
                                             :buffer-pool-size 1000))))))
      (close-graph g :snapshot-p nil)
      (collect-garbage))))

(test an-open-writes-its-marker-before-it-rewrites-the-schema
  (with-temp-directory (dir)
    (let ((root (namestring dir)) g)
      (%sfl-store root)
      (let* ((events (%sfl-events
                      (lambda ()
                        (setf g (open-graph :sfl-graph root
                                            :buffer-pool-size 1000)))))
             (marker (%sfl-position events :file ".dirty"))
             (schema (%sfl-position events :rename "schema.dat")))
        (is-true schema "an open still rewrites schema.dat: ~S" events)
        (is-true marker "the marker was flushed")
        (is-true (and marker schema (< marker schema)))
        (is-true (and marker
                 (equal (list :directory root) (nth (1+ marker) events)))
            "the store's directory is flushed right after the marker"))
      (close-graph g :snapshot-p nil)
      (collect-garbage))))

(test a-memory-make-writes-its-marker-before-any-other-file
  (with-temp-directory (dir)
    (%sfl-reset)
    (let ((root (namestring dir)) g)
      (is (equal '(".dirty")
                 (%sfl-names-at-the-marker
                  root (lambda ()
                         (setf g (graph-db::make-memory-graph
                                  :sfl-mem-graph root))))))
      (close-graph g :snapshot-p nil)
      (collect-garbage))))

(test a-memory-open-writes-its-marker-before-it-rewrites-the-schema
  (with-temp-directory (dir)
    (%sfl-reset)
    (let ((root (namestring dir)) g)
      (close-graph (graph-db::make-memory-graph :sfl-mem-graph root))
      (let* ((events (%sfl-events
                      (lambda ()
                        (setf g (graph-db::open-memory-graph
                                 :sfl-mem-graph root)))))
             (marker (%sfl-position events :file ".dirty"))
             (schema (%sfl-position events :rename "schema.dat")))
        (is-true schema "a memory open still rewrites schema.dat")
        (is-true (and marker schema (< marker schema))))
      (close-graph g :snapshot-p nil)
      (collect-garbage))))

(test a-recovering-open-keeps-the-marker-it-found-until-it-recovers
  (with-temp-directory (dir)
    (let ((root (namestring dir)) g (line-at-the-schema :never))
      (%sfl-store root)
      (%oh-leave-marker root)
      (%sfl-call-noting
       'graph-db::%rename-file
       (lambda (old new)
         (declare (ignore old))
         (when (and (eq line-at-the-schema :never)
                    (%sfl-ends-with "schema.dat" (namestring new)))
           (setf line-at-the-schema
                 (nth-value 2 (graph-db::%read-marker root)))))
       (lambda ()
         (setf g (open-graph :sfl-graph root :buffer-pool-size 1000
                             :if-not-closed :recover))))
      (is (eq nil line-at-the-schema)
          "the marker found is as it was when the schema is rewritten")
      (is-true (nth-value 2 (graph-db::%read-marker root))
               "the open's own marker is there once it returns")
      (is (equal '("kept") (%sfl-labels g)))
      (close-graph g :snapshot-p nil)
      (collect-garbage))))

(test an-aborted-open-flushes-before-it-deletes-its-marker
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-store root)
      (let* ((events (%sfl-events
                      (lambda ()
                        (%oh-with-injected-failure
                            'graph-db::%register-open-store
                          (signals error
                            (open-graph :sfl-graph root
                                        :buffer-pool-size 1000))))))
             (gone (%sfl-position events :delete ".dirty"))
             (schema (%sfl-position events :file "schema.dat"))
             (heap (%sfl-position events :file "heap.dat")))
        (is-true gone "the marker this open wrote is deleted")
        (is-true (and gone schema (< schema gone))
            "schema.dat, which the open rewrote, is flushed first")
        (is-true (and gone heap (< heap gone)))
        (is (equal (list :directory root) (car (last events)))
            "and the directory after the deletion: ~S"
            (last events 3)))
      (is-false (probe-file (%sfl-marker root)))
      (collect-garbage))))

(test an-aborted-open-whose-flush-fails-keeps-its-marker
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-store root)
      (with-failing-flush ("schema.dat")
        (%oh-with-injected-failure 'graph-db::%register-open-store
          (signals error
            (open-graph :sfl-graph root :buffer-pool-size 1000))))
      (is-true (probe-file (%sfl-marker root))
               "what the open wrote is not known to be on the disk")
      (collect-garbage))))

(test an-open-refused-before-its-graph-exists-leaves-no-marker
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-store root)
      (%oh-with-injected-failure 'graph-db::open-type-index
        (signals error
          (open-graph :sfl-graph root :buffer-pool-size 1000)))
      (is-false (probe-file (%sfl-marker root)))
      (let ((g (open-graph :sfl-graph root :buffer-pool-size 1000)))
        (is (equal '("kept") (%sfl-labels g)))
        (close-graph g :snapshot-p nil))
      (collect-garbage))))

(test a-make-refused-before-its-graph-exists-leaves-no-marker
  (with-temp-directory (dir)
    (%sfl-reset)
    (let ((root (namestring dir)))
      (%oh-with-injected-failure 'graph-db::make-vev-index
        (signals error
          (make-graph :sfl-graph root :buffer-pool-size 1000)))
      (is-false (probe-file (%sfl-marker root)))
      (collect-garbage))))

;;; The close flushes, and so does a dump (spec 6 and 16, points 2 and
;;; 3; the plan's task 5).

(def-vertex sfl-rich ()
  ((label :type string :index t)
   (key :type string :unique t)
   (embedding :vector-index t))
  :sfl-rich-graph)

(def-view sfl-rich-by-label :lessp (sfl-rich :sfl-rich-graph)
  (:map (lambda (v) (yield (slot-value v 'label) nil))))

(defun %sfl-rich-store (root)
  "An open store with a view, an index, a unique slot and a vector
segment, after ten commits."
  (let ((left (graph-db:lookup-graph :sfl-rich-graph)))
    (when left (ignore-errors (close-graph left :snapshot-p nil))))
  ;; Made, closed and opened: the open is what installs the view.
  (close-graph (make-graph :sfl-rich-graph root :buffer-pool-size 1000)
               :snapshot-p nil)
  (let ((g (open-graph :sfl-rich-graph root :buffer-pool-size 1000)))
    (let ((*graph* g))
      (dotimes (i 10)
        (with-transaction ()
          (make-sfl-rich :label (format nil "l~D" i)
                         :key (format nil "k~D" i)
                         :embedding (%oh-embedding 4 (float i))))))
    g))

(defun %sfl-flushed-before (events path limit)
  "True when EVENTS flushes the file PATH before position LIMIT."
  (let ((at (position (list :file path) events :test #'equal)))
    (and at (< at limit))))

(defun %sfl-check-close (root events)
  "The checks every clean close meets: each held file flushed before
the marker goes, the directory before it and after it."
  (let ((gone (%sfl-position events :delete ".dirty"))
        (files (graph-db::%held-files root)))
    (is-true gone "the marker is deleted")
    (is (> (length files) 5))
    (when gone
      (dolist (file files)
        (is-true (%sfl-flushed-before events file gone)
                 "~A is flushed before the marker goes"
                 (subseq file (length root))))
      (is-true (position (list :directory root) events
                         :test #'equal :end gone)
               "the directory is flushed before the marker goes")
      (is-true (position (list :directory root) events
                         :test #'equal :start gone)
               "and after it"))
    files))

(test a-clean-close-flushes-every-held-file-before-the-marker-goes
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (g (%sfl-rich-store root))
           (events (%sfl-events
                    (lambda () (close-graph g :snapshot-p nil))))
           (names (%sfl-relative root (%sfl-check-close root events))))
      (dolist (name '("heap.dat" "schema.dat" "views.dat"
                      "transaction-id.dat" "unique-indexes.dat"
                      "secondary-indexes.dat" "vertex/struct.dat"))
        (is (member name names :test #'equal)
            "~A is among the store's files: ~S" name names))
      (is-true (find-if (lambda (name) (search "vseg-" name)) names)
               "a vector segment is among them")
      (is-false (probe-file (%sfl-marker root)))
      (collect-garbage))))

(test a-device-s-close-flushes-its-peer-files
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (g (pv-open #'make-graph root)))
      (let ((*graph* g))
        (with-transaction ()
          (make-pv-doc :title "own" :embedding (pv-vec 0.1 0.2))))
      (let* ((events (%sfl-events
                      (lambda () (close-graph g :snapshot-p nil))))
             (names (%sfl-relative
                     root (%sfl-check-close root events))))
        (dolist (name '("lamport.dat" "field-stamps.dat"
                        "applied-ops/table.dat"))
          (is (member name names :test #'equal)
              "~A is among a device's files: ~S" name names)))
      (collect-garbage))))

(test a-hub-s-close-flushes-its-peer-files
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (g (make-graph *pv-graph-name* root
                          :peer-role :hub :origin-id *pv-hub-origin*
                          :replication-port 0 :buffer-pool-size 1000)))
      (let ((*graph* g))
        (with-transaction ()
          (make-pv-doc :title "own" :embedding (pv-vec 0.1 0.2))))
      (let* ((events (%sfl-events
                      (lambda () (close-graph g :snapshot-p nil))))
             (names (%sfl-relative
                     root (%sfl-check-close root events))))
        (is (member "lamport.dat" names :test #'equal)))
      (collect-garbage))))

(test a-memory-graph-s-close-flushes-its-other-files
  (with-temp-directory (dir)
    (%sfl-reset)
    (let* ((root (namestring dir))
           (g (graph-db::make-memory-graph :sfl-mem-graph root)))
      (let ((*graph* g))
        (with-transaction () (make-sfl-mem-thing :label "kept")))
      (let* ((events (%sfl-events (lambda () (close-graph g))))
             (gone (%sfl-position events :delete ".dirty")))
        (is-true gone)
        (dolist (name '("schema.dat" "graph.img" "transaction-id.dat"))
          (is-true (and gone
                        (%sfl-flushed-before
                         events (concatenate 'string root name) gone))
                   "~A is flushed before the marker goes" name))
        (is-true (and gone
                      (position (list :directory root) events
                                :test #'equal :start gone))))
      (collect-garbage))))

(test a-close-whose-flush-fails-keeps-the-marker-and-says-so
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (g (%sfl-rich-store root)))
      (signals graph-db:close-lost-writes-error
        (with-failing-flush ("views.dat")
          (close-graph g :snapshot-p nil)))
      (is-true (probe-file (%sfl-marker root)))
      (is (eq :killed (graph-db:store-stop-kind root)))
      (let ((again (open-graph :sfl-rich-graph root
                               :buffer-pool-size 1000
                               :if-not-closed :recover)))
        (is (= 10 (length (map-vertices #'identity again :collect-p t
                                        :vertex-type 'sfl-rich))))
        (close-graph again :snapshot-p nil))
      (is-false (probe-file (%sfl-marker root)))
      (collect-garbage))))

(test a-dump-is-flushed-before-it-is-renamed
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (g (%sfl-rich-store root))
           (events (%sfl-events (lambda () (graph-db::snapshot g))))
           (file (position-if
                  (lambda (e)
                    (and (eq :file (first e))
                         (search "txn-log/in-progress/snap-" (second e))))
                  events))
           (renamed (position-if
                     (lambda (e)
                       (and (eq :rename (first e))
                            (search "txn-log/snap-" (second e))))
                     events)))
      (is-true file "the dump's file is flushed: ~S" events)
      (is-true renamed)
      (is-true (and file renamed (< file renamed)))
      (is-true (and renamed
                    (position-if
                     (lambda (e)
                       (and (eq :directory (first e))
                            (%sfl-ends-with "txn-log/" (second e))))
                     events :start renamed))
               "the dumps' directory is flushed after the rename")
      (close-graph g :snapshot-p nil)
      (collect-garbage))))

;;; The open says what it found (spec 6 and 16, points 4 and 5; the
;;; plan's task 6).  A power loss is made up: a store's directory is
;;; copied while it is open, and the copy is opened under another boot.

(defun %sfl-leave-open (boot root copy)
  "Make a store of one SFL-THING under ROOT on a machine whose boot is
BOOT, and copy it to COPY while it is open.  => COPY's name."
  (%sfl-reset)
  (with-cj-boot (boot)
    (let ((g (make-graph :sfl-graph root :buffer-pool-size 1000)))
      (let ((*graph* g))
        (with-transaction () (make-sfl-thing :label "kept")))
      (graph-db::%copy-directory-tree root copy)
      (close-graph g :snapshot-p nil)))
  (namestring copy))

(defun %sfl-warnings (thunk)
  "Run THUNK.  => the FILES-NOT-TRUSTED-WARNINGs it signalled."
  (let ((seen '()))
    (handler-bind ((graph-db:files-not-trusted-warning
                     (lambda (c) (push c seen) (muffle-warning c))))
      (funcall thunk))
    seen))

(defmacro with-sfl-copy ((copy boot) &body body)
  "BODY with COPY naming a store left open under BOOT."
  (let ((dir (gensym "DIR")) (other (gensym "COPY")))
    `(with-temp-directory (,dir)
       (with-temp-directory (,other)
         (let ((,copy (%sfl-leave-open ,boot (namestring ,dir) ,other)))
           ,@body
           (collect-garbage))))))

(test an-open-after-a-power-loss-refuses-and-says-so
  (with-sfl-copy (copy "boot-a")
    (with-cj-boot ("boot-b")
      (let ((refusal (handler-case
                         (progn (close-graph
                                 (open-graph :sfl-graph copy
                                             :buffer-pool-size 1000)
                                 :snapshot-p nil)
                                nil)
                       (store-not-closed-cleanly-error (c) c))))
        (is-true refusal)
        (when refusal
          (is (eq :power-loss (graph-db:store-not-closed-found refusal)))
          (let ((report (princ-to-string refusal)))
            (is-true (search "machine went down" report) "~A" report)
            (is-false (search "delete" (string-downcase report))
                      "the report must not say to delete the marker")
            (is-true (search ":IF-NOT-CLOSED :RECOVER" report)))))
      (is-true (probe-file (%sfl-marker copy))))))

(test a-recovering-open-after-a-power-loss-warns-and-goes-on
  (with-sfl-copy (copy "boot-a")
    (with-cj-boot ("boot-b")
      (let* (g
             (warnings
               (%sfl-warnings
                (lambda ()
                  (setf g (open-graph :sfl-graph copy
                                      :buffer-pool-size 1000
                                      :if-not-closed :recover))))))
        (is (= 1 (length warnings)))
        (when warnings
          (is (eq :power-loss
                  (graph-db:files-not-trusted-found (first warnings))))
          (is (equal copy (namestring
                           (graph-db:files-not-trusted-location
                            (first warnings))))))
        (when warnings
          (is-true (search "machine went down"
                           (princ-to-string (first warnings)))))
        (is (equal '("kept") (%sfl-labels g)))
        (is (eq :killed (graph-db:store-stop-kind copy))
            "the open's own marker is of this boot")
        (close-graph g :snapshot-p nil)
        (is (eq :clean (graph-db:store-stop-kind copy)))))))

(test a-recovering-open-after-a-kill-does-not-warn
  (with-sfl-copy (copy "boot-a")
    (with-cj-boot ("boot-a")
      (let (g)
        (is (null (%sfl-warnings
                   (lambda ()
                     (setf g (open-graph :sfl-graph copy
                                         :buffer-pool-size 1000
                                         :if-not-closed :recover))))))
        (is (equal '("kept") (%sfl-labels g)))
        (close-graph g :snapshot-p nil)))))

(test a-machine-without-an-identity-still-opens-under-recover
  (with-sfl-copy (copy nil)
    (with-cj-boot (nil)
      (let* (g
             (warnings
               (%sfl-warnings
                (lambda ()
                  (setf g (open-graph :sfl-graph copy
                                      :buffer-pool-size 1000
                                      :if-not-closed :recover))))))
        (is (= 1 (length warnings)))
        (is (equal '("kept") (%sfl-labels g)))
        (close-graph g :snapshot-p nil)))))

(test a-refusal-after-a-kill-reads-as-before
  (with-sfl-copy (copy "boot-a")
    (with-cj-boot ("boot-a")
      (let ((refusal (handler-case
                         (progn (close-graph
                                 (open-graph :sfl-graph copy
                                             :buffer-pool-size 1000)
                                 :snapshot-p nil)
                                nil)
                       (store-not-closed-cleanly-error (c) c))))
        (is-true refusal)
        (when refusal
          (is (eq :killed (graph-db:store-not-closed-found refusal)))
          (is-true (search "graph not closed properly"
                           (princ-to-string refusal))))))))

(test a-refusal-made-by-hand-reads-as-a-kill
  (let ((c (make-condition 'store-not-closed-cleanly-error
                           :location "/nowhere/")))
    (is (eq :killed (graph-db:store-not-closed-found c)))
    (is-true (search "graph not closed properly" (princ-to-string c)))))

(test a-make-over-a-store-left-by-a-power-loss-says-so
  (with-sfl-copy (copy "boot-a")
    (with-cj-boot ("boot-b")
      (let ((refusal (handler-case
                         (progn (make-graph :sfl-graph copy
                                            :buffer-pool-size 1000)
                                nil)
                       (store-not-closed-cleanly-error (c) c))))
        (is-true refusal)
        (when refusal
          (is (eq :power-loss
                  (graph-db:store-not-closed-found refusal))))))))

(test a-memory-graph-s-open-after-a-power-loss-warns
  (with-temp-directory (dir)
    (with-temp-directory (lost)
      (with-temp-directory (killed)
        (%sfl-reset)
        (let ((root (namestring dir)))
          (with-cj-boot ("boot-a")
            (let ((g (graph-db::make-memory-graph :sfl-mem-graph root)))
              (let ((*graph* g))
                (with-transaction ()
                  (make-sfl-mem-thing :label "kept")))
              (graph-db::%copy-directory-tree root lost)
              (graph-db::%copy-directory-tree root killed)
              (close-graph g)))
          (flet ((warnings-of (boot copy)
                   ;; => how many FILES-NOT-TRUSTED-WARNINGs, and how
                   ;; many STORE-RESTORED-WARNINGs.
                   (with-cj-boot (boot)
                     (let* (g (restored 0)
                            (warnings
                              (%sfl-warnings
                               (lambda ()
                                 (handler-bind
                                     ((graph-db:store-restored-warning
                                        (lambda (c)
                                          (incf restored)
                                          (muffle-warning c))))
                                   (setf g (graph-db::open-memory-graph
                                            :sfl-mem-graph
                                            (namestring copy))))))))
                       (is (= 1 (length
                                 (map-vertices
                                  #'identity g :collect-p t
                                  :vertex-type 'sfl-mem-thing))))
                       (close-graph g :snapshot-p nil)
                       (list (length warnings) restored)))))
            (with-temp-directory (bare)
              ;; Without a checkpoint it warns and goes on, as before;
              ;; with the one its make took, the files beside the image
              ;; are restored from it (GH #10120, decision 12).
              (graph-db::%copy-directory-tree lost bare
                                              :except '("checkpoints"))
              (is (equal '(1 0) (warnings-of "boot-b" bare)))
              (is (equal '(0 1) (warnings-of "boot-b" lost))))
            (is (equal '(0 0) (warnings-of "boot-a" killed))))
          (collect-garbage))))))

;;; The system directory (spec 9; the plan's task 7): each write there
;;; is on the disk before what it records is used.

(defun %sfl-flushed-p (events kind suffix)
  (and (%sfl-position events kind suffix) t))

(test the-clock-s-ceiling-is-flushed-each-time-it-moves
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (c (open-system-clock root :block-size 4))
           (events '()))
      (unwind-protect
           (progn
             (with-flushes-recorded (events)
               (dotimes (i 10) (clock-next-epoch c)))
             (is (<= 2 (count-if
                        (lambda (e)
                          (and (eq :file (first e))
                               (%sfl-ends-with "system-clock.dat"
                                               (second e))))
                        events))
                 "ten ids over blocks of four move the ceiling twice ~
                  at least: ~S" events))
        (close-system-clock c)))))

(test a-ceiling-that-cannot-be-flushed-issues-no-id
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (c (open-system-clock root :block-size 4))
           (issued '()))
      (unwind-protect
           (let ((ceiling (graph-db::system-clock-ceiling c)))
             (signals error
               (with-failing-flush ("system-clock.dat")
                 (dotimes (i 20) (push (clock-next-epoch c) issued))))
             (is (= ceiling (graph-db::system-clock-ceiling c))
                 "the ceiling in memory did not move")
             (is (every (lambda (id) (< id ceiling)) issued)
                 "no id at or above the ceiling was issued: ~S" issued)
             (is (> (clock-next-epoch c) (reduce #'max issued))))
        (close-system-clock c)))))

(test a-new-clock-s-file-is-flushed-with-its-directory
  (with-temp-directory (dir)
    (let ((root (namestring dir)) (events '()) c)
      (with-flushes-recorded (events)
        (setf c (open-system-clock root)))
      (close-system-clock c)
      (setf events (reverse events))
      (let ((file (%sfl-position events :file "system-clock.dat")))
        (is-true file)
        (is-true (and file
                      (position (list :directory root) events
                                :test #'equal :start file)))))))

(test the-clock-s-journal-is-flushed-at-each-line
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (c (open-system-clock root))
           (events '()))
      (unwind-protect
           (progn
             (with-flushes-recorded (events)
               (graph-db::journal-append c :attach :store :sfl-a)
               (graph-db::journal-append c :detach :store :sfl-a))
             (setf events (reverse events))
             (is (= 2 (count-if
                       (lambda (e)
                         (and (eq :file (first e))
                              (%sfl-ends-with "system-journal.log"
                                              (second e))))
                       events)))
             (is-true (position (list :directory root) events
                                :test #'equal)
                      "the journal's first line flushes its directory"))
        (close-system-clock c)))))

(test a-journal-cut-short-is-flushed-before-it-takes-the-name
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (c (open-system-clock root)))
      (unwind-protect
           (progn
             (graph-db::journal-append c :attach :store :sfl-a)
             (graph-db::journal-append c :detach :store :sfl-a)
             (let* ((file (graph-db::%clock-journal-file root))
                    (events (%sfl-events
                             (lambda ()
                               (graph-db::%journal-truncate-to
                                c file 8))))
                    (tmp (%sfl-position events :file "system-journal.tmp"))
                    (renamed (%sfl-position events :rename
                                            "system-journal.log")))
               (is-true (and tmp renamed (< tmp renamed)))
               (is-true (and renamed
                             (position (list :directory root) events
                                       :test #'equal :start renamed)))))
        (close-system-clock c)))))

(test a-new-type-s-registry-line-is-flushed
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (r (graph-db::open-type-registry root))
           (events '()))
      (with-flushes-recorded (events)
        (graph-db::registry-intern r 'sfl-reg-a :vertex))
      (setf events (reverse events))
      (let ((file (%sfl-position events :file "type-registry.log")))
        (is-true file)
        (is-true (and file
                      (position (list :directory root) events
                                :test #'equal :start file))
                 "a line in the system directory flushes it too")))))

(test a-type-s-line-that-cannot-be-flushed-is-not-handed-out
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (r (graph-db::open-type-registry root)))
      (signals error
        (with-failing-flush ("type-registry.log")
          (graph-db::registry-intern r 'sfl-reg-b :vertex)))
      (let ((b (graph-db::registry-intern r 'sfl-reg-b :vertex))
            (c (graph-db::registry-intern r 'sfl-reg-c :vertex)))
        (is (integerp b))
        (is (/= b c))))))

(test a-new-store-s-registry-line-is-flushed
  (with-temp-directory (sys)
    (let ((graph-db::*system-directory* (namestring sys))
          (graph-db::*store-registry* nil)
          (events '()))
      (with-flushes-recorded (events)
        (store-registry-intern :sfl-store-a))
      (is-true (%sfl-flushed-p events :file "store-registry.log"))
      (is-true (position (list :directory (namestring sys)) events
                         :test #'equal)))))

(test a-store-s-line-that-cannot-be-flushed-is-not-handed-out
  (with-temp-directory (sys)
    (let ((graph-db::*system-directory* (namestring sys))
          (graph-db::*store-registry* nil))
      (signals error
        (with-failing-flush ("store-registry.log")
          (store-registry-intern :sfl-store-b)))
      (is-false (gethash :sfl-store-b
                         (graph-db::store-registry-names
                          (graph-db::ensure-store-registry)))
                "the id is not in memory before its line is flushed")
      (let ((b (store-registry-intern :sfl-store-b))
            (c (store-registry-intern :sfl-store-c)))
        (is (integerp b))
        (is (/= b c))))))

(test the-schema-manifest-is-flushed-or-answers-nil
  (with-temp-directory (sys)
    (let ((graph-db::*system-directory* (namestring sys))
          (graph-db::*type-registry* nil)
          (events '()))
      (is-true (with-flushes-recorded (events)
                 (graph-db::%write-schema-manifest-record
                  '(:kind :sfl :name "a"))))
      (is-true (%sfl-flushed-p events :file "schema-manifest.dat"))
      (is-false (with-failing-flush ("schema-manifest.dat")
                  (graph-db::%write-schema-manifest-record
                   '(:kind :sfl :name "b")))))))

(test a-restore-s-manifest-is-flushed
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (c (open-system-clock root))
           (events '()))
      (unwind-protect
           (progn
             (with-flushes-recorded (events)
               (graph-db::%write-manifest c '(:at 5 :stores ())))
             (is-true (%sfl-flushed-p events :file ".manifest")))
        (close-system-clock c)))))

;;; What the review of the whole branch found (#10118's final review).

(defun %sfl-odd-folder (dir)
  "A folder under DIR whose name a Lisp namestring has to escape."
  (namestring
   (ensure-directories-exist
    (merge-pathnames
     (make-pathname :directory '(:relative "odd[1]*name")) dir))))

;; A whole store in such a folder opens on Windows alone, where
;; tests/store-files-tests.lisp makes, dumps and opens one (GH #10009):
;; here the marker's own functions, which every system can run.
(test a-marker-in-an-oddly-named-folder-is-written-read-and-taken-away
  (with-temp-directory (dir)
    (let ((root (%sfl-odd-folder dir)))
      (is (eq :clean (graph-db:store-stop-kind root)))
      (with-cj-boot ("boot-a")
        (graph-db::%write-marker root)
        (is (eq :killed (graph-db:store-stop-kind root)))
        ;; A second time: the replacement by a rename.
        (graph-db::%write-marker root)
        (is (eq :killed (graph-db:store-stop-kind root))))
      (with-cj-boot ("boot-b")
        (is (eq :power-loss (graph-db:store-stop-kind root))))
      (%sfl-touch root "heap.dat")
      (is (= 1 (graph-db::flush-store-files root)))
      (graph-db::%take-marker-away root)
      (is (eq :clean (graph-db:store-stop-kind root)))
      (%sfl-touch root (concatenate 'string "tx/"
                                    graph-db::*log-in-doubt-name*))
      (is (eq :log-in-doubt (graph-db:store-stop-kind root))))))

(test a-recovering-open-that-fails-keeps-the-power-loss-verdict
  (with-sfl-copy (copy "boot-a")
    (with-cj-boot ("boot-b")
      (handler-bind ((graph-db:files-not-trusted-warning #'muffle-warning))
        (%oh-with-injected-failure 'graph-db::retire-log-at-open
          (signals error
            (open-graph :sfl-graph copy :buffer-pool-size 1000
                                        :if-not-closed :recover))))
      (is (eq :power-loss (graph-db:store-stop-kind copy))
          "the next open is told of the power loss again"))))

(test a-memory-open-that-fails-keeps-the-power-loss-verdict
  (with-temp-directory (dir)
    (with-temp-directory (lost)
      (%sfl-reset)
      (let ((root (namestring dir)) (copy (namestring lost)))
        (with-cj-boot ("boot-a")
          (let ((g (graph-db::make-memory-graph :sfl-mem-graph root)))
            ;; Without the checkpoint its make took: nothing is
            ;; restored, and the files stay as they were found.
            (graph-db::%copy-directory-tree root lost
                                            :except '("checkpoints"))
            (close-graph g)))
        (with-cj-boot ("boot-b")
          (handler-bind ((graph-db:files-not-trusted-warning
                           #'muffle-warning))
            (%oh-with-injected-failure 'graph-db::install-views
              (signals error
                (graph-db::open-memory-graph :sfl-mem-graph copy))))
          (is (eq :power-loss (graph-db:store-stop-kind copy))))
        (collect-garbage)))))

(test a-memory-open-that-fails-after-its-restore-reads-as-killed
  ;; With a checkpoint the files beside the image are restored before
  ;; the open reads one: they are whole then, whatever fails after,
  ;; and the next open has nothing to restore (GH #10120).
  (with-temp-directory (dir)
    (with-temp-directory (lost)
      (%sfl-reset)
      (let ((root (namestring dir)) (copy (namestring lost)))
        (with-cj-boot ("boot-a")
          (let ((g (graph-db::make-memory-graph :sfl-mem-graph root)))
            (graph-db::%copy-directory-tree root lost)
            (close-graph g)))
        (with-cj-boot ("boot-b")
          (is (eq :power-loss (graph-db:store-stop-kind copy)))
          (%oh-with-injected-failure 'graph-db::install-views
            (signals error
              (graph-db::open-memory-graph :sfl-mem-graph copy)))
          (is (eq :killed (graph-db:store-stop-kind copy)))
          (is (equal '(:killed nil)
                     (multiple-value-list
                      (graph-db:store-open-finding copy)))))
        (collect-garbage)))))

(test a-marker-is-replaced-by-a-rename
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%oh-leave-marker root)
      (let* ((events (%sfl-events
                      (lambda () (graph-db::%write-marker root))))
             (tmp (%sfl-position events :file ".dirty.tmp"))
             (renamed (%sfl-position events :rename ".dirty")))
        (is-true (and tmp renamed (< tmp renamed))
                 "written beside it, flushed, then renamed: ~S" events)
        (is (equal (list :directory root) (car (last events)))))
      (is-true (nth-value 2 (graph-db::%read-marker root))))))

(test an-open-whose-marker-cannot-be-flushed-leaves-the-store-clean
  (with-temp-directory (dir)
    (let ((root (namestring dir)))
      (%sfl-store root)
      (signals error
        (with-failing-flush (".dirty")
          (open-graph :sfl-graph root :buffer-pool-size 1000)))
      (is (eq :clean (graph-db:store-stop-kind root)))
      (let ((g (open-graph :sfl-graph root :buffer-pool-size 1000)))
        (is (equal '("kept") (%sfl-labels g)))
        (close-graph g :snapshot-p nil))
      (collect-garbage))))

(test an-open-of-a-folder-that-holds-no-store-writes-nothing-there
  (with-temp-directory (dir)
    (%sfl-reset)
    (let ((root (namestring dir)) (events '()))
      (%sfl-touch root "someone/elses.dat")
      (signals error
        (with-flushes-recorded (events)
          (open-graph :sfl-graph root :buffer-pool-size 1000)))
      (is (equal '("someone")
                 (graph-db::%posix-directory-names root))
          "no marker, and nothing else, is left there")
      (is (null events) "and nothing there was flushed: ~S" events)
      (collect-garbage))))

#+(and sbcl (not win32))
(test a-close-passes-over-what-it-cannot-open
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (g (%sfl-rich-store root))
           (closed-dir (concatenate 'string root "lost+found"))
           (closed-file (%sfl-touch root "not-ours.dat"))
           (pipe (concatenate 'string root "a-pipe")))
      (if (zerop (sb-posix:getuid))
          (progn (close-graph g :snapshot-p nil)
                 (skip "root opens everything"))
          (unwind-protect
               (progn
                 (ensure-directories-exist
                  (concatenate 'string closed-dir "/"))
                 (sb-posix:chmod closed-dir 0)
                 (sb-posix:chmod closed-file 0)
                 (sb-posix:mkfifo pipe #o600)
                 (finishes (close-graph g :snapshot-p nil))
                 (is (eq :clean (graph-db:store-stop-kind root))))
            (sb-posix:chmod closed-dir #o700)
            (sb-posix:chmod closed-file #o600)))
      (collect-garbage))))

(test a-type-s-line-found-after-a-failed-flush-is-flushed-first
  (with-temp-directory (dir)
    (let* ((root (namestring dir))
           (r (graph-db::open-type-registry root))
           (events '()))
      (signals error
        (with-failing-flush ("type-registry.log")
          (graph-db::registry-intern r 'sfl-reg-d :vertex)))
      (signals error
        (with-failing-flush ("type-registry.log")
          (graph-db::registry-intern r 'sfl-reg-d :vertex)))
      (with-flushes-recorded (events)
        (graph-db::registry-intern r 'sfl-reg-d :vertex))
      (is-true (%sfl-flushed-p events :file "type-registry.log")
               "the line the retry found in the file is flushed before ~
                its id is given"))))

(test a-store-s-line-found-after-a-failed-flush-is-flushed-first
  (with-temp-directory (sys)
    (let ((graph-db::*system-directory* (namestring sys))
          (graph-db::*store-registry* nil)
          (events '()))
      (signals error
        (with-failing-flush ("store-registry.log")
          (store-registry-intern :sfl-store-d)))
      (signals error
        (with-failing-flush ("store-registry.log")
          (store-registry-intern :sfl-store-d)))
      (with-flushes-recorded (events)
        (store-registry-intern :sfl-store-d))
      (is-true (%sfl-flushed-p events :file "store-registry.log")))))
