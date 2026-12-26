;;;; Master test suite and shared fixtures for graph-db.

(in-package #:graph-db/test)

(def-suite graph-db-suite
  :description "All graph-db unit tests.")

(defparameter *slow-suites*
  '(system-restore-suite detach-suite type-id-width-suite)
  "The suites the fast CI tier skips: 71% of this suite's wall time for 8%
of its checks, all of it building and tearing down on-disk stores
(measured 2026-09-04).  Keep this beside the suites, not in the workflow,
so marking a new slow one is a one-line change here.  docs/ci.md has the
numbers; GH #340 is the ticket to make them fast enough to delete this.")

(defun suite-children (suite-name)
  "The immediate child test and suite names of SUITE-NAME, in run order.
A fresh list: FIVEAM runs a suite from the very list this copies, so a
caller that mutated it would change the run."
  (copy-list (fiveam::%test-names (fiveam::tests (get-test suite-name)))))

(defun call-with-suites-excluded (names thunk &key (parent 'graph-db-suite))
  "Call THUNK with NAMES detached from PARENT's child list, restoring it
however THUNK exits.  A name PARENT does not carry is refused: a typo, or
a suite renamed out from under *SLOW-SUITES*, would otherwise exclude
nothing and merely look like a fast run (GH #340)."
  (let* ((bundle (fiveam::tests (get-test parent)))
         (saved (copy-list (fiveam::%test-names bundle))))
    (dolist (n names)
      (unless (member n saved)
        (error "~S is not a child of ~S, so it cannot be excluded." n parent)))
    (unwind-protect
         (progn
           (setf (fiveam::%test-names bundle)
                 (remove-if (lambda (n) (member n names)) saved))
           (funcall thunk))
      (setf (fiveam::%test-names bundle) saved))))

(defmacro with-suites-excluded ((names &key (parent ''graph-db-suite))
                                &body body)
  "Run BODY with the suites NAMES evaluates to detached from PARENT."
  `(call-with-suites-excluded ,names (lambda () ,@body) :parent ,parent))

(defun run-tests (&key exclude)
  "Run the graph-db test suite.  Returns T when every test passed.
EXCLUDE names child suites to skip -- (asdf:test-system :graph-db/fast-test)
passes *SLOW-SUITES*; (asdf:test-system :graph-db) passes nothing and runs
everything."
  ;; The storage layers log prolifically at :debug/:info; keep test output
  ;; to genuine problems.
  (log:config :error)
  ;; ECL caps its GC heap conservatively; running the whole suite in one image
  ;; (many graphs + MVCC version retention + buffer pools) exceeds the default
  ;; and aborts with EXT:STORAGE-EXHAUSTED.  Raise the ceiling (a limit, not a
  ;; reservation) so the suite fits.  SBCL/CCL grow their heaps automatically.
  #+ecl (ext:set-limit 'ext:heap-size (* 6 1024 1024 1024))
  ;; Type-ids come from the system-wide registry, so a system directory is
  ;; mandatory for every store the suite opens (GH #186).  One directory for
  ;; the whole run, which is the shape a real system has: many stores, one
  ;; registry.  Tests that need their own bind GRAPH-DB::*SYSTEM-DIRECTORY*
  ;; themselves.
  (let* ((system-dir (make-temp-directory))
         (graph-db::*system-directory* (namestring system-dir))
         (graph-db::*type-registry* nil))
    (unwind-protect
         (let ((results (if exclude
                            (with-suites-excluded (exclude)
                              (run 'graph-db-suite))
                            (run 'graph-db-suite))))
           (explain! results)
           (results-status results))
      ;; Everything this run scratched -- system-dir included -- lives
      ;; under the shared per-run parent; drop it whole (GH #214).
      (graph-db-test-scratch:cleanup-scratch-run))))

;;; ---------------------------------------------------------------------------
;;; Temp-file fixtures
;;;
;;; The storage layers all live in mmap'd files, so each test needs a
;;; private scratch directory that is reliably torn down afterwards.
;;; All scratch lives under GRAPH-DB-TEST-SCRATCH's per-run parent, which
;;; also sweeps stale trees from killed runs (GH #214).
;;; ---------------------------------------------------------------------------

(defun make-temp-directory ()
  "Create and return a fresh, unique scratch directory pathname."
  (graph-db-test-scratch:make-scratch-directory "graph-db-test"))

(defun make-temp-file-name (prefix type)
  "A unique, not-yet-created scratch file pathname (PREFIX-<tag>.TYPE)."
  (graph-db-test-scratch:make-scratch-file-name prefix type))

(defun %truncate-file (path length)
  "ftruncate(2) PATH to LENGTH: extends with a hole that owns no block
(#434; posix-tests and detach-tests use it)."
  (let ((fd (graph-db::%posix-open path graph-db::+o-rdwr+)))
    (unwind-protect (graph-db::%posix-ftruncate fd length)
      (graph-db::%posix-close fd))))

(defun %make-sparse-file (path)
  "Make PATH an empty file that may have holes: open it with :IF-EXISTS
:OVERWRITE (GH #10003)."
  (graph-db::%create-sparse-file path))

(defun %make-directory-link (target link)
  "Make LINK a symbolic link to the directory TARGET, native paths.
Returns false where this user may not."
  #-win32
  (zerop (nth-value 2 (uiop:run-program (list "ln" "-s" target link)
                                        :ignore-error-status t)))
  #+win32 (graph-db-test-scratch::%windows-link target link 3))

(defun %w32-occupy (address length)
  "Take LENGTH bytes of memory at ADDRESS that are not the engine's, to
read and write.  Returns where they landed; %W32-VACATE gives them back."
  ;; A hint on POSIX, never MAP_FIXED: a test must not clobber anything.
  #-win32
  (graph-db::%posix-mmap (cffi:make-pointer address) length
                         (logior graph-db::+prot-read+ graph-db::+prot-write+)
                         (logior graph-db::+map-private+
                                 graph-db::+map-anonymous+)
                         -1 0)
  #+win32
  (cffi:foreign-funcall "VirtualAlloc" :uint64 address :uint64 length
                                       :uint32 #x3000 ; reserve, commit
                                       :uint32 4      ; read and write
                                       :pointer))

(defun %w32-vacate (pointer length)
  #-win32 (graph-db::%posix-munmap pointer length)
  #+win32 (progn length
                 (cffi:foreign-funcall "VirtualFree" :pointer pointer
                                                     :uint64 0
                                                     :uint32 #x8000 :int)))

(defun %delete-temp-directory (dir)
  (graph-db-test-scratch:delete-scratch-tree dir))

(defmacro with-temp-directory ((var) &body body)
  "Bind VAR to a fresh scratch directory, run BODY, then delete the tree."
  `(let ((,var (make-temp-directory)))
     (unwind-protect (progn ,@body)
       (%delete-temp-directory ,var))))

(defun unpack-fixture (name directory &rest options)
  "Unpack tests/fixtures/NAME into DIRECTORY, made if needed; OPTIONS go to
tar.  Neither path is an argument of its: Windows' own tar loses the letters
outside the system's code page (GH #10010)."
  (ensure-directories-exist directory)
  (uiop:run-program (append '("tar") options '("-xzf" "-"))
                    :input (asdf:system-relative-pathname
                            :graph-db/test
                            (concatenate 'string "tests/fixtures/" name))
                    :directory directory
                    :output t :error-output t))

(defun leave-last-commit-to-replay (g)
  "Have the next open of G, a closed store with a commit log, apply its
last commit again: the highest id applied is put back to one below that
commit's, as a kill between its append and its apply leaves it (GH
#10077).  => that commit's id."
  (let* ((log (graph-db::open-commit-log
               (graph-db::persistent-transaction-directory g)))
         (last (graph-db::commit-log-highest-id log))
         (octets (graph-db::make-byte-vector 8)))
    (graph-db::close-commit-log log)
    (assert (plusp last) () "~A's log holds no commit" g)
    (graph-db::serialize-uint64 octets (1- last) 0)
    (with-open-file (out (graph-db::highest-transaction-id-file g)
                         :direction :output :if-exists :supersede
                         :element-type '(unsigned-byte 8))
      (write-sequence octets out))
    last))

(defun collect-garbage ()
  "Force a full GC.  This reclaims Lisp-heap objects only -- index-list
structs, buffer-pool entries, node instances -- not mmap'd regions (those
are freed by MUNMAP-FILE, not GC).  Each graph creates plenty of the former
per test; without reclaiming between tests, a whole suite run in one image
exhausts the default heap.  (Before #166, a type-index alone preallocated
65536 index-list structs per type table -- no longer true, but many tests
per image still adds up.)"
  #+sbcl (sb-ext:gc :full t)
  #+ccl (ccl:gc)
  #+lispworks (hcl:gc-all)
  #+ecl (ext:gc t))

(defmacro with-temp-memory ((var &key (size '(* 1024 1024 64))) &body body)
  "Bind VAR to a freshly created MEMORY backed by a temp file, run BODY,
then close it and remove the scratch directory."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,var (create-memory (namestring (merge-pathnames "heap.dat" ,dir))
                                  ,size)))
         (unwind-protect (progn ,@body)
           (ignore-errors (close-memory ,var)))))))

(defmacro with-temp-lhash ((var &rest make-args) &body body)
  "Bind VAR to a freshly created LHASH rooted in a temp directory, run
BODY, then close it and remove the scratch directory.  MAKE-ARGS are
passed through to MAKE-LHASH (e.g. :buckets 4)."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,var (make-lhash :location ,dir ,@make-args)))
         (unwind-protect (progn ,@body)
           (ignore-errors (close-lhash ,var)))))))

(defmacro with-temp-type-index ((idx-var heap-var &key (size '(* 1024 1024 16)))
                                &body body)
  "Bind HEAP-VAR to a temp heap and IDX-VAR to a fresh type-index backed by
a table file in the same scratch directory; tear both down afterwards."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,heap-var (create-memory
                          (namestring (merge-pathnames "heap.dat" ,dir))
                          ,size))
              (,idx-var (make-type-index
                         (namestring (merge-pathnames "type-index.dat" ,dir))
                         ,heap-var)))
         (unwind-protect (progn ,@body)
           (ignore-errors (close-type-index ,idx-var))
           (ignore-errors (close-memory ,heap-var))
           (collect-garbage))))))

;;; ---------------------------------------------------------------------------
;;; UUID-key helpers (16-byte octet vectors, as used for node ids)
;;; ---------------------------------------------------------------------------

(defun key-in-list-p (uuid il)
  "True if UUID (a 16-byte octet vector) is a live member of index-list IL."
  (index-list-member-p uuid il))

(defun index-list-keys (il)
  "The live keys of index-list IL, in order."
  (map-index-list (lambda (id) (copy-seq id)) il :collect-p t))

;;; ---------------------------------------------------------------------------
;;; Full on-disk graph fixture
;;;
;;; A graph couples a heap, indexes, vertex/edge tables and a schema, all in
;;; a directory.  WITH-TEST-GRAPH builds a fresh one (of the name the
;;; integration schema is defined against) in a temp directory, binds *graph*,
;;; and tears it down (no snapshot needed for throwaway data).
;;; ---------------------------------------------------------------------------

(defparameter *integration-graph-name* :graph-db-integration-test)

(defun %drop-functor (name arity)
  "Remove the user functor NAME/ARITY if it is registered."
  (let ((f (lookup-functor (make-functor-symbol name arity))))
    (when f (delete-functor f))))

(defmacro with-dropped-functors ((&rest name-arities) &body body)
  "BODY with each (NAME ARITY) user functor dropped before and after:
asserted functors are image-global.  The CI- and TB- copies in the
clause-indexing and tabling suites predate it (GH #123)."
  `(progn
     ,@(loop for (n a) in name-arities collect `(%drop-functor ',n ,a))
     (unwind-protect (progn ,@body)
       ,@(loop for (n a) in name-arities collect `(%drop-functor ',n ,a)))))

(defmacro with-test-graph ((g) &body body)
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let ((,g (make-graph *integration-graph-name*
                             (namestring ,dir)
                             :buffer-pool-size 1000)))
         (unwind-protect
              (let ((*graph* ,g))
                ,@body)
           (ignore-errors (close-graph ,g :snapshot-p nil))
           (collect-garbage))))))

;;; ---------------------------------------------------------------------------
;;; Skip-list construction helper
;;;
;;; Skip lists need a heap plus a full complement of key/value
;;; serializers and comparators.  This builds an integer-keyed list with
;;; fixnum sentinels.
;;; ---------------------------------------------------------------------------

(defun make-integer-skip-list (heap &key duplicates-allowed-p)
  "Return an integer-keyed skip list over HEAP."
  (make-skip-list :heap heap
                  :head-key most-negative-fixnum
                  :head-value 0
                  :tail-key most-positive-fixnum
                  :tail-value 0
                  :key-equal '=
                  :key-comparison '<
                  :key-serializer 'serialize
                  :key-deserializer 'deserialize
                  :value-serializer 'serialize
                  :value-deserializer 'deserialize
                  :value-equal 'equal
                  :duplicates-allowed-p duplicates-allowed-p))

;;; ---------------------------------------------------------------------------
;;; Failures put into the engine
;;; ---------------------------------------------------------------------------

(defun call-with-engine-function (name wrap thunk)
  "Call THUNK while the engine's function NAME is (WRAP old), in every
thread.  NAME must not be inline."
  (let ((old (fdefinition name)))
    (unwind-protect
         (progn (setf (fdefinition name) (funcall wrap old))
                (funcall thunk))
      (setf (fdefinition name) old))))

(defmacro with-lost-flushes ((path test) &body body)
  "Run BODY while the flush of a mapped file fails when TEST, a form over
its PATH, is true."
  (let ((old (gensym "OLD")) (file (gensym "FILE")) (args (gensym "ARGS")))
    `(call-with-engine-function
      'graph-db::sync-region
      (lambda (,old)
        (lambda (,file &rest ,args)
          (if (let ((,path (namestring (graph-db::m-path ,file)))) ,test)
              -1
              (apply ,old ,file ,args))))
      (lambda () ,@body))))
