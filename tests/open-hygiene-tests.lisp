;;;; Coverage for two open-path hygiene fixes:
;;;;
;;;;  - GH #222: a slashless LOCATION namestring used to keep LOCATION as a
;;;;    FILE pathname, so every sidecar built with
;;;;    (MAKE-PATHNAME :defaults (LOCATION GRAPH)) landed in the store's
;;;;    PARENT directory instead of inside it.
;;;;  - GH #224: a MAKE-GRAPH/OPEN-GRAPH call that fails partway through used
;;;;    to leak every fd it had already opened, leaked open vector segments
;;;;    and a replication listener/thread, could leave the graph half-
;;;;    registered in *GRAPHS*, and could delete a .dirty marker even after
;;;;    recovery/rebuild had already mutated the store (review round 1: C1,
;;;;    I2, I2b, I3).
;;;;
;;;; Both fixes live in graph.lisp; see %ABORT-GRAPH-OPEN, %GRAPH-OPEN-STATE
;;;; and the MAKE-GRAPH/OPEN-GRAPH LOCATION-normalization comments there.

(in-package #:graph-db/test)

(def-suite open-hygiene-suite
  :description "LOCATION normalization and aborted-open fd hygiene."
  :in graph-db-suite)

(in-suite open-hygiene-suite)

;; A tiny schema of our own, so these tests don't share
;; *INTEGRATION-GRAPH-NAME*'s graph identity with the rest of the suite.
(def-vertex oh-thing () ((label :type string)) :oh-graph)
;; A :VECTOR-INDEX owner, for the vector-segment leak coverage (GH #224
;; review I2) -- same graph, so it shares OH-THING's schema/directory story.
(def-vertex oh-vec () ((embedding :vector-index t)) :oh-graph)

(defun %oh-embedding (dim base)
  (let ((v (make-array dim :element-type 'single-float)))
    (dotimes (i dim v) (setf (aref v i) (coerce (+ base (* 0.01 i))
                                                'single-float)))))

;;; ---------------------------------------------------------------------------
;;; fd-count helper
;;; ---------------------------------------------------------------------------

(defun %oh-fd-count ()
  "Open fd count for this process, via DIRECTORY over /proc/self/fd --
internally consistent across calls (a fixed small offset from the
readdir fd itself), which is all a before/after delta needs.
Linux-only (see the #-LINUX SKIP in every caller).  Symlink resolution
must stay OFF (GH #314): a pipe/socket fd's target (\"pipe:[8398]\")
is not a filesystem path -- ECL parses it as a pipe: host and errors,
SBCL silently drops the entry.  Unresolved, every fd is counted, so a
leaked socket moves this number too (shrinking the GH #224 M1 caveat);
the I2b coverage below still asserts call ordering."
  (length (directory "/proc/self/fd/*"
                     #+ccl :follow-links #-ccl :resolve-symlinks
                     nil)))

(defmacro %oh-skip-unless-linux (&body body)
  `(progn
     #-linux (skip "fd counting here is Linux-only (/proc/self/fd)")
     #+linux (progn ,@body)))

;;; ---------------------------------------------------------------------------
;;; Aborted-open injection: force one internal opener to signal, so
;;; MAKE-GRAPH/OPEN-GRAPH fail after several other components are already
;;; open.  MAKE-VEV-INDEX/OPEN-VEV-INDEX are the LAST resource MAKE-INSTANCE
;;; opens in both functions (vertex-table, edge-table, heap, indexes,
;;; ve-index-in and ve-index-out all precede it), so injecting there proves
;;; the abort path runs with real partial state already open.  Later tests
;;; inject at %REGISTER-OPEN-STORE and INSTALL-SECONDARY-INDEXES instead, to
;;; reach the GRAPH-branch of %ABORT-GRAPH-OPEN the early injection never
;;; exercises (GH #224 review I3).
;;; ---------------------------------------------------------------------------

(defmacro %oh-with-injected-failure (fn-name &body body)
  "Redefine the internal GRAPH-DB function named by FN-NAME (a symbol) to
unconditionally signal an error, run BODY, then always restore the
original definition -- even if BODY itself signals."
  (let ((orig (gensym "ORIG")) (fn (gensym "FN")))
    `(let* ((,fn ,fn-name)
            (,orig (fdefinition ,fn)))
       (unwind-protect
            (progn
              (setf (fdefinition ,fn)
                    (lambda (&rest args)
                      (declare (ignore args))
                      (error "GH #224 test: injected open failure")))
              ,@body)
         (setf (fdefinition ,fn) ,orig)))))

(defun %oh-dirty-file (path)
  (merge-pathnames ".dirty" (uiop:ensure-directory-pathname path)))

;;; ---------------------------------------------------------------------------
;;; GH #222
;;; ---------------------------------------------------------------------------

(test slashless-location-keeps-sidecars-inside-the-store
  "A slashless LOCATION namestring must not scatter .dirty/heap.dat/
schema.dat into the store's parent directory, and a graph created and
read that way must reopen and read back correctly (GH #222)."
  (with-temp-directory (dir)
    ;; The store's actual parent (the #214 run parent), NOT the temp
    ;; root -- that is where a slashless location would scatter files.
    (let* ((parent (uiop:pathname-parent-directory-pathname dir))
           (slashless (string-right-trim "/" (namestring dir)))
           id)
      (let ((g (make-graph :oh-graph slashless :buffer-pool-size 1000)))
        (is (probe-file (%oh-dirty-file slashless))
            "~A/.dirty must exist while the graph is open" slashless)
        (is (not (probe-file (merge-pathnames ".dirty" parent)))
            "no .dirty must leak into the parent directory")
        (let ((*graph* g))
          (with-transaction ()
            (setq id (id (make-oh-thing :label "inside")))))
        (close-graph g :snapshot-p nil))
      (is (probe-file (merge-pathnames
                        "heap.dat"
                        (uiop:ensure-directory-pathname slashless)))
          "heap.dat must exist inside the store directory")
      (is (not (probe-file (merge-pathnames "heap.dat" parent)))
          "heap.dat must not leak into the parent directory")
      (is (not (probe-file (merge-pathnames "schema.dat" parent)))
          "schema.dat must not leak into the parent directory")
      (let ((g2 (open-graph :oh-graph slashless :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* g2))
               (is (string= "inside" (slot-value (lookup-vertex id) 'label))
                   "data written under the slashless location must survive ~
                    a reopen through the same slashless string"))
          (close-graph g2 :snapshot-p nil))))
    (collect-garbage)))

;;; ---------------------------------------------------------------------------
;;; GH #224 -- early injection (before MAKE-INSTANCE returns; GRAPH is NIL
;;; throughout the abort, so these only exercise %ABORT-GRAPH-OPEN's RAW-list
;;; branch, not its GRAPH-slot branch).
;;; ---------------------------------------------------------------------------

(test aborted-make-graph-does-not-leak-fds
  "Ten aborted MAKE-GRAPH calls, each failing after most of its resources
are already open, must not leak fds and must not half-register the graph
(GH #224)."
  (%oh-skip-unless-linux
    (with-temp-directory (dir)
      (let* ((path (namestring dir))
             (before (%oh-fd-count)))
        (is (plusp before) "fd counting looks broken (0 fds reported)")
        (%oh-with-injected-failure 'graph-db::make-vev-index
          (dotimes (i 10)
            (signals error
              (make-graph :oh-graph
                          (format nil "~A/g~D/" path i)
                          :buffer-pool-size 1000))))
        (let ((after (%oh-fd-count)))
          (is (<= after (+ before 3))
              "fd count grew from ~D to ~D across 10 aborted make-graph ~
               calls"
              before after))
        (is (null (graph-db:lookup-graph :oh-graph))
            "an aborted make-graph must not leave a half-registered graph"))
      (collect-garbage))))

(test aborted-open-graph-does-not-leak-fds
  "Ten aborted OPEN-GRAPH calls against a valid, cleanly-closed store must
not leak fds, must not half-register the graph, and must not corrupt the
store -- a subsequent un-injected OPEN-GRAPH still succeeds and reads the
data back (GH #224)."
  (%oh-skip-unless-linux
    (with-temp-directory (dir)
      (let* ((path (namestring dir)) id)
        (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq id (id (make-oh-thing :label "survives")))))
          (close-graph g :snapshot-p nil))
        (let ((before (%oh-fd-count)))
          (is (plusp before) "fd counting looks broken (0 fds reported)")
          (%oh-with-injected-failure 'graph-db::open-vev-index
            (dotimes (i 10)
              (signals error
                (open-graph :oh-graph path :buffer-pool-size 1000))))
          (let ((after (%oh-fd-count)))
            (is (<= after (+ before 3))
                "fd count grew from ~D to ~D across 10 aborted open-graph ~
                 calls"
                before after)))
        (is (null (graph-db:lookup-graph :oh-graph))
            "an aborted open-graph must not leave a half-registered graph")
        (let ((g2 (open-graph :oh-graph path :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (is (string= "survives" (slot-value (lookup-vertex id)
                                                      'label))
                     "a subsequent un-injected open-graph must still read ~
                      back data written before the aborted opens"))
            (close-graph g2 :snapshot-p nil))))
      (collect-garbage))))

;;; ---------------------------------------------------------------------------
;;; GH #224 -- late injection: GRAPH is fully constructed, registered, and
;;; (for the OPEN-GRAPH case) past the point recovery/rebuild can mutate the
;;; store, before the injected failure fires.  These are what the early
;;; tests above cannot reach: %ABORT-GRAPH-OPEN's GRAPH-slot branch, the
;;; .dirty MUTATED-gated deletion rule (review C1), and the vector-segment /
;;; replication-ordering cleanup (review I2 / I2b).
;;; ---------------------------------------------------------------------------

(test aborted-make-graph-late-registration-cleans-up
  "A MAKE-GRAPH aborted at %REGISTER-OPEN-STORE -- GRAPH fully built, every
fd open, but nothing that writes against a PRE-EXISTING store's heap has
run (a fresh MAKE-GRAPH has no prior state to leave stale) -- must close
every resource, deregister, and delete the .dirty marker THIS open wrote,
so a subsequent OPEN-GRAPH succeeds directly with no recovery step (GH
#224 review C1, I3)."
  (%oh-skip-unless-linux
    (with-temp-directory (dir)
      (let* ((path (namestring dir))
             (before (%oh-fd-count)))
        (%oh-with-injected-failure 'graph-db::%register-open-store
          (signals error
            (make-graph :oh-graph path :buffer-pool-size 1000)))
        (let ((after (%oh-fd-count)))
          (is (<= after (+ before 3))
              "fd count grew from ~D to ~D across one late-aborted ~
               make-graph"
              before after))
        (is (null (graph-db:lookup-graph :oh-graph))
            "an aborted make-graph must not leave a half-registered graph")
        (is (not (probe-file (%oh-dirty-file path)))
            "nothing mutating ran, so .dirty (this open's own) must be ~
             gone -- otherwise a later open would wrongly demand recovery")
        (let ((g (open-graph :oh-graph path :buffer-pool-size 1000)))
          (is (graph-db::graph-open-p g)
              "the recovered store must open cleanly")
          (close-graph g :snapshot-p nil)))
      (collect-garbage))))

(test aborted-open-graph-early-registration-deletes-dirty
  "An OPEN-GRAPH aborted at %REGISTER-OPEN-STORE -- before recovery/rebuild
(GC-HEAP, RECOVER-TRANSACTIONS, etc.) has run, so nothing mutated the
store past what the previous CLOSE-GRAPH already made durable -- must
delete the .dirty marker THIS open wrote, and a subsequent OPEN-GRAPH must
succeed with no separate recovery step (GH #224 review C1, I3)."
  (%oh-skip-unless-linux
    (with-temp-directory (dir)
      (let* ((path (namestring dir)) id)
        (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq id (id (make-oh-thing :label "early")))))
          (close-graph g :snapshot-p nil))
        (let ((before (%oh-fd-count)))
          (%oh-with-injected-failure 'graph-db::%register-open-store
            (signals error
              (open-graph :oh-graph path :buffer-pool-size 1000)))
          (let ((after (%oh-fd-count)))
            (is (<= after (+ before 3))
                "fd count grew from ~D to ~D across one late-aborted ~
                 open-graph"
                before after)))
        (is (null (graph-db:lookup-graph :oh-graph))
            "an aborted open-graph must not leave a half-registered graph")
        (is (not (probe-file (%oh-dirty-file path)))
            "nothing mutating ran, so .dirty (this open's own) must be ~
             gone")
        (let ((g2 (open-graph :oh-graph path :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (is (string= "early" (slot-value (lookup-vertex id)
                                                   'label))
                     "the un-injected reopen must still read back the ~
                      data, with no manual recovery step needed"))
            (close-graph g2 :snapshot-p nil))))
      (collect-garbage))))

(test aborted-open-graph-late-injection-retains-dirty-when-mutated
  "An OPEN-GRAPH aborted at INSTALL-SECONDARY-INDEXES -- well past
GC-HEAP/RECOVER-TRANSACTIONS/REBUILD-SPATIAL-INDEXES/REBUILD-UNIQUE-
INDEXES, all of which can write against the store's heap -- must NOT
delete .dirty: the store now genuinely needs recovery, and a later open
adopting the OLD index roots against this now-mutated heap (with no
recovery pass to catch the mismatch) would be silently wrong (GH #224
review C1).  Once a recovery step clears .dirty (simulated here by
deleting it directly, mirroring what a real operator's recovery run
would leave behind), a following OPEN-GRAPH succeeds and the data
survives."
  (%oh-skip-unless-linux
    (with-temp-directory (dir)
      (let* ((path (namestring dir)) id)
        (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq id (id (make-oh-thing :label "recovered")))))
          (close-graph g :snapshot-p nil))
        (let ((before (%oh-fd-count)))
          (%oh-with-injected-failure 'graph-db::install-secondary-indexes
            (signals error
              (open-graph :oh-graph path :buffer-pool-size 1000)))
          (let ((after (%oh-fd-count)))
            (is (<= after (+ before 3))
                "fd count grew from ~D to ~D across one late-aborted ~
                 open-graph"
                before after)))
        (is (null (graph-db:lookup-graph :oh-graph))
            "an aborted open-graph must not leave a half-registered graph")
        (is (probe-file (%oh-dirty-file path))
            "mutating steps ran -- .dirty must remain so a later open ~
             demands recovery rather than silently reopening")
        (signals error
          (open-graph :oh-graph path :buffer-pool-size 1000))
        ;; The operator's recovery step: clear the sentinel.
        (delete-file (%oh-dirty-file path))
        (let ((g2 (open-graph :oh-graph path :buffer-pool-size 1000)))
          (unwind-protect
               (let ((*graph* g2))
                 (is (string= "recovered" (slot-value (lookup-vertex id)
                                                       'label))
                     "after recovery, a following open-graph must still ~
                      read back data written before the aborted opens"))
            (close-graph g2 :snapshot-p nil))))
      (collect-garbage))))

(test aborted-open-graph-closes-vector-segments
  "An OPEN-GRAPH aborted after RESTORE-VECTOR-SEGMENTS has opened a
segment -- which marks the on-disk clean flag DIRTY the moment it opens,
regardless of whether it will rebuild -- must close that segment during
the abort (setting the flag back to clean) exactly like CLOSE-GRAPH's own
MAPHASH over VECTOR-SEGMENTS does.  Otherwise the segment leaks its fd
and, worse, the NEXT open finds the flag still dirty and pays a full
rebuild-from-nodes it never needed (GH #224 review I2)."
  (%oh-skip-unless-linux
    (with-temp-directory (dir)
      (let* ((path (namestring dir)) id)
        (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
          (let ((*graph* g))
            (with-transaction ()
              (setq id (id (make-oh-vec :embedding (%oh-embedding 8 1.0))))))
          (close-graph g :snapshot-p nil))
        (let ((before (%oh-fd-count)))
          (%oh-with-injected-failure 'graph-db::install-secondary-indexes
            (signals error
              (open-graph :oh-graph path :buffer-pool-size 1000)))
          (let ((after (%oh-fd-count)))
            (is (<= after (+ before 3))
                "fd count grew from ~D to ~D across one late-aborted ~
                 open-graph (vector segment left open?)"
                before after)))
        (delete-file (%oh-dirty-file path))
        (let ((rebuild-warned nil))
          (handler-bind
              ((warning (lambda (c)
                          (when (search "not closed cleanly"
                                        (princ-to-string c))
                            (setq rebuild-warned t))
                          (muffle-warning c))))
            (let ((g2 (open-graph :oh-graph path :buffer-pool-size 1000)))
              (unwind-protect
                   (let ((*graph* g2))
                     (is (not rebuild-warned)
                         "the vector segment must have been closed cleanly ~
                          by the abort -- a dirty-segment rebuild warning ~
                          means it leaked open")
                     (is (equalp (%oh-embedding 8 1.0)
                                 (slot-value (lookup-vertex id) 'embedding))
                         "the embedding must survive the aborted-then- ~
                          recovered reopen"))
                (close-graph g2 :snapshot-p nil))))))
      (collect-garbage))))

(test aborted-open-graph-stops-replication-before-other-teardown
  "%ABORT-GRAPH-OPEN must call STOP-REPLICATION before any other teardown
step -- specifically before CLOSE-REPLICATION-LOG -- so a master's
accept-loop thread and listening socket are torn down before anything
referencing the graph's mmaps is closed; otherwise a retried open on the
same port fails EADDRINUSE (GH #224 review I2b).  STOP-REPLICATION and
CLOSE-REPLICATION-LOG are both temporarily wrapped with call-order spies
rather than exercised through a real master listener, to keep this
regression fast and independent of networking."
  (with-temp-directory (dir)
    (let* ((path (namestring dir)) (order nil))
      (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
        (close-graph g :snapshot-p nil))
      (let ((orig-stop (fdefinition 'graph-db::stop-replication))
            (orig-log (fdefinition 'graph-db::close-replication-log)))
        (unwind-protect
             (progn
               (setf (fdefinition 'graph-db::stop-replication)
                     (lambda (g)
                       (push :stop-replication order)
                       (funcall orig-stop g)))
               (setf (fdefinition 'graph-db::close-replication-log)
                     (lambda (g)
                       (push :close-replication-log order)
                       (funcall orig-log g)))
               (%oh-with-injected-failure 'graph-db::install-secondary-indexes
                 (signals error
                   (open-graph :oh-graph path :buffer-pool-size 1000))))
          (setf (fdefinition 'graph-db::stop-replication) orig-stop)
          (setf (fdefinition 'graph-db::close-replication-log) orig-log)
          (ignore-errors (delete-file (%oh-dirty-file path)))))
      (setf order (nreverse order))
      (is (member :stop-replication order)
          "stop-replication must run during the abort")
      (is (member :close-replication-log order)
          "close-replication-log must run during the abort")
      (is (< (position :stop-replication order)
             (position :close-replication-log order))
          "stop-replication must run BEFORE close-replication-log"))
    (collect-garbage)))

;;; ---------------------------------------------------------------------------
;;; GH #246: .dirty hygiene -- MAKE-GRAPH refuses upfront, the refusal is a
;;; named condition, and CLOSE-GRAPH tolerates a marker deleted mid-session.
;;; ---------------------------------------------------------------------------

(test make-graph-refuses-dirty-location-before-side-effects
  "MAKE-GRAPH on a directory already carrying .dirty must signal
STORE-NOT-CLOSED-CLEANLY-ERROR before creating ANYTHING -- previously it
created heap.dat, both lhash tables, indexes.dat and the three index
directories before dying on a raw FILE-ERROR (GH #246)."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (with-open-file (out (%oh-dirty-file path) :direction :output
                           :if-does-not-exist :create)
        (format out "~S" (get-universal-time)))
      (signals store-not-closed-cleanly-error
        (make-graph :oh-graph path :buffer-pool-size 1000))
      (is (null (uiop:subdirectories dir))
          "the refused MAKE-GRAPH must not have created any directory")
      (let ((files (uiop:directory-files dir)))
        (is (and (= 1 (length files))
                 (string= ".dirty" (file-namestring (first files))))
            "the refused MAKE-GRAPH must have left only .dirty, got ~S"
            files))
      (is (null (graph-db:lookup-graph :oh-graph))
          "the refused MAKE-GRAPH must not have registered a graph"))))

(test opening-without-the-schema-loaded-fails-clearly-and-strands-nothing
  "GH #144.  A graph opened in an image that never loaded its DEF-VERTEX
forms died with a bare CLASS-NOT-FOUND-ERROR from GC-HEAP's node sweep
and stranded .dirty -- so the NEXT open demanded recovery for a store
that was never corrupt.  Now the reopen pre-flights the restored schema:
the error names the graph, the missing types and the actual cause, and
.dirty is not left behind.  Simulated by removing the class between a
clean close and the reopen -- what a fresh image looks like."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
        (let ((*graph* g))
          (with-transaction () (make-oh-thing :label "survivor")))
        (close-graph g :snapshot-p nil))
      (unwind-protect
           (progn
             (setf (find-class 'oh-thing) nil)
             (let ((c (handler-case
                          (let ((g (open-graph :oh-graph path
                                               :buffer-pool-size 1000)))
                            ;; a wrong success must not strand live mmaps
                            (close-graph g :snapshot-p nil)
                            nil)
                        (schema-classes-not-loaded (c) c))))
               (is-true c "the clear condition, not CLASS-NOT-FOUND")
               (when c
                 (is (member 'oh-thing (graph-db::scnl-missing c))
                     "the missing type is named"))
               (is (null (probe-file (%oh-dirty-file path)))
                   "a failed open strands no .dirty")))
        ;; Restore the class for every later test in this image.
        (eval '(def-vertex oh-thing () ((label :type string)) :oh-graph)))
      ;; With the schema back, the same store opens and reads clean.
      (let ((g (open-graph :oh-graph path :buffer-pool-size 1000)))
        (unwind-protect
             (is (= 1 (length (map-vertices 'identity g
                                            :vertex-type 'oh-thing
                                            :collect-p t)))
                 "nothing was ever corrupt")
          (close-graph g :snapshot-p nil)))
      (collect-garbage))))

(test open-graph-dirty-refusal-is-named-with-location
  "OPEN-GRAPH's .dirty refusal must be STORE-NOT-CLOSED-CLEANLY-ERROR
whose STORE-NOT-CLOSED-LOCATION names the store (GH #246); the
documented recovery -- delete the marker and reopen -- still works."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
        (close-graph g :snapshot-p nil))
      (with-open-file (out (%oh-dirty-file path) :direction :output
                           :if-does-not-exist :create)
        (format out "~S" (get-universal-time)))
      (let ((refusal
              (handler-case
                  ;; A wrong success must not strand a registered graph
                  ;; with live mmaps -- close it before failing below.
                  (let ((g (open-graph :oh-graph path
                                       :buffer-pool-size 1000)))
                    (close-graph g :snapshot-p nil)
                    nil)
                (store-not-closed-cleanly-error (c) c))))
        (is-true refusal
                 "OPEN-GRAPH must refuse the dirty store with the named ~
                  condition")
        (when refusal
          (is (string= (namestring (uiop:ensure-directory-pathname path))
                       (namestring (store-not-closed-location refusal)))
              "the condition's LOCATION must name the store")))
      ;; The documented recovery procedure.
      (delete-file (%oh-dirty-file path))
      (let ((g2 (open-graph :oh-graph path :buffer-pool-size 1000)))
        (close-graph g2 :snapshot-p nil))
      (collect-garbage))))

(test close-graph-tolerates-missing-dirty-marker
  "A .dirty marker deleted mid-session must not make CLOSE-GRAPH signal
FILE-ERROR after its teardown has already succeeded: the close completes,
warns, and deregisters the graph (GH #246)."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (g (make-graph :oh-graph path :buffer-pool-size 1000))
           (warned nil))
      (delete-file (%oh-dirty-file path))
      (handler-bind ((dirty-marker-already-gone-warning
                       (lambda (c)
                         (setq warned t)
                         (muffle-warning c))))
        (close-graph g :snapshot-p nil))
      (is-true warned
               "CLOSE-GRAPH must warn about the already-missing marker")
      (is (null (graph-db:lookup-graph :oh-graph))
          "the close must still deregister the graph")
      (collect-garbage))))

;;; ---------------------------------------------------------------------------
;;; GH #230: the memory constructors share the #222/#224 exposure.  Same
;;; shapes as above, against MAKE-MEMORY-GRAPH/OPEN-MEMORY-GRAPH and
;;; %ABORT-MEMORY-GRAPH-OPEN (memory-graph.lisp).  GH #238's attach-before-
;;; replication ordering is covered at the end.
;;; ---------------------------------------------------------------------------

(def-vertex oh-mem-thing () ((label :type string)) :oh-mem-graph)

(test memgraph-slashless-location-keeps-sidecars-inside-the-store
  "A slashless LOCATION namestring must not scatter the memory graph's
sidecars (.dirty, schema.dat, graph.img, tx/) into the store's parent
directory, and the store must reopen and read back through the same
slashless string (GH #222/#230)."
  (with-temp-directory (dir)
    (let* ((parent (uiop:pathname-parent-directory-pathname dir))
           (inside (uiop:ensure-directory-pathname dir))
           (slashless (string-right-trim "/" (namestring dir)))
           id)
      (let ((g (graph-db::make-memory-graph :oh-mem-graph slashless)))
        (is (probe-file (%oh-dirty-file slashless))
            "~A/.dirty must exist while the graph is open" slashless)
        (is (not (probe-file (merge-pathnames ".dirty" parent)))
            "no .dirty must leak into the parent directory")
        (let ((*graph* g))
          (with-transaction ()
            (setq id (id (make-oh-mem-thing :label "inside")))))
        (let ((*graph* g))
          (close-graph g)))
      (is (probe-file (merge-pathnames "graph.img" inside))
          "the image checkpoint must land inside the store directory")
      (is (not (probe-file (merge-pathnames "graph.img" parent)))
          "graph.img must not leak into the parent directory")
      (is (not (probe-file (merge-pathnames "schema.dat" parent)))
          "schema.dat must not leak into the parent directory")
      (is (uiop:directory-exists-p (merge-pathnames "tx/" inside))
          "the journal directory must sit inside the store directory")
      (is (not (uiop:directory-exists-p (merge-pathnames "tx/" parent)))
          "the journal directory must not leak into the parent directory")
      (let ((g2 (graph-db::open-memory-graph :oh-mem-graph slashless)))
        (unwind-protect
             (let ((*graph* g2))
               (is (string= "inside"
                            (slot-value (lookup-vertex id) 'label))
                   "data written under the slashless location must ~
                    survive a reopen through the same slashless string"))
          (let ((*graph* g2))
            (close-graph g2 :snapshot-p nil)))))
    (collect-garbage)))

(test aborted-make-memory-graph-cleans-up
  "A MAKE-MEMORY-GRAPH aborted at INIT-REPLICATION-LOG -- registered,
.dirty written, transaction-manager installed, but GRAPH-OPEN-P still
NIL -- must deregister, delete the marker THIS call wrote, and leave the
directory reusable: a retried MAKE-MEMORY-GRAPH succeeds (GH #230)."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%oh-with-injected-failure 'graph-db::init-replication-log
        (signals error (graph-db::make-memory-graph :oh-mem-graph path)))
      (is (null (graph-db:lookup-graph :oh-mem-graph))
          "an aborted make-memory-graph must not leave a half-registered ~
           graph")
      (is (not (probe-file (%oh-dirty-file path)))
          "the marker this aborted call wrote must be gone")
      (let ((g (graph-db::make-memory-graph :oh-mem-graph path)))
        (is (graph-db::graph-open-p g) "the retried make must succeed")
        (let ((*graph* g))
          (close-graph g :snapshot-p nil))))
    (collect-garbage)))

(test aborted-make-memory-graph-past-open-p-closes-via-normal-path
  "A MAKE-MEMORY-GRAPH aborted in START-REPLICATION -- GRAPH-OPEN-P
already set, journal/replication-log stream open -- must unwind through
the NORMAL close path: deregistered, marker gone, no fd leaked, and a
retry succeeds (GH #230)."
  (%oh-skip-unless-linux
    (with-temp-directory (dir)
      (let* ((path (namestring dir))
             (before (%oh-fd-count)))
        (%oh-with-injected-failure 'graph-db::start-replication
          (signals error (graph-db::make-memory-graph :oh-mem-graph path)))
        (let ((after (%oh-fd-count)))
          (is (<= after (+ before 3))
              "fd count grew from ~D to ~D across an aborted ~
               make-memory-graph (replication-log stream leaked?)"
              before after))
        (is (null (graph-db:lookup-graph :oh-mem-graph))
            "the aborted make must not leave a half-registered graph")
        (is (not (probe-file (%oh-dirty-file path)))
            "the normal close path must have removed the marker")
        (let ((g (graph-db::make-memory-graph :oh-mem-graph path)))
          (is (graph-db::graph-open-p g) "the retried make must succeed")
          (let ((*graph* g))
            (close-graph g :snapshot-p nil))))
      (collect-garbage))))

(test aborted-open-memory-graph-cleans-up-and-retries
  "An OPEN-MEMORY-GRAPH aborted at INSTALL-VIEWS -- after the image
restore and journal replay, before the transaction-manager exists --
must deregister, delete the marker THIS call wrote (the store was
cleanly closed, so no marker pre-existed), and leave the store intact:
an un-injected reopen reads the data back (GH #230)."
  (with-temp-directory (dir)
    (let ((path (namestring dir)) id)
      (let ((g (graph-db::make-memory-graph :oh-mem-graph path)))
        (let ((*graph* g))
          (with-transaction ()
            (setq id (id (make-oh-mem-thing :label "survives"))))
          (close-graph g)))
      (%oh-with-injected-failure 'graph-db::install-views
        (signals error (graph-db::open-memory-graph :oh-mem-graph path)))
      (is (null (graph-db:lookup-graph :oh-mem-graph))
          "an aborted open-memory-graph must not leave a half-registered ~
           graph")
      (is (not (probe-file (%oh-dirty-file path)))
          "the marker this aborted open wrote must be gone")
      (let ((g2 (graph-db::open-memory-graph :oh-mem-graph path)))
        (unwind-protect
             (let ((*graph* g2))
               (is (string= "survives"
                            (slot-value (lookup-vertex id) 'label))
                   "the un-injected reopen must still read the data back"))
          (let ((*graph* g2))
            (close-graph g2 :snapshot-p nil)))))
    (collect-garbage)))

(test aborted-open-memory-graph-keeps-preexisting-dirty-marker
  "An OPEN-MEMORY-GRAPH aborted after superseding a PRE-EXISTING .dirty
(an earlier crash's record) must leave the marker in place -- the abort
did not recover anything, so it must not erase the crash evidence.  The
store still reopens fine: a memory graph tolerates the marker and
rebuilds from journal + image (GH #230)."
  (with-temp-directory (dir)
    (let ((path (namestring dir)) id)
      (let ((g (graph-db::make-memory-graph :oh-mem-graph path)))
        (let ((*graph* g))
          (with-transaction ()
            (setq id (id (make-oh-mem-thing :label "crashed"))))
          (close-graph g)))
      ;; Simulate the crash: re-plant the marker over the clean store.
      (with-open-file (out (%oh-dirty-file path) :direction :output
                           :if-does-not-exist :create)
        (format out "~S" (get-universal-time)))
      (%oh-with-injected-failure 'graph-db::install-views
        (signals error (graph-db::open-memory-graph :oh-mem-graph path)))
      (is (probe-file (%oh-dirty-file path))
          "a pre-existing crash marker must survive the aborted open")
      (let ((g2 (graph-db::open-memory-graph :oh-mem-graph path)))
        (unwind-protect
             (let ((*graph* g2))
               (is (string= "crashed"
                            (slot-value (lookup-vertex id) 'label))
                   "the dirty store must still reopen and read back"))
          (let ((*graph* g2))
            (close-graph g2 :snapshot-p nil)))))
    (collect-garbage)))

(test memgraph-attach-precedes-replication-start
  "GH #238: both memory constructors must attach to the system clock
BEFORE START-REPLICATION runs, so an inbound push can never mint ids
from the pre-attach counter, and a failed attach has no replication
threads to tear down.  Traced by call-order spies, as in
ABORTED-OPEN-GRAPH-STOPS-REPLICATION-BEFORE-OTHER-TEARDOWN."
  (with-temp-directory (sysdir)
    (with-temp-directory (cdir)
      (with-temp-directory (mdir)
        (let ((graph-db::*system-directory* (namestring sysdir))
              (graph-db::*type-registry* nil)
              (graph-db::*store-registry* nil)
              (make-order nil) (open-order nil))
          (let ((clock (open-system-clock (namestring cdir)))
                (orig-attach
                  (fdefinition 'graph-db::attach-to-system-clock))
                (orig-start (fdefinition 'graph-db::start-replication))
                (order nil))
            (unwind-protect
                 (progn
                   (setf (fdefinition 'graph-db::attach-to-system-clock)
                         (lambda (g c)
                           (push :attach order)
                           (funcall orig-attach g c)))
                   (setf (fdefinition 'graph-db::start-replication)
                         (lambda (g &rest args)
                           (push :start-replication order)
                           (apply orig-start g args)))
                   (let ((mg (graph-db::make-memory-graph
                              :oh-mem-clocked (namestring mdir)
                              :system-clock clock)))
                     (let ((*graph* mg))
                       (close-graph mg :snapshot-p nil)))
                   (setf make-order (nreverse order) order nil)
                   (let ((mg2 (graph-db::open-memory-graph
                               :oh-mem-clocked (namestring mdir)
                               :system-clock clock)))
                     (let ((*graph* mg2))
                       (close-graph mg2 :snapshot-p nil)))
                   (setf open-order (nreverse order)))
              (setf (fdefinition 'graph-db::attach-to-system-clock)
                    orig-attach)
              (setf (fdefinition 'graph-db::start-replication) orig-start)
              (close-system-clock clock)))
          (dolist (pair (list (cons "MAKE-MEMORY-GRAPH" make-order)
                              (cons "OPEN-MEMORY-GRAPH" open-order)))
            (destructuring-bind (name . order) pair
              (is (member :attach order)
                  "~A must attach to the clock" name)
              (is (member :start-replication order)
                  "~A must start replication" name)
              (is (< (position :attach order)
                     (position :start-replication order))
                  "~A must attach BEFORE start-replication" name))))))
    (collect-garbage)))

;;; ---------------------------------------------------------------------------
;;; GH #510: OPEN-GRAPH collects the heap after a recovery or on request
;;; ---------------------------------------------------------------------------

(defun %oh-block-free-p (graph address)
  "(values FREE-P FOUND-P) of the heap block at ADDRESS."
  (let ((free nil) (found nil))
    (graph-db::map-memory (lambda (addr size free-p)
                            (declare (ignore size))
                            (when (= addr address)
                              (setf free free-p found t)))
                          (graph-db::heap graph) :include-free-p t)
    (values free found)))

(defun %oh-leaky-store (path &key crash)
  "A closed store at PATH with one node and one heap block nothing
refers to; => that block's address.  With CRASH, a committed
transaction's file is left as a .txn for the next open to recover, the
shape of A-CRASH-RECOVERY-OPEN-REBUILDS-THE-COUNTERS.  The block is
larger than any node here, so a replay cannot be handed it."
  (let ((g (make-graph :oh-graph path :buffer-pool-size 1000))
        address)
    (unwind-protect
         (let ((*graph* g))
           (with-transaction () (make-oh-thing :label "kept"))
           (when crash
             (let ((graph-db::*delete-committed-transaction-files* nil))
               (with-transaction () (make-oh-thing :label "replayed"))))
           (setf address (graph-db::allocate (graph-db::heap g) 5000)))
      (close-graph g :snapshot-p nil))
    (when crash
      (let ((files (directory
                    (merge-pathnames
                     "*.committed"
                     (graph-db::persistent-transaction-directory g)))))
        (assert (= 1 (length files)))
        (rename-file (first files)
                     (make-pathname :type "txn" :defaults (first files)))))
    address))

(defun %oh-free-after-open (path address &rest open-args)
  "Open the store at PATH with OPEN-ARGS; => whether the block at
ADDRESS is free once it is open."
  (let ((g (apply #'open-graph :oh-graph path open-args)))
    (unwind-protect
         (multiple-value-bind (free-p found-p) (%oh-block-free-p g address)
           (is-true found-p "the block is in the heap")
           free-p)
      (close-graph g :snapshot-p nil)
      (collect-garbage))))

(test a-clean-open-leaves-the-heap-uncollected
  "GH #510: by default OPEN-GRAPH collects the on-disk heap only when
it recovers transactions.  A block nothing refers to survives a clean
reopen, and goes at one that asks with :GC-HEAP-P T."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (address (%oh-leaky-store path)))
      (is-false (%oh-free-after-open path address)
                "a clean open collected nothing")
      (is-false (%oh-free-after-open path address :gc-heap-p nil))
      (is-true (%oh-free-after-open path address :gc-heap-p t)
               "asked, it collects"))))

(test an-open-that-recovers-collects-the-heap
  "GH #510: an open that replays a crashed transaction's file collects
the heap, where a leak can be; :GC-HEAP-P NIL still refuses."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (address (%oh-leaky-store path :crash t)))
      (is-true (%oh-free-after-open path address)
               "the recovering open collected")))
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (address (%oh-leaky-store path :crash t)))
      (is-false (%oh-free-after-open path address :gc-heap-p nil)
                "told not to, it did not"))))

;;; ---------------------------------------------------------------------------
;;; GH #518: an open that recovers on the caller's word
;;; ---------------------------------------------------------------------------

(defun %oh-leave-marker (path)
  "Write the .dirty marker a killed process leaves under PATH."
  (with-open-file (out (%oh-dirty-file path) :direction :output
                       :if-does-not-exist :create
                       :if-exists :supersede)
    (format out "~S" (get-universal-time))))

(defun %oh-labels (g)
  "The sorted labels of G's OH-THING vertices."
  (sort (map-vertices (lambda (v) (slot-value v 'label)) g
                      :collect-p t :vertex-type 'oh-thing)
        #'string<))

(test an-unclean-store-opens-when-told-to-recover
  "GH #518: with :IF-NOT-CLOSED :RECOVER the marker is cleared and the
open proceeds; what was committed is there, and a clean close leaves
no marker."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%oh-leaky-store path)
      (%oh-leave-marker path)
      (let ((g (open-graph :oh-graph path :buffer-pool-size 1000
                           :if-not-closed :recover)))
        (unwind-protect
             (is (equal '("kept") (%oh-labels g)))
          (close-graph g :snapshot-p nil)))
      (is-false (probe-file (%oh-dirty-file path))
                "a clean close after a recovering open leaves no marker")
      (collect-garbage))))

(test an-unclean-store-still-refuses-by-default
  "GH #518: the default and :IF-NOT-CLOSED :ERROR refuse as before,
and leave the marker."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%oh-leaky-store path)
      (%oh-leave-marker path)
      (dolist (args '(() (:if-not-closed :error)))
        (signals store-not-closed-cleanly-error
          (close-graph (apply #'open-graph :oh-graph path
                              :buffer-pool-size 1000 args)
                       :snapshot-p nil))
        (is-true (probe-file (%oh-dirty-file path))
                 "the refusal left the marker (~S)" args))
      (collect-garbage))))

(test a-recovering-open-replays-the-log-tail
  "GH #518: a store left with its marker AND a committed transaction's
file opens with :RECOVER and holds the replayed write."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%oh-leaky-store path :crash t)
      (%oh-leave-marker path)
      (let ((g (open-graph :oh-graph path :buffer-pool-size 1000
                           :if-not-closed :recover)))
        (unwind-protect
             (is (equal '("kept" "replayed") (%oh-labels g)))
          (close-graph g :snapshot-p nil)))
      (collect-garbage))))

(test store-closed-cleanly-p-reads-the-marker
  "GH #518: NIL while the marker is there, T after a clean close."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%oh-leaky-store path)
      (is-true (store-closed-cleanly-p path))
      (%oh-leave-marker path)
      (is-false (store-closed-cleanly-p path))
      ;; A slashless location names the same store (GH #222).
      (is-false (store-closed-cleanly-p (string-right-trim "/" path)))
      (let ((g (open-graph :oh-graph path :buffer-pool-size 1000
                           :if-not-closed :recover)))
        (is-false (store-closed-cleanly-p path)
                  "an open store is not closed")
        (close-graph g :snapshot-p nil))
      (is-true (store-closed-cleanly-p path))
      (collect-garbage))))

(test if-not-closed-refuses-another-word
  "GH #518: a value that is neither :ERROR nor :RECOVER is a TYPE-ERROR
before any side effect; the marker stays."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%oh-leaky-store path)
      (%oh-leave-marker path)
      (signals type-error
        (close-graph (open-graph :oh-graph path :buffer-pool-size 1000
                                 :if-not-closed :maybe)
                     :snapshot-p nil))
      (is-true (probe-file (%oh-dirty-file path)))
      (is-false (graph-db::lookup-graph :oh-graph)
                "nothing was registered")
      (collect-garbage))))

(test an-aborted-recovering-open-keeps-the-marker
  "GH #518: a recovering open that aborts before it mutates anything
leaves the marker it found: the store is still not closed cleanly."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%oh-leaky-store path)
      (%oh-leave-marker path)
      (%oh-with-injected-failure 'graph-db::%register-open-store
        (signals error
          (open-graph :oh-graph path :buffer-pool-size 1000
                      :if-not-closed :recover)))
      (is-true (probe-file (%oh-dirty-file path))
               "the inherited marker survived the abort")
      (is-false (store-closed-cleanly-p path))
      (let ((g (open-graph :oh-graph path :buffer-pool-size 1000
                           :if-not-closed :recover)))
        (unwind-protect
             (is (equal '("kept") (%oh-labels g)))
          (close-graph g :snapshot-p nil)))
      (collect-garbage))))

;;; GH #511: the collection reads each node's stored head.
;;; ---------------------------------------------------------------------------

(def-edge oh-link () ((note :type string)) :oh-graph)

(defun %oh-node-walk-addresses (graph)
  "The heap addresses the collection marked before GH #511, sorted: for
each node MAP-VERTICES and MAP-EDGES hand over, its data block, and the
head and data block of each retained version behind it."
  (let ((seen '())
        (heap (graph-db::heap graph)))
    (flet ((mark (node)
             (let ((data (graph-db::data-pointer node)))
               (unless (zerop data) (push data seen)))
             (let ((p (graph-db::prev-pointer node)))
               (loop until (zerop p)
                     do (push p seen)
                        (let ((data (nth-value
                                     9 (graph-db::deserialize-node-head
                                        heap p)))
                              (prev (nth-value
                                     11 (graph-db::deserialize-node-head
                                         heap p))))
                          (when (plusp data) (push data seen))
                          (setf p prev))))))
      (map-vertices #'mark graph)
      (map-edges #'mark graph))
    (sort (remove-duplicates seen) #'<)))

(defun %oh-head-walk-addresses (graph)
  "The heap addresses MAP-LIVE-NODE-ADDRESSES hands over, sorted."
  (let ((seen '()))
    (graph-db::map-live-node-addresses (lambda (address)
                                         (push address seen))
                                       graph)
    (sort (remove-duplicates seen) #'<)))

(defun %oh-relabel (id label)
  (with-transaction ()
    (let ((copy (copy (lookup-vertex id))))
      (setf (slot-value copy 'label) label)
      (save copy))))

(defun %oh-renote (id note)
  (with-transaction ()
    (let ((copy (copy (lookup-edge id))))
      (setf (slot-value copy 'note) note)
      (save copy))))

(defun %oh-linked-store (g)
  "Fill G: ten things, nine links between neighbours, a thing and a link
changed three times each behind a read pin so their versions are
retained, and a thing with no link and a link deleted.  => the things'
ids and the links' ids, in order."
  (let ((*graph* g)
        (tm (graph-db::transaction-manager g))
        things links)
    (with-transaction ()
      (dotimes (i 10)
        (push (make-oh-thing :label (format nil "thing ~D" i)) things)))
    (setf things (nreverse things))
    (with-transaction ()
      (loop for (from to) on things
            while to
            do (push (make-oh-link :from from :to to :note "first")
                     links)))
    (setf things (mapcar #'id things)
          links (mapcar #'id (nreverse links)))
    (let ((token (graph-db::pin-read-epoch tm)))
      (unwind-protect
           (dotimes (i 3)
             (%oh-relabel (first things) (format nil "relabelled ~D" i))
             (%oh-renote (first links) (format nil "renoted ~D" i)))
        (graph-db::unpin-read-epoch tm token)))
    (with-transaction ()
      (mark-deleted (make-oh-thing :label "gone")))
    (with-transaction ()
      (mark-deleted (lookup-edge (car (last links)))))
    (values things links)))

(test the-head-walk-marks-what-the-node-walk-marked
  "GH #511: read from the stored heads, the live nodes' addresses are
the ones the node-building walk found: data blocks and retained
versions, deleted nodes left out."
  (with-temp-directory (dir)
    (let ((g (make-graph :oh-graph (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (let ((*graph* g))
             (%oh-linked-store g)
             (let ((nodes (%oh-node-walk-addresses g))
                   (heads (%oh-head-walk-addresses g)))
               ;; Ten things and eight links live: more addresses than
               ;; that means the retained versions are among them.
               (is (> (length nodes) 18)
                   "the fixture has version chains: ~D addresses"
                   (length nodes))
               (is (equal nodes heads))))
        (close-graph g :snapshot-p nil)))))

(test the-head-walk-keeps-an-edge-whose-endpoint-is-deleted
  "GH #511: the one difference.  An edge that is not deleted, with a
deleted endpoint, still names its data block in its head; the
node-building walk skipped it as inactive and the block was freed
under it.  The head walk marks it."
  (with-temp-directory (dir)
    (let ((g (make-graph :oh-graph (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (let ((*graph* g))
             (multiple-value-bind (things links) (%oh-linked-store g)
               ;; The third thing ends the second link and starts the
               ;; third.
               (with-transaction ()
                 (mark-deleted (lookup-vertex (third things))))
               (let ((nodes (%oh-node-walk-addresses g))
                     (heads (%oh-head-walk-addresses g))
                     (orphans
                       (sort (list (graph-db::data-pointer
                                    (lookup-edge (second links)))
                                   (graph-db::data-pointer
                                    (lookup-edge (third links))))
                             #'<)))
                 (is (subsetp nodes heads))
                 (is (equal orphans
                            (sort (set-difference heads nodes) #'<))))))
        (close-graph g :snapshot-p nil)))))

(test a-collection-keeps-every-live-node-readable
  "GH #511: after a reopen that collects, each thing's label and each
link's note read as they were, and the leak is gone."
  (with-temp-directory (dir)
    (let ((path (namestring dir))
          things links leak)
      (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
        (unwind-protect
             (progn
               (multiple-value-setq (things links) (%oh-linked-store g))
               (setf leak (graph-db::allocate (graph-db::heap g) 5000)))
          (close-graph g :snapshot-p nil)))
      (let ((g (open-graph :oh-graph path :gc-heap-p t)))
        (unwind-protect
             (let ((*graph* g))
               (is-true (%oh-block-free-p g leak) "the leak was freed")
               (is (string= "relabelled 2"
                            (slot-value (lookup-vertex (first things))
                                        'label)))
               (is (equal (loop for i from 1 to 9
                                collect (format nil "thing ~D" i))
                          (loop for id in (rest things)
                                collect (slot-value (lookup-vertex id)
                                                    'label))))
               (is (string= "renoted 2"
                            (slot-value (lookup-edge (first links))
                                        'note)))
               (is (equal (make-list 7 :initial-element "first")
                          (loop for id in (butlast (rest links))
                                collect (slot-value (lookup-edge id)
                                                    'note)))))
          (close-graph g :snapshot-p nil)
          (collect-garbage))))))

;;; ---------------------------------------------------------------------------
;;; GH #521: a recovering open rebuilds the spatial indexes only where
;;; the store can hold a geometry.
;;; ---------------------------------------------------------------------------

;; One graph for each way a class comes to hold a geometry, so :OH-GRAPH
;; stays without any.
(def-vertex oh-place () ((spot :type geometry :index t)) :oh-geo-graph)
(def-vertex oh-computed () ((label :type string)) :oh-method-graph)
(defmethod node-geometry ((node oh-computed))
  (make-point 12.34d0 45.67d0))
(def-vertex oh-plural () ((label :type string)) :oh-plural-graph)
(defmethod node-geometries ((node oh-plural))
  nil)
;; Never finalized: its superclass is not defined.
(defclass oh-unfinalized (oh-never-defined) ())

(defun %oh-store-with-a-log-tail (name path write &key crash)
  "A closed store of graph NAME at PATH after one transaction that
calls WRITE.  With CRASH a second one is left as a .txn for the next
open to replay, and the marker with it."
  (let ((g (make-graph name path :buffer-pool-size 1000)))
    (unwind-protect
         (let ((*graph* g))
           (with-transaction () (funcall write))
           (when crash
             (let ((graph-db::*delete-committed-transaction-files* nil))
               (with-transaction () (funcall write)))))
      (close-graph g :snapshot-p nil))
    (when crash
      (let ((files (directory
                    (merge-pathnames
                     "*.committed"
                     (graph-db::persistent-transaction-directory g)))))
        (assert (= 1 (length files)))
        (rename-file (first files)
                     (make-pathname :type "txn" :defaults (first files))))
      (%oh-leave-marker path))))

(defun %oh-spatial-rebuilds-at-open (name write &key crash)
  "(values CALLS INDEXES): how often opening such a store calls
REBUILD-SPATIAL-INDEXES, and how many spatial indexes it then holds."
  (let ((orig (fdefinition 'rebuild-spatial-indexes))
        (calls 0)
        (indexes 0))
    (with-temp-directory (dir)
      (let ((path (namestring dir)))
        (%oh-store-with-a-log-tail name path write :crash crash)
        (unwind-protect
             (progn
               (setf (fdefinition 'rebuild-spatial-indexes)
                     (lambda (graph)
                       (incf calls)
                       (funcall orig graph)))
               (let ((g (open-graph name path :buffer-pool-size 1000
                                    :if-not-closed :recover)))
                 (unwind-protect
                      (setf indexes (length (all-spatial-indexes g)))
                   (close-graph g :snapshot-p nil))))
          (setf (fdefinition 'rebuild-spatial-indexes) orig))
        (collect-garbage)))
    (values calls indexes)))

(test a-recovering-open-of-a-store-without-geometry-rebuilds-nothing
  "GH #521: replaying a transaction adds no spatial rebuild to the open
of a store no class of which can hold a geometry."
  (flet ((write-thing () (make-oh-thing :label "thing")))
    (is (= (%oh-spatial-rebuilds-at-open :oh-graph #'write-thing)
           (%oh-spatial-rebuilds-at-open :oh-graph #'write-thing
                                         :crash t)))))

(test a-recovering-open-of-a-store-with-geometry-still-rebuilds
  "GH #521: where a class has a geometry slot the replay is followed by
the rebuild, as before, and the index is there after it."
  (flet ((write-place ()
           (make-oh-place :spot (make-point 12.34d0 45.67d0))))
    (let ((clean (%oh-spatial-rebuilds-at-open :oh-geo-graph
                                               #'write-place)))
      (multiple-value-bind (crashed indexes)
          (%oh-spatial-rebuilds-at-open :oh-geo-graph #'write-place
                                        :crash t)
        (is (= (1+ clean) crashed))
        (is (= 1 indexes))))))

(defun %oh-may-hold-geometry-p (name)
  "GRAPH-MAY-HOLD-GEOMETRY-P of a new, empty store of graph NAME."
  (with-temp-directory (dir)
    (let ((g (make-graph name (namestring dir) :buffer-pool-size 1000)))
      (unwind-protect (graph-db::%graph-may-hold-geometry-p g)
        (close-graph g :snapshot-p nil)
        (collect-garbage)))))

(test what-makes-a-store-one-that-may-hold-geometry
  "GH #521: a geometry slot, an application method on NODE-GEOMETRY or
on NODE-GEOMETRIES that applies to a class of the store, or a spatial
index already there; and nothing else."
  (is-false (%oh-may-hold-geometry-p :oh-graph))
  (is-true (%oh-may-hold-geometry-p :oh-geo-graph) "a geometry slot")
  (is-true (%oh-may-hold-geometry-p :oh-method-graph)
           "a NODE-GEOMETRY method")
  (is-true (%oh-may-hold-geometry-p :oh-plural-graph)
           "a NODE-GEOMETRIES method")
  (with-temp-directory (dir)
    (let ((g (make-graph :oh-graph (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (let ((indexes (graph-db::spatial-indexes g))
                 (key (cons 'oh-thing 'gone)))
             (setf (gethash key indexes) :an-index-left-behind)
             (is-true (graph-db::%graph-may-hold-geometry-p g)
                      "an index is there to be dropped")
             (remhash key indexes))
        (close-graph g :snapshot-p nil)
        (collect-garbage)))))

(test a-class-that-cannot-be-read-may-hold-geometry
  "GH #521: a class that is missing or not finalized cannot be ruled
out, so the rebuild runs."
  (is-true (graph-db::%class-may-hold-geometry-p nil))
  (is-true (graph-db::%class-may-hold-geometry-p
            (find-class 'oh-unfinalized)))
  (is-false (graph-db::%class-may-hold-geometry-p
             (find-class 'oh-thing))))

;; Generic functions of our own, to ask which methods count.
(defgeneric oh-only-built-in (node)
  (:method (node) (declare (ignore node)) nil)
  (:method ((node graph-db::node)) nil))
(defgeneric oh-on-a-class (node)
  (:method (node) (declare (ignore node)) nil)
  (:method ((node oh-vec)) nil))
(defgeneric oh-on-an-object (node)
  (:method (node) (declare (ignore node)) nil)
  (:method ((node (eql :one))) nil))

(test which-methods-make-a-class-one-that-may-hold-geometry
  "GH #521: the methods on T and NODE are the engine's own; a method on
a class counts for that class and below; an EQL method counts for all."
  (let ((thing (find-class 'oh-thing))
        (vec (find-class 'oh-vec)))
    (flet ((applies-p (generic-function class)
             (graph-db::%application-method-applies-p generic-function
                                                      class)))
      (is-false (applies-p #'oh-only-built-in thing))
      (is-false (applies-p #'oh-on-a-class thing))
      (is-true (applies-p #'oh-on-a-class vec))
      (is-true (applies-p #'oh-on-an-object thing)))))

(test a-method-on-vertex-or-edge-reaches-a-store-with-no-type
  "GH #521: a node of no declared type is a VERTEX or an EDGE, so a
method on either makes even a store with an empty schema one that may
hold geometry."
  (dolist (base '(graph-db::vertex graph-db::edge))
    (is-false (%oh-may-hold-geometry-p :oh-bare-graph))
    (let ((method (eval `(defmethod node-geometry ((node ,base)) nil))))
      (unwind-protect
           (is-true (%oh-may-hold-geometry-p :oh-bare-graph)
                    "a method on ~S" base)
        (remove-method #'node-geometry method)))))

;;; ---------------------------------------------------------------------------
;;; GH #524: the heap is collected after the replay, and the reaper
;;; stops at a version head it cannot free.
;;; ---------------------------------------------------------------------------

#+sbcl
(defmacro with-oh-timeout ((seconds) &body body)
  "BODY, failing the test when it has not returned in SECONDS: the
defect under test is an endless loop."
  `(handler-case (sb-ext:with-timeout ,seconds ,@body)
     (sb-ext:timeout ()
       (fail "did not return within ~D s" ,seconds)
       nil)))
#-sbcl
(defmacro with-oh-timeout ((seconds) &body body)
  (declare (ignore seconds))
  `(progn ,@body))

(defun %oh-store-stopped-after-the-heap (path)
  "A closed store at PATH: two things committed, then a transaction
that relabels one and deletes the other, stopped after its writes
reached the heap, its log file left for the next open."
  (let ((g (make-graph :oh-graph path :buffer-pool-size 1000))
        kept gone)
    (unwind-protect
         (let ((*graph* g))
           (with-transaction ()
             (setf kept (id (make-oh-thing :label "kept"))
                   gone (id (make-oh-thing :label "gone"))))
           (setf graph-db::*after-apply-tx-writes-hook*
                 (lambda () (error "stopped after the heap apply")))
           (handler-case
               (with-transaction ()
                 (let ((copy (copy (lookup-vertex kept))))
                   (setf (slot-value copy 'label) "relabelled")
                   (save copy))
                 (mark-deleted (lookup-vertex gone)))
             (error () nil)))
      (setf graph-db::*after-apply-tx-writes-hook* nil)
      (close-graph g :snapshot-p nil))))

(test a-replayed-delete-recovers
  "GH #524: a transaction that deletes a node is replayed over a heap
its writes had already reached.  The open returns, by default and when
told to collect, and the store holds what the transaction committed."
  (dolist (args '(() (:gc-heap-p t)))
    (with-temp-directory (dir)
      (let ((path (namestring dir)))
        (%oh-store-stopped-after-the-heap path)
        (let ((g (with-oh-timeout (20)
                   (apply #'open-graph :oh-graph path
                          :buffer-pool-size 1000 args))))
          (when g
            (unwind-protect
                 (is (equal '("relabelled") (%oh-labels g))
                     "after an open with ~S" args)
              (close-graph g :snapshot-p nil))))
        (collect-garbage)))))

(test a-recovering-open-collects-after-the-replay
  "GH #524: the heap is collected over a store in which every logged
transaction is whole, so after the replay, not before."
  (let ((order '())
        (gc (fdefinition 'graph-db::gc-heap))
        (replay (fdefinition 'graph-db::recover-transactions)))
    (with-temp-directory (dir)
      (let ((path (namestring dir)))
        (%oh-leaky-store path :crash t)
        (unwind-protect
             (progn
               (setf (fdefinition 'graph-db::gc-heap)
                     (lambda (graph)
                       (push :collect order)
                       (funcall gc graph))
                     (fdefinition 'graph-db::recover-transactions)
                     (lambda (graph)
                       (push :replay order)
                       (funcall replay graph)))
               (close-graph (open-graph :oh-graph path
                                        :buffer-pool-size 1000)
                            :snapshot-p nil))
          (setf (fdefinition 'graph-db::gc-heap) gc
                (fdefinition 'graph-db::recover-transactions) replay))
        (collect-garbage)))
    (is (equal '(:replay :collect) (reverse order)))))

(test the-reaper-stops-at-a-head-it-cannot-free
  "GH #524: a version chain that runs into freed space, here a head
that names itself as its predecessor.  The walk ends at the head it
cannot free; it used to take that head as the next one, for ever."
  (with-temp-directory (dir)
    (let ((g (make-graph :oh-graph (namestring dir)
                         :buffer-pool-size 1000)))
      (unwind-protect
           (let* ((*graph* g)
                  (node (with-transaction ()
                          (make-oh-thing :label "thing")))
                  (address (graph-db::archive-node-version node g)))
             ;; The archived copy owns no data block and precedes
             ;; itself.  NODE is not read again.
             (setf (graph-db::data-pointer node) 0
                   (graph-db::prev-pointer node) address)
             (graph-db::serialize-vertex-head (graph-db::heap g) node
                                              address)
             (is (eq :returned
                     (with-oh-timeout (20)
                       (graph-db::%free-version-chain address g)
                       :returned))))
        (close-graph g :snapshot-p nil)
        (collect-garbage)))))

;;; ---------------------------------------------------------------------------
;;; GH #527: a recovering open over indexes whose skip lists hold a
;;; splice the kill left half-done.
;;; ---------------------------------------------------------------------------

(def-vertex oh-entry ()
  ((code :type string :unique t)
   (kind :type string :index t))
  :oh-index-graph)

(defun %oh-flat (tree)
  "The atoms of TREE, in order; a string or a vector is an atom."
  (cond ((null tree) nil)
        ((consp tree) (append (%oh-flat (car tree)) (%oh-flat (cdr tree))))
        (t (list tree))))

(defun %oh-index-lists (g)
  "The skip lists of G's unique index on OH-ENTRY.CODE and its ordered
index on OH-ENTRY.KIND, as two values."
  (flet ((the-one (table accessor)
           (let ((found '()))
             (maphash (lambda (k index)
                        (when (eq (car k) 'oh-entry)
                          (push (funcall accessor index) found)))
                      table)
             (assert (= 1 (length found)))
             (first found))))
    (values (the-one (graph-db::unique-indexes g)
                     #'graph-db::unique-index-skip-list)
            (the-one (graph-db::secondary-indexes g)
                     #'graph-db::slot-index-skip-list))))

(defun %oh-index-node (sl &rest wanted)
  "The one node of SL whose key holds every one of WANTED."
  (let ((found (remove-if-not
                (lambda (node)
                  (let ((atoms (%oh-flat (graph-db::%sn-key node))))
                    (every (lambda (w) (member w atoms :test #'equalp))
                           wanted)))
                (graph-db::skip-list-to-node-list sl))))
    (assert (= 1 (length found)) () "~D nodes hold ~S" (length found)
            wanted)
    (first found)))

(defun %oh-entries (g)
  "What G's indexes answer: the codes found one by one through the
unique index, and the codes under each kind through the ordered one."
  (flet ((codes (nodes)
           (sort (mapcar (lambda (n) (slot-value n 'code)) nodes)
                 #'string<)))
    (list (loop for code in '("a" "b" "c")
                when (graph-db::unique-lookup g 'oh-entry 'code code)
                  collect code)
          (codes (graph-db::index-lookup g 'oh-entry 'kind "x"))
          (codes (graph-db::index-lookup g 'oh-entry 'kind "y")))))

(defun %oh-torn-index-store (path tear)
  "A closed store at PATH: entries a and b of kind x committed, then a
transaction that deletes a, moves b to kind y and creates c of kind y,
stopped after its writes reached the heap and before any index, its
log file left.  TEAR is then called with the graph, the two skip
lists and the ids of a and b."
  (let ((g (make-graph :oh-index-graph path :buffer-pool-size 1000))
        a b)
    (unwind-protect
         (let ((*graph* g))
           (with-transaction ()
             (setf a (id (make-oh-entry :code "a" :kind "x"))
                   b (id (make-oh-entry :code "b" :kind "x"))))
           (setf graph-db::*after-apply-tx-writes-hook*
                 (lambda () (error "stopped after the heap apply")))
           (handler-case
               (with-transaction ()
                 (mark-deleted (lookup-vertex a))
                 (let ((copy (copy (lookup-vertex b))))
                   (setf (slot-value copy 'kind) "y")
                   (save copy))
                 (make-oh-entry :code "c" :kind "y"))
             (error () nil))
           (multiple-value-bind (unique ordered) (%oh-index-lists g)
             (funcall tear g unique ordered a b)))
      (setf graph-db::*after-apply-tx-writes-hook* nil)
      (close-graph g :snapshot-p nil))))

(test a-recovering-open-finishes-a-half-done-splice
  "GH #527: the kill landed inside the splice of one of the
transaction's own index keys -- a removal that marked the node and
never unlinked it, or a node linked and never marked whole.  The
replay touches that key; it used to wait on the dead writer for ever.
The open returns and both indexes answer what the transaction
committed."
  (dolist (tear
           (list
            ;; The unique index: a's key, half-removed.
            (lambda (g unique ordered a b)
              (declare (ignore g ordered a b))
              (graph-db::mark-node unique (%oh-index-node unique "a")))
            ;; The ordered index: b's old entry, half-removed.
            (lambda (g unique ordered a b)
              (declare (ignore g unique a))
              (graph-db::mark-node ordered
                                   (%oh-index-node ordered "x" b)))
            ;; The ordered index: a's entry, never marked whole.
            (lambda (g unique ordered a b)
              (declare (ignore g unique b))
              (graph-db::unset-node-fully-linked
               ordered (%oh-index-node ordered "x" a)))
            ;; The unique index: b's key, never marked whole.  The
            ;; replay re-adds b under the same code.
            (lambda (g unique ordered a b)
              (declare (ignore g ordered a b))
              (graph-db::unset-node-fully-linked
               unique (%oh-index-node unique "b")))))
    (with-temp-directory (dir)
      (let ((path (namestring dir)))
        (%oh-torn-index-store path tear)
        (let ((g (with-oh-timeout (30)
                   (open-graph :oh-index-graph path
                               :buffer-pool-size 1000))))
          (when g
            (unwind-protect
                 (is (equal '(("b" "c") () ("b" "c"))
                            (%oh-entries g)))
              (close-graph g :snapshot-p nil))))
        (collect-garbage)))))

;;; ---------------------------------------------------------------------------
;;; GH #587: MAKE-GRAPH and MAKE-MEMORY-GRAPH refuse a location that holds a
;;; store, before they write anything; a cleanly closed store has no .dirty,
;;; so #246's refusal never fired and the make reset the heap's allocation.
;;; ---------------------------------------------------------------------------

(defun %oh-closed-store (path label)
  "A cleanly closed disk store at PATH holding one OH-THING, LABEL."
  (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
    (let ((*graph* g))
      (with-transaction () (make-oh-thing :label label)))
    (close-graph g)))

(test make-graph-refuses-a-closed-store-and-leaves-it-whole
  "MAKE-GRAPH over a cleanly closed store signals before writing: the
store opens afterwards with its node, and a new node lands beside it,
not over it."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%oh-closed-store path "first")
      (signals store-already-exists-error
        (make-graph :oh-graph path :buffer-pool-size 1000
                                   :recovery-policy :derivable))
      (is (not (probe-file (merge-pathnames "policy.dat" dir)))
          "the refused make must not have written policy.dat")
      (is (null (graph-db:lookup-graph :oh-graph)))
      (let ((g (open-graph :oh-graph path :buffer-pool-size 1000)))
        (unwind-protect
             (let ((*graph* g))
               (with-transaction () (make-oh-thing :label "second"))
               (is (equal '("first" "second") (%oh-labels g))))
          (close-graph g :snapshot-p nil))))
    (collect-garbage)))

(test make-memory-graph-refuses-a-closed-memory-store
  "MAKE-MEMORY-GRAPH over a cleanly closed memory store signals, and the
store reopens with its node."
  (with-temp-directory (dir)
    (let ((path (namestring dir))
          id)
      (let ((g (graph-db::make-memory-graph :oh-mem-graph path)))
        (let ((*graph* g))
          (with-transaction ()
            (setq id (id (make-oh-mem-thing :label "kept")))))
        (close-graph g))
      (signals store-already-exists-error
        (graph-db::make-memory-graph :oh-mem-graph path))
      (is (null (graph-db:lookup-graph :oh-mem-graph)))
      (let ((g (graph-db::open-memory-graph :oh-mem-graph path)))
        (unwind-protect
             (let ((*graph* g))
               (is (string= "kept" (slot-value (lookup-vertex id) 'label))))
          (close-graph g :snapshot-p nil))))
    (collect-garbage)))

(defun %oh-store-refused-p (thunk)
  "True when THUNK signals STORE-ALREADY-EXISTS-ERROR."
  (handler-case (progn (funcall thunk) nil)
    (store-already-exists-error () t)))

(test making-a-graph-refuses-any-file-a-store-keeps
  "A location holding any one file that only a store writes -- heap.dat,
schema.dat or graph.img -- is refused by both makes; another file is
not in the way."
  (dolist (name '("heap.dat" "schema.dat" "graph.img"))
    (with-temp-directory (dir)
      (let ((path (namestring dir)))
        (with-open-file (out (merge-pathnames name dir) :direction :output)
          (write-string "x" out))
        (is (%oh-store-refused-p
             (lambda ()
               (make-graph :oh-graph path :buffer-pool-size 1000)))
            "MAKE-GRAPH must refuse a location holding ~A" name)
        (is (%oh-store-refused-p
             (lambda () (graph-db::make-memory-graph :oh-mem-graph path)))
            "MAKE-MEMORY-GRAPH must refuse a location holding ~A" name)
        (dolist (g (list (graph-db:lookup-graph :oh-graph)
                         (graph-db:lookup-graph :oh-mem-graph)))
          (when g (ignore-errors (close-graph g :snapshot-p nil)))))
      (collect-garbage)))
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (with-open-file (out (merge-pathnames "notes.txt" dir)
                           :direction :output)
        (write-string "x" out))
      (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
        (is (not (null g)))
        (close-graph g :snapshot-p nil)))
    (collect-garbage)))

(test an-aborted-make-graph-leaves-the-location-to-a-retry
  "A MAKE-GRAPH aborted after it wrote heap.dat removes the store files
it wrote, so the retried make is not refused (GH #587)."
  (with-temp-directory (dir)
    (let ((path (namestring dir)))
      (%oh-with-injected-failure 'graph-db::make-vertex-table
        (signals error (make-graph :oh-graph path :buffer-pool-size 1000)))
      (is (not (probe-file (merge-pathnames "heap.dat" dir))))
      (let ((g (make-graph :oh-graph path :buffer-pool-size 1000)))
        (is (graph-db::graph-open-p g))
        (close-graph g :snapshot-p nil)))
    (collect-garbage)))

;;; ---------------------------------------------------------------------------
;;; GH #662: an allocator region that lost its end
;;; ---------------------------------------------------------------------------

(test a-store-whose-region-is-cut-short-is-refused
  "GH #662: OPEN-GRAPH refuses a store whose heap.dat or indexes.dat ends
before its allocation pointer, and leaves nothing behind: with the file
put back, the store opens as it was.  Cut inside a page it opened, and
what was lost read as zeros."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (g (make-graph :oh-graph path :buffer-pool-size 1000
                                         :heap-size (* 1024 1024)
                                         :index-size (* 1024 1024)))
           (pointers (list (cons "heap.dat" 0) (cons "indexes.dat" 0))))
      (unwind-protect
           (let ((*graph* g))
             (with-transaction () (make-oh-thing :label "kept"))
             (loop for pair in pointers
                   for memory in (list (graph-db::heap g)
                                       (graph-db::indexes g))
                   do (setf (cdr pair) (memory-pointer memory))))
        (close-graph g :snapshot-p nil))
      (loop for (name . pointer) in pointers
            do (let ((file (merge-pathnames name dir))
                     (whole (merge-pathnames "whole.bin" dir)))
                 (uiop:copy-file file whole)
                 (%truncate-file file (1- pointer))
                 (let ((message
                         (handler-case
                             (progn (close-graph
                                     (open-graph :oh-graph path
                                                 :buffer-pool-size 1000)
                                     :snapshot-p nil)
                                    nil)
                           (error (c) (princ-to-string c)))))
                   (is (search (format nil "~A is damaged" name) message)
                       "~A: ~A" name message))
                 (is (null (probe-file (merge-pathnames ".dirty" dir))))
                 (uiop:rename-file-overwriting-target whole file)
                 (let ((g (open-graph :oh-graph path
                                      :buffer-pool-size 1000)))
                   (unwind-protect
                        (is (equal '("kept")
                                   (mapcar (lambda (v) (slot-value v 'label))
                                           (map-vertices
                                            'identity g
                                            :collect-p t
                                            :vertex-type 'oh-thing))))
                     (close-graph g :snapshot-p nil))))))
    (collect-garbage)))

;;; ---------------------------------------------------------------------------
;;; A store whose folder's name is not plain (GH #10003): another alphabet,
;;; a space, and brackets, which Lisp pathnames read as a wildcard and only
;;; Windows takes so far (GH #10020).
;;; ---------------------------------------------------------------------------

(test w32-a-store-in-an-oddly-named-folder
  "Make, commit, close and open again; everything is there."
  (with-temp-directory (dir)
    (let* ((path (concatenate
                  'string (string-right-trim "/" (graph-db::%native-path dir))
                  "/"
                  ;; Kyiv, in Cyrillic
                  (map 'string #'code-char '(#x41A #x438 #x457 #x432))
                  #+win32 " [1] x/" #-win32 " 1 x/"))
           (location (uiop:parse-native-namestring path
                                                   :ensure-directory t))
           (g (make-graph :oh-graph location :buffer-pool-size 1000))
           ids link)
      (unwind-protect
           (let ((*graph* g))
             (with-transaction ()
               (let ((a (make-oh-thing :label "a"))
                     (b (make-oh-thing :label "b")))
                 (setf link (id (make-oh-link :from a :to b :note "ab"))
                       ids (list (id a) (id b))))))
        (close-graph g))
      (is (member "heap.dat" (graph-db::%posix-directory-names path)
                  :test #'string=))
      (setf g (open-graph :oh-graph location :buffer-pool-size 1000))
      (unwind-protect
           (let* ((*graph* g)
                  (edge (lookup-edge link)))
             (is (equal '("a" "b")
                        (mapcar (lambda (id)
                                  (slot-value (lookup-vertex id) 'label))
                                ids)))
             (is (equal "ab" (slot-value edge 'note)))
             (is (equalp ids (list (from edge) (to edge)))))
        (close-graph g))
      (collect-garbage))))

;;; ---------------------------------------------------------------------------
;;; GH #10021: a close that could not save everything
;;; ---------------------------------------------------------------------------

(defun %oh-close-problem (graph)
  "The error CLOSE-GRAPH of GRAPH signals, or NIL."
  (handler-case (progn (close-graph graph :snapshot-p nil) nil)
    (error (c) c)))

(defun %oh-lost-p (name problem)
  "True when PROBLEM says that a close lost the file NAME."
  (and (typep problem 'close-lost-writes-error)
       (find name (close-lost-writes-files problem)
             :test (lambda (name file)
                     (search name (substitute #\/ #\\ (namestring file)))))))

(test a-close-that-lost-writes-says-so
  "GH #10021: when a flush fails, the close is complete, signals, and
leaves the store marked as not closed cleanly."
  (with-temp-directory (dir)
    (let* ((path (namestring dir))
           (g (make-graph :oh-graph path :buffer-pool-size 1000))
           (problem nil))
      (let ((*graph* g))
        (with-transaction () (make-oh-thing :label "kept")))
      (call-with-engine-function
       'graph-db::%map-flush
       (lambda (old) (declare (ignore old)) (constantly -1))
       (lambda () (setf problem (%oh-close-problem g))))
      (is-true (%oh-lost-p "heap.dat" problem) "~S: ~A" problem problem)
      (when (typep problem 'close-lost-writes-error)
        (is (equal path (namestring (close-lost-writes-location problem))))
        (is (search "backup" (princ-to-string problem))))
      (is-true (probe-file (%oh-dirty-file path)))
      (is-false (graph-db::graph-open-p g))
      (is (null (graph-db:lookup-graph :oh-graph)))
      (signals store-not-closed-cleanly-error
        (open-graph :oh-graph path :buffer-pool-size 1000))
      (setf g (open-graph :oh-graph path :buffer-pool-size 1000
                                         :if-not-closed :recover))
      (is (equal '("kept") (let ((*graph* g)) (%oh-labels g))))
      (is (null (%oh-close-problem g)))
      (is-false (probe-file (%oh-dirty-file path)))
      (collect-garbage))))

(defun %oh-name-in (dir path)
  "The mapped file PATH as named from the store in DIR.  On macOS PATH begins
with /private, and DIR, named through a link, does not."
  (let* ((dir (substitute #\/ #\\ (namestring dir)))
         (path (substitute #\/ #\\ path))
         (at (search dir path)))
    (assert at)
    (string-left-trim "/" (subseq path (+ at (length dir))))))

(defun %oh-lose-one-file (name)
  "Close a new graph whose file NAME cannot be flushed.  Returns the files
the close flushed, the ones it says it lost, and whether it left .dirty."
  (with-temp-directory (dir)
    (let ((g (make-graph :oh-graph (namestring dir) :buffer-pool-size 1000))
          (flushed '()) problem)
      (let ((*graph* g))
        (with-transaction () (make-oh-thing :label "kept")))
      (setf problem (with-lost-flushes
                        (path (let ((file (%oh-name-in dir path)))
                                (push file flushed)
                                (equal file name)))
                      (%oh-close-problem g)))
      (collect-garbage)
      (values flushed
              (when (typep problem 'close-lost-writes-error)
                (mapcar (lambda (file) (%oh-name-in dir file))
                        (close-lost-writes-files problem)))
              (not (null (probe-file (%oh-dirty-file dir))))))))

(test each-mapped-file-a-close-loses-is-named
  "GH #10021: every file a close flushes, on its own; the rest are saved."
  (multiple-value-bind (names lost dirty-p) (%oh-lose-one-file nil)
    (is (null lost))
    (is-false dirty-p)
    (is (subsetp '("heap.dat" "indexes.dat") names :test #'equal))
    (is (< 15 (length names)) "~S" names)
    (dolist (name names)
      (is (equal (list (list name) t)
                 (multiple-value-list
                  (multiple-value-bind (flushed lost dirty-p)
                      (%oh-lose-one-file name)
                    (declare (ignore flushed))
                    (values lost dirty-p))))
          "~A" name))))

(test a-failed-snapshot-is-reported-unless-writes-were-lost
  "GH #10021: the warning says that the data on disk is intact."
  (dolist (lost-p '(nil t))
    (with-temp-directory (dir)
      (let ((g (make-graph :oh-graph (namestring dir) :buffer-pool-size 1000))
            (warnings '()) (problem nil))
        (handler-bind ((warning (lambda (c)
                                  (push (princ-to-string c) warnings)
                                  (muffle-warning c))))
          (call-with-engine-function
           'graph-db::snapshot
           (lambda (old)
             (declare (ignore old))
             (lambda (&rest args)
               (declare (ignore args))
               (error "no snapshot today")))
           (lambda ()
             (with-lost-flushes (path (and lost-p (search "heap.dat" path)))
               (handler-case (close-graph g)
                 (close-lost-writes-error (c) (setf problem c)))))))
        (is (eq lost-p (not (null problem))))
        (is (= (if lost-p 0 1)
               (count-if (lambda (w) (and (search "no snapshot today" w)
                                          (search "intact" w)))
                         warnings))
            "~S" warnings)
        (collect-garbage)))))

(test a-second-close-leaves-the-marker
  "GH #10021: closing the graph again does not make its store clean."
  (with-temp-directory (dir)
    (let ((g (make-graph :oh-graph (namestring dir) :buffer-pool-size 1000)))
      (is-true (with-lost-flushes (path (search "heap.dat" path))
                 (%oh-close-problem g)))
      (is (eq g (close-graph g :snapshot-p nil)))
      (is-true (probe-file (%oh-dirty-file dir)))
      (collect-garbage))))

(test a-close-that-lost-writes-puts-a-missing-marker-back
  "GH #10021: a marker deleted mid-session does not make it clean."
  (with-temp-directory (dir)
    (let ((g (make-graph :oh-graph (namestring dir) :buffer-pool-size 1000)))
      (delete-file (%oh-dirty-file dir))
      (is-true (%oh-lost-p "heap.dat"
                           (with-lost-flushes (path (search "heap.dat" path))
                             (%oh-close-problem g))))
      (is-true (probe-file (%oh-dirty-file dir)))
      (collect-garbage))))

(test a-marker-that-stays-is-not-already-gone
  "GH #10021: a .dirty marker that cannot be deleted is reported as that,
once everything is saved and closed."
  (with-temp-directory (dir)
    (let ((g (make-graph :oh-graph (namestring dir) :buffer-pool-size 1000))
          (warned nil) problem)
      (call-with-engine-function
       'graph-db::%delete-file
       (lambda (old)
         (lambda (file &rest args)
           (if (search ".dirty" (namestring file))
               (error "injected")
               (apply old file args))))
       (lambda ()
         (handler-bind ((dirty-marker-already-gone-warning
                          (lambda (c) (setf warned t) (muffle-warning c))))
           (setf problem (%oh-close-problem g)))))
      (is (typep problem 'dirty-marker-left-error) "~S" problem)
      (when (typep problem 'dirty-marker-left-error)
        (is (search "injected"
                    (princ-to-string (dirty-marker-left-cause problem))))
        (is (equal (namestring dir)
                   (namestring (dirty-marker-left-location problem))))
        (let ((text (princ-to-string problem)))
          (is (search (namestring dir) text))
          (is (search "injected" text))))
      (is-false warned)
      (is-false (graph-db::graph-open-p g))
      (is-true (probe-file (%oh-dirty-file dir)))
      (collect-garbage))))

(test a-memory-close-that-lost-writes-says-so
  "GH #10021: a memory graph maps its applied ops, on a peer, and no more."
  (with-temp-directory (dir)
    (let ((g (ppk-memory-device #'graph-db::make-memory-graph
                                (namestring dir))))
      (is-true (%oh-lost-p "applied-ops/"
                           (with-lost-flushes
                               (path (search "applied-ops" path))
                             (%oh-close-problem g))))
      (is-true (probe-file (%oh-dirty-file dir))))))

(test a-peer-close-that-lost-its-op-ids
  "GH #10021: a peer's applied ops are closed after the rest."
  (with-pv-device (g dir)
    (is-true (%oh-lost-p "applied-ops/"
                         (with-lost-flushes (path (search "applied-ops" path))
                           (%oh-close-problem g))))
    (is-true (probe-file (%oh-dirty-file dir)))))

(test a-peer-close-that-cannot-save-a-sidecar-says-so
  "GH #10021: a full disk refuses the sidecars too.  Each is tried."
  (loop for (function name) in '((graph-db::persist-field-stamps
                                  "field-stamps.dat")
                                 (graph-db::persist-node-origins
                                  "node-origins.dat")
                                 (graph-db::persist-peer-conflicts
                                  "conflicts.dat")
                                 (graph-db::persist-peer-rejections
                                  "rejections.dat"))
        do (with-pv-device (g dir)
             (let ((problem
                     (call-with-engine-function
                      function
                      (lambda (old)
                        (declare (ignore old))
                        (lambda (&rest args)
                          (declare (ignore args))
                          (error "injected")))
                      (lambda () (%oh-close-problem g)))))
               (is-true (%oh-lost-p name problem) "~A: ~S" name problem))
             (is-true (probe-file (%oh-dirty-file dir)) "~A" name))))

(test a-detach-that-lost-writes-returns-no-handle
  "GH #10021: DETACH-STORE signals what its close did."
  (with-clocked-store (g clock sys)
    clock sys
    (let ((dir (graph-db::location g)))
      (signals close-lost-writes-error
        (with-lost-flushes (path (search "heap.dat" path))
          (graph-db:detach-store g)))
      (is-true (probe-file (%oh-dirty-file dir))))))

(test a-compaction-that-lost-writes-stops
  "GH #10021: COMPACT-DEVICE replaces nothing when the old store, or the
new one, could not be saved."
  (dolist (part '("/" ".replacement"))
    (with-pv-device (g dir)
      (let ((id (pv-ship g (gen-id) (pv-data "kept" 0.5 0.5))))
        (signals close-lost-writes-error
          (with-lost-flushes
              (path (let ((path (substitute #\/ #\\ path)))
                      (and (search part path) (search "heap.dat" path))))
            (graph-db::compact-device g)))
        (is (eq (not (null (probe-file (%oh-dirty-file dir))))
                (equal part "/"))
            "~A" part)
        (setf g (pv-open (lambda (&rest args)
                           (apply #'open-graph
                                  (append args '(:if-not-closed :recover))))
                         dir))
        (let ((*graph* g))
          (is (equal "kept" (slot-value (lookup-vertex id) 'title))
              "~A" part))))))
