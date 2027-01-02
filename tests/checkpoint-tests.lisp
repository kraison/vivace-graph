;;;; tests/checkpoint-tests.lisp -- a whole copy of a store's files in
;;;; checkpoints/<id>/, taken with writers held and readers running
;;;; (GH #10119; docs/superpowers/specs/
;;;; 2026-12-31-checkpoints-design.md, sections 5, 7 and 16; the plan's
;;;; tasks 7 to 9).
;;;;
;;;; Nothing restores from a checkpoint yet (GH #10120).  A test reads
;;;; one by opening a copy of its directory as a store that was killed:
;;;; that is what its files are.

(in-package #:graph-db/test)

(def-suite checkpoint-suite
  :description "What a checkpoint holds, and what is left when it is cut."
  :in graph-db-suite)

(in-suite checkpoint-suite)

(def-vertex ck-thing ()
  ((label :type string)
   (n :type integer))
  :ck-graph)

(defun %ck-reset ()
  "Close what an earlier test that failed left open."
  (let ((left (graph-db:lookup-graph :ck-graph)))
    (when left
      (ignore-errors
       (graph-db::open-store-gate (graph-db::graph-gate left)))
      (ignore-errors (close-graph left :snapshot-p nil)))))

(defun %ck-make (root &rest keys)
  (%ck-reset)
  (apply #'make-graph :ck-graph root :buffer-pool-size 1000
         :durability :relaxed keys))

(defun %ck-open (root &rest keys)
  "Open the files at ROOT as a store that was killed: a checkpoint's
are a running store's."
  (%ck-reset)
  (unless (probe-file (graph-db::%marker-path root))
    (graph-db::%write-marker root))
  (apply #'open-graph :ck-graph root :buffer-pool-size 1000
         :durability :relaxed :if-not-closed :recover keys))

(defmacro with-ck-graph ((g root &rest keys) &body body)
  "BODY with G and *GRAPH* a fresh store at ROOT, a directory's
namestring bound here too; what is open under its name is closed after."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (let* ((,root (namestring ,dir))
              (,g (%ck-make ,root ,@keys)))
         (declare (ignorable ,root))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (%ck-reset)
           (collect-garbage))))))

(defun %ck-commit (label n)
  (id (with-transaction () (make-ck-thing :label label :n n))))

(defun %ck-things (g)
  "((LABEL . N) ...) of G's CK-THINGs, sorted by label."
  (sort (map-vertices (lambda (v)
                        (cons (slot-value v 'label) (slot-value v 'n)))
                      g :collect-p t :vertex-type 'ck-thing)
        #'string< :key #'car))

(defun %ck-names (root)
  "The names in ROOT's checkpoints/, sorted."
  (sort (copy-list (graph-db::%checkpoint-names root)) #'string<))

(defun %ck-name (id)
  (graph-db::%checkpoint-name id))

(defun %ck-root (root id)
  "The directory of ROOT's checkpoint ID, a native name."
  (graph-db::%checkpoint-root root id))

(defun %ck-print (location)
  "What LOCATION's held files hold, but the mark's."
  (graph-db::%held-fingerprint location
                               :except '("transaction-id.dat")))

(defun %ck-close-under (dir)
  "Close every open store whose files are under the directory DIR.  A
store that outlives its folder cannot be closed, and its files stay
open: on a system with a low limit the suites after this one then fail
to open theirs (CI run 114, macOS)."
  (let ((under (namestring (truename dir))))
    (dolist (graph (loop for g being the hash-values of graph-db::*graphs*
                         collect g))
      (let ((where (ignore-errors
                    (namestring (truename (graph-db::location graph))))))
        (when (and where (uiop:string-prefix-p under where))
          (ignore-errors
           (graph-db::open-store-gate (graph-db::graph-gate graph)))
          (ignore-errors (close-graph graph :snapshot-p nil)))))))

(defmacro with-ck-copy ((copy root id) &body body)
  "BODY with COPY the namestring of a copy of ROOT's checkpoint ID.  A
store that BODY leaves open in the copy is closed before the copy
goes."
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (graph-db::%copy-directory-tree (%ck-root ,root ,id) ,dir)
       (let ((,copy (namestring ,dir)))
         (unwind-protect (progn ,@body)
           (%ck-close-under ,dir))))))

(defun %ck-head-octets (file count)
  "The first COUNT octets of FILE, read through, holes and all."
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((octets (make-array count :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun %ck-mark-of (root)
  "The mark that the mark file at ROOT holds."
  (with-open-file (in (merge-pathnames "transaction-id.dat" root)
                      :element-type '(unsigned-byte 8))
    (let ((octets (graph-db::make-byte-vector 8)))
      (read-sequence octets in)
      (graph-db::deserialize-uint64 octets 0))))

;;; A memory graph, for the tests of its checkpoint below.

(def-vertex ck-mem-doc ()
  ((title :type string)
   (embedding :vector-index t))
  :ck-mem-graph)

(defun %ck-mem-reset ()
  (let ((left (graph-db:lookup-graph :ck-mem-graph)))
    (when left
      (ignore-errors
       (graph-db::open-store-gate (graph-db::graph-gate left)))
      (ignore-errors (close-graph left :snapshot-p nil)))))

(defmacro with-ck-memory-graph ((g root) &body body)
  (let ((dir (gensym "DIR")))
    `(with-temp-directory (,dir)
       (%ck-mem-reset)
       (let* ((,root (namestring ,dir))
              (,g (graph-db::make-memory-graph :ck-mem-graph ,root
                                               :durability :relaxed)))
         (declare (ignorable ,root))
         (unwind-protect (let ((*graph* ,g)) ,@body)
           (%ck-mem-reset)
           (collect-garbage))))))

(defun %ck-mem-doc (title)
  (id (with-transaction ()
        (make-ck-mem-doc :title title
                         :embedding (%sg-embedding 1.0)))))

(defun %ck-side-print (location)
  "What the held files at LOCATION hold, but the image and the mark's."
  (graph-db::%held-fingerprint
   location :except '("graph.img" "transaction-id.dat")))

;;; What it holds.

(test checkpoint-holds-the-commits-up-to-its-id
  (with-ck-graph (g root)
    (let ((ids (loop for i below 200
                     collect (%ck-commit (format nil "a~3,'0D" i) i))))
      ;; The last values of ten of them.
      (loop for id in ids for i below 10
            do (with-transaction ()
                 (let ((thing (copy (lookup-vertex id))))
                   (setf (slot-value thing 'n) (+ 1000 i))
                   (save thing))))
      (let ((held (%ck-things g))
            (id (graph-db:checkpoint-graph g)))
        (is (integerp id))
        (is (= id (graph-db::load-highest-transaction-id g)))
        (is (eql id (graph-db:graph-checkpoint-id g)))
        (is (equal (list (%ck-name id)) (%ck-names root)))
        (is (= id (%ck-mark-of (%ck-root root id))))
        (dotimes (i 50)
          (%ck-commit (format nil "b~3,'0D" i) i))
        (is (= 250 (length (%ck-things g))))
        (with-ck-copy (copy root id)
          (close-graph g :snapshot-p nil)
          (let ((c (%ck-open copy)))
            (is (equal held (%ck-things c)))
            (is (= 200 (length (%ck-things c))))
            (is (= id (graph-db::load-highest-transaction-id c)))
            ;; And it goes on as a store.
            (let ((*graph* c))
              (%ck-commit "later" 1))
            (is (= 201 (length (%ck-things c))))))))))

(test checkpoint-holds-unsynced-pages
  ;; Right after the commits: the pages are in the mapping, and may
  ;; not be in the files.  The copy reads them all the same.
  (with-ck-graph (g root)
    (dotimes (i 300)
      (%ck-commit (format nil "p~3,'0D" i) i))
    (let ((id (graph-db:checkpoint-graph g)))
      (is (equal (%ck-print root) (%ck-print (%ck-root root id))))
      (is-true (find "heap.dat" (%ck-print (%ck-root root id))
                     :key #'first :test #'string=))
      ;; Not by the extents the system reports, which the copy reads
      ;; too: every octet of the heap that is in use.
      (let ((used (graph-db::memory-pointer (graph-db::heap g))))
        (is (< 4096 used))
        (is (equalp (%ck-head-octets (merge-pathnames "heap.dat" root)
                                     used)
                    (%ck-head-octets
                     (merge-pathnames
                      "heap.dat"
                      (graph-db::%checkpoint-directory root id))
                     used))))
      (is (equalp (%sg-octets (merge-pathnames "schema.dat" root))
                  (%sg-octets (merge-pathnames
                               "schema.dat"
                               (graph-db::%checkpoint-directory
                                root id))))))))

(test checkpoint-leaves-out-what-it-should
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (graph-db:snapshot g)
    (let* ((id (graph-db:checkpoint-graph g))
           (names (graph-db::%posix-directory-names (%ck-root root id))))
      (dolist (name '("tx" "txn-log" "checkpoints" ".dirty" "disclosed"))
        (is-false (member name names :test #'string=)
                  "~A is in the checkpoint" name))
      (dolist (name '("heap.dat" "schema.dat" "transaction-id.dat"
                      "vertex"))
        (is-true (member name names :test #'string=)
                 "~A is not in the checkpoint" name))
      (is-false (find-if (lambda (name) (%sfl-ends-with ".tmp" name))
                         (mapcar #'first
                                 (%ck-print (%ck-root root id)))))))
  ;; A hub's lists of what each device was sent.
  (with-ds-hub (hub restart)
    (is-true (functionp #'restart))
    (ds-register hub)
    (let ((id (id (with-transaction ()
                    (make-g-person :name "n" :age 5)))))
      (graph-db::disclose-nodes hub *ds-origin* (list id)))
    (let* ((root (graph-db::location hub))
           (id (graph-db:checkpoint-graph hub))
           (names (graph-db::%posix-directory-names (%ck-root root id))))
      (is-true (probe-file (merge-pathnames "disclosed/" root)))
      (is-false (member "disclosed" names :test #'string=)))))

(test checkpoint-keeps-one
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((first (graph-db:checkpoint-graph g)))
      (%ck-commit "b" 2)
      (let ((second (graph-db:checkpoint-graph g)))
        (is (< first second))
        (is (equal (list (%ck-name second)) (%ck-names root)))
        (is (eql second (graph-db:graph-checkpoint-id g)))))))

(test checkpoint-of-an-idle-store-is-the-last
  (with-ck-graph (g root)
    (let ((a (%ck-commit "a" 1)))
      (let* ((id (graph-db:checkpoint-graph g))
             (sentinel (merge-pathnames
                        "sentinel"
                        (graph-db::%checkpoint-directory root id))))
        ;; A copy made again would take this away.
        (graph-db::%touch-file sentinel)
        (is (eql id (graph-db:checkpoint-graph g)))
        (is-true (probe-file sentinel))
        ;; A transaction that only read moves the mark and writes
        ;; nothing that a checkpoint holds.
        (with-transaction () (lookup-vertex a))
        (is (< id (graph-db::load-highest-transaction-id g)))
        (is (eql id (graph-db:checkpoint-graph g)))
        (is-true (probe-file sentinel))
        (is (equal (list (%ck-name id)) (%ck-names root)))))))

(test checkpoint-after-an-unlogged-change-is-new
  ;; An index built: a writer passed the gate, and no commit has a
  ;; record.  The checkpoint has the last one's id and takes its place.
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let* ((id (graph-db:checkpoint-graph g))
           (sentinel (merge-pathnames
                      "sentinel"
                      (graph-db::%checkpoint-directory root id))))
      (graph-db::%touch-file sentinel)
      (unwind-protect
           (progn
             (graph-db:ensure-index 'ck-thing 'label :ck-graph)
             (is-false (equal (%ck-print root)
                              (%ck-print (%ck-root root id))))
             (is (eql id (graph-db:checkpoint-graph g)))
             (is-false (probe-file sentinel))
             (is (equal (list (%ck-name id)) (%ck-names root)))
             (is (equal (%ck-print root)
                        (%ck-print (%ck-root root id)))))
        (graph-db:undef-index ck-thing :ck-graph :slots (label))))))

;;; Its order on the disk.

(defun %ck-events (thunk)
  "Run THUNK.  => its flushes and its renames of directories, the
oldest first: (:FILE PATH), (:DIRECTORY PATH), (:RENAME NEW)."
  (let ((events '()))
    (%sfl-call-noting
     'graph-db::%posix-rename
     (lambda (old new)
       (declare (ignore old))
       (push (list :rename (graph-db::%native-path new)) events))
     (lambda ()
       (with-flushes-recorded (events) (funcall thunk))))
    (reverse events)))

(test checkpoint-is-flushed-before-its-rename
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let* ((id nil)
           (events (%ck-events
                    (lambda () (setf id (graph-db:checkpoint-graph g)))))
           (tmp (format nil "checkpoints/~A.tmp/" (%ck-name id)))
           (rename (position-if
                    (lambda (event)
                      (and (eq :rename (first event))
                           (%sfl-ends-with
                            (format nil "checkpoints/~A" (%ck-name id))
                            (second event))))
                    events)))
      (is-true rename)
      (when rename
        (flet ((flushed-before (kind suffix)
                 (let ((at (%sfl-position events kind suffix)))
                   (and at (< at rename)))))
          ;; Each copied file, each directory, then the rename.
          (dolist (name '("heap.dat" "schema.dat" "transaction-id.dat"
                          "vertex/table.dat"))
            (is-true (flushed-before
                      :file (concatenate 'string tmp name))
                     "~A is not flushed before the rename" name))
          (is-true (flushed-before
                    :directory (concatenate 'string tmp "vertex/")))
          (is-true (flushed-before :directory tmp))
          ;; Then checkpoints/, and the store's directory, which lists
          ;; checkpoints/ for the first time.
          (let ((listed (%sfl-position events :directory "checkpoints/"
                                       :from-end t))
                (store (position (list :directory
                                       (graph-db::%store-root root))
                                 events :test #'equal :from-end t)))
            (is-true (and listed (< rename listed)))
            (is-true (and store (< rename store)))))))))

;;; Refusals.

(test checkpoint-under-the-manager-lock-signals
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (graph-db::with-transaction-manager-lock
        ((graph-db::transaction-manager g))
      (signals graph-db:checkpoint-inside-write-error
        (graph-db:checkpoint-graph g)))
    (graph-db::with-store-gate (g)
      (signals graph-db:checkpoint-inside-write-error
        (graph-db:checkpoint-graph g)))
    ;; From a hook of a commit, which is past the gate no longer.
    (let ((result nil))
      (let ((graph-db::*after-commit-hooks*
              (list (lambda (tx)
                      (declare (ignore tx))
                      (setf result (graph-db:checkpoint-graph g))))))
        (%ck-commit "b" 2))
      (is (integerp result)))
    (is (= 1 (length (%ck-names root))))
    (is-false (graph-db::store-gate-closed-p (graph-db::graph-gate g)))))

(test checkpoint-of-a-closed-store-refuses
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (close-graph g :snapshot-p nil)
    (signals graph-db:store-not-accepting-error
      (graph-db:checkpoint-graph g))
    (is (null (%ck-names root)))))

(test checkpoint-without-a-log-refuses
  ;; A store made as an engine before the commit log made it.
  (with-temp-directory (dir)
    (%ck-reset)
    (let ((g (let ((graph-db::*commits-to-files-p* t))
               (make-graph :ck-graph (namestring dir)
                           :buffer-pool-size 1000))))
      (unwind-protect
           (let ((*graph* g))
             (%ck-commit "a" 1)
             ;; Its own refusal, before the gate is closed.
             (is-true (search "keeps no commit log"
                              (handler-case
                                  (progn (graph-db:checkpoint-graph g) "")
                                (error (c) (princ-to-string c)))))
             (is (null (%ck-names (namestring dir))))
             (is-false (graph-db::store-gate-closed-p
                        (graph-db::graph-gate g))))
        (%ck-reset)))))

(test checkpoint-of-a-stopped-store-refuses
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (graph-db::stop-store g "a test stopped it")
    (signals graph-db:store-not-accepting-error
      (graph-db:checkpoint-graph g))
    (is (null (%ck-names root)))))

(test checkpoint-of-a-store-that-stops-fails
  ;; It stops while its files are copied: the copy is of files that
  ;; may not go with the log.
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((graph-db::*checkpoint-cut*
            (lambda (step)
              (when (eql step 4)
                (graph-db::stop-store g "a test stopped it")))))
      (signals graph-db:store-not-accepting-error
        (graph-db:checkpoint-graph g)))
    (is (null (%ck-names root)))
    (is (null (graph-db:graph-checkpoint-id g)))
    (is-false (graph-db::store-gate-closed-p (graph-db::graph-gate g)))))

(defun %ck-call-with-room (room thunk)
  "Run THUNK with %VOLUME-ROOM answering ROOM, or calling it when it is
a function."
  (let ((orig (fdefinition 'graph-db::%volume-room)))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%volume-room)
                 (lambda (path)
                   (declare (ignorable path))
                   (if (functionp room) (funcall room) room)))
           (funcall thunk))
      (setf (fdefinition 'graph-db::%volume-room) orig))))

(test checkpoint-without-room-refuses
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((held (graph-db::%held-octets root)))
      (is (plusp held))
      ;; A tenth more than the held files is asked.
      (%ck-call-with-room
       held
       (lambda ()
         (signals graph-db:disk-room-low-error
           (graph-db:checkpoint-graph g))))
      (is (null (%ck-names root)))
      (is-false (graph-db::store-gate-closed-p
                 (graph-db::graph-gate g)))
      (%ck-call-with-room
       (* 2 held)
       (lambda () (is (integerp (graph-db:checkpoint-graph g)))))
      ;; Where the system does not say, it goes on.
      (%ck-commit "b" 2)
      (%ck-call-with-room
       nil
       (lambda () (is (integerp (graph-db:checkpoint-graph g)))))
      (%ck-commit "c" 3)
      (%ck-call-with-room
       (lambda () (error "the volume cannot be asked"))
       (lambda () (is (integerp (graph-db:checkpoint-graph g))))))))

(test commits-do-not-ask-volume-room
  (with-ck-graph (g root)
    (let ((asked 0))
      (%ck-call-with-room
       (lambda () (incf asked) 1)
       (lambda ()
         (%ck-commit "a" 1)
         (with-transaction () (map-vertices #'identity g))))
      (is (= 0 asked))
      (is (= 1 (length (%ck-things g)))))))

#-win32
(test volume-room-is-near-df
  (with-temp-directory (dir)
    (let* ((root (graph-db::%native-path dir))
           (room (graph-db::%volume-room root))
           (line (second
                  (uiop:split-string
                   (uiop:run-program (list "df" "-Pk" root)
                                     :output :string)
                   :separator '(#\Newline))))
           (fields (remove "" (uiop:split-string line) :test #'string=))
           (available (* 1024 (parse-integer (fourth fields)))))
      (is (integerp room))
      (is (< (abs (- room available)) (max (floor available 10)
                                           (* 64 1024 1024)))
          "%VOLUME-ROOM says ~D, df says ~D" room available))))

;;; From inside a write while another checkpoint is being taken: the
;;; one in flight waits for this thread, so this thread must not wait
;;; for it (the review of the branch, I1).

(defun %ck-inside-while-another (g enter ask)
  "ENTER is called with a function to run inside a write of G; from
there, once another thread's checkpoint of G is waiting, ASK is called.
=> what ASK answered, or :HUNG."
  (let* ((inside (bt:make-semaphore)) (result :hung)
         (gate (graph-db::graph-gate g))
         (asker (%sg-thread
                 (lambda ()
                   (funcall
                    enter
                    (lambda ()
                      (bt:signal-semaphore inside)
                      (when (%sg-eventually
                             (lambda ()
                               (graph-db::store-gate-closed-p gate)))
                        ;; The other holds the checkpoint lock by now.
                        (sleep 0.1)
                        (setf result
                              (handler-case (funcall ask)
                                (graph-db:checkpoint-inside-write-error ()
                                  :signalled)))))))))
         (taker nil))
    (is-true (bt:wait-on-semaphore inside :timeout 10))
    (setf taker (%sg-thread
                 (lambda ()
                   (ignore-errors (graph-db:checkpoint-graph g)))))
    (is-true (%sg-ended-p asker 15))
    (is-true (%sg-ended-p taker 15))
    result))

(test checkpoint-from-inside-a-write-never-waits-for-another
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (is (eq :signalled
            (%ck-inside-while-another
             g
             (lambda (inside) (graph-db::with-store-gate (g)
                                (funcall inside)))
             (lambda () (graph-db:checkpoint-graph g)))))
    ;; A close from there does not wait either.
    (%ck-commit "b" 2)
    (is (eq :signalled
            (%ck-inside-while-another
             g
             (lambda (inside) (graph-db::with-store-gate (g)
                                (funcall inside)))
             (lambda () (close-graph g :snapshot-p nil)))))
    (is-true (graph-db::graph-open-p g))
    (is (= 1 (length (%ck-names root))))
    (is-false (graph-db::store-gate-closed-p (graph-db::graph-gate g))))
  (with-ck-memory-graph (g root)
    (%ck-mem-doc "a")
    (is (eq :signalled
            (%ck-inside-while-another
             g
             (lambda (inside)
               (graph-db::with-transaction-manager-lock
                   ((graph-db::transaction-manager g))
                 (funcall inside)))
             (lambda () (graph-db:checkpoint-graph g)))))
    (is-false (graph-db::store-gate-closed-p (graph-db::graph-gate g)))))

(test checkpoint-keeps-the-one-it-took
  ;; A whole directory of a higher id, from files put back by hand or
  ;; another store's: the one just taken is not the one deleted (I2).
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (%ck-make-directory root (%ck-name #xffffff))
    (let ((id (graph-db:checkpoint-graph g)))
      (is (< id #xffffff))
      (is (equal (list (%ck-name id)) (%ck-names root)))
      (is (eql id (graph-db:graph-checkpoint-id g)))))
  (with-ck-memory-graph (g root)
    (%ck-mem-doc "a")
    (%ck-make-directory root (%ck-name #xffffff) "schema.dat")
    (let ((id (graph-db:checkpoint-graph g)))
      (is (equal (list (%ck-name id)) (%ck-names root))))))

(test checkpoint-replaces-over-a-leftover
  ;; One set aside by a replacement whose last delete was cut (M1).
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((id (graph-db:checkpoint-graph g)))
      (%ck-make-directory root (concatenate 'string (%ck-name id) ".old")
                          "junk")
      (unwind-protect
           (progn
             (graph-db:ensure-index 'ck-thing 'label :ck-graph)
             (is (eql id (graph-db:checkpoint-graph g)))
             (is (equal (list (%ck-name id)) (%ck-names root))))
        (graph-db:undef-index ck-thing :ck-graph :slots (label))))))

(test checkpoint-flushes-the-store-directory-each-time
  ;; checkpoints/ may be there from one that failed before its rename,
  ;; and the store's directory never flushed since (M2).
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (ensure-directories-exist (merge-pathnames "checkpoints/" root))
    (let ((events (%ck-events
                   (lambda () (graph-db:checkpoint-graph g)))))
      (is-true (member (list :directory (graph-db::%store-root root))
                       events :test #'equal)))))

#-win32
(test checkpoint-passes-over-a-pipe
  ;; A name in the store's directory that is no file of its (M3).
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((pipe (graph-db::%native-path (merge-pathnames "a-pipe" root)))
          (id nil))
      (uiop:run-program (list "mkfifo" pipe))
      (let ((taker (%sg-thread
                    (lambda ()
                      (setf id (graph-db:checkpoint-graph g))))))
        (unless (%sg-eventually
                 (lambda () (not (bt:thread-alive-p taker))) 10)
          ;; A writer lets the blocked open go.
          (ignore-errors
           (with-open-file (out pipe :direction :output
                                     :if-exists :append)
             (write-char #\x out))))
        (is-true (%sg-ended-p taker 10)))
      (is (integerp id))
      (when id
        (is-false (member "a-pipe" (graph-db::%posix-directory-names
                                    (%ck-root root id))
                          :test #'string=)))
      (delete-file pipe))))

;;; More refusals, and what a checkpoint finds in its way.

(test checkpoint-of-a-store-that-takes-no-work-refuses
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((manager (graph-db::transaction-manager g)))
      ;; As while a shadow of it is loaded.
      (setf (graph-db::accepting-p manager) :read-only)
      (unwind-protect
           (is (eq :shadow-load
                   (handler-case (progn (graph-db:checkpoint-graph g)
                                        nil)
                     (graph-db:store-not-accepting-error (c)
                       (graph-db::store-not-accepting-reason c)))))
        (setf (graph-db::accepting-p manager) t)))
    ;; Its log in doubt, and the store not stopped yet.
    (let ((log (graph-db::commit-log g)))
      (setf (graph-db::commit-log-in-doubt log) t)
      (unwind-protect
           (signals graph-db:store-not-accepting-error
             (graph-db:checkpoint-graph g))
        (setf (graph-db::commit-log-in-doubt log) nil)))
    (is (null (%ck-names root)))
    (is (integerp (graph-db:checkpoint-graph g)))))

(test checkpoint-without-the-tripwire
  ;; As a consumer runs it: the suites have the switch on.
  (with-ck-graph (g root)
    (dotimes (i 20) (%ck-commit (format nil "n~2,'0D" i) i))
    (let ((id (let ((graph-db::*gate-tripwire* nil))
                (graph-db:checkpoint-graph g))))
      (is (null graph-db::*tripwire-roots*))
      (is (equal (%ck-print root) (%ck-print (%ck-root root id))))
      (is (= id (%ck-mark-of (%ck-root root id)))))))

(test checkpoint-clears-what-is-in-its-way
  ;; A directory of its own id's left by one that was cut, and a file
  ;; of the store's with a short name.
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (with-open-file (out (merge-pathnames "x" root) :direction :output)
      (write-string "short" out))
    (let ((id (graph-db::load-highest-transaction-id g)))
      (%ck-make-directory root (concatenate 'string (%ck-name id) ".tmp")
                          "junk")
      (is (eql id (graph-db:checkpoint-graph g)))
      (is (equal (list (%ck-name id)) (%ck-names root)))
      (let ((names (graph-db::%posix-directory-names (%ck-root root id))))
        (is-false (member "junk" names :test #'string=))
        (is-true (member "x" names :test #'string=))))
    (signals error
      (graph-db::%delete-checkpoint-tree (graph-db::%store-root root)))
    (is-true (probe-file (merge-pathnames "heap.dat" root)))))

#-win32
(test volume-room-of-no-place-is-not-known
  (is (null (graph-db::%volume-room "/no/such/place/at/all"))))

;;; With the store in use.

(test checkpoint-with-readers
  (with-ck-graph (g root)
    (let ((ids '()))
      (dotimes (batch 20)
        (with-transaction ()
          (dotimes (i 1000)
            (let ((n (+ i (* 1000 batch))))
              (push (id (make-ck-thing :label (format nil "r~5,'0D" n)
                                       :n n))
                    ids)))))
      (let* ((some (subseq ids 0 4))
             (copying nil) (stop nil)
             (during (list 0 0 0 0))
             (readers
               (loop for id in some
                     for cell on during
                     collect (let ((id id) (cell cell))
                               (%sg-thread
                                (lambda ()
                                  (loop until stop
                                        do (with-transaction ()
                                             (lookup-vertex id))
                                           (when copying
                                             (incf (car cell))))))))))
        (let ((graph-db::*checkpoint-cut*
                (lambda (step)
                  (when (eql step 4)
                    (setf copying t)
                    (sleep 0.5)
                    (setf copying nil)))))
          (is (integerp (graph-db:checkpoint-graph g))))
        (setf stop t)
        (is-true (every #'%sg-ended-p readers))
        (dolist (count during)
          (is (plusp count)
              "a reader finished no transaction during the copy"))))))

(test checkpoint-fingerprint-catches-a-writer
  ;; A write that no check in a writer sees: the files differ after.
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((graph-db::*checkpoint-cut*
            (lambda (step)
              (when (eql step 4)
                (let ((graph-db::*tripwire-roots* '())
                      (mf (graph-db::memory-mmap (graph-db::heap g))))
                  (graph-db::set-byte
                   mf 4096 (logxor 1 (graph-db::get-byte mf 4096))))))))
      (let ((c (%sg-passed-error
                (lambda () (graph-db:checkpoint-graph g)))))
        (is-true c)
        (when c
          (is (equal '("heap.dat") (graph-db::gate-passed-files c))))))
    (is (null (%ck-names root)))
    (is (null graph-db::*tripwire-roots*))
    (is-false (graph-db::store-gate-closed-p (graph-db::graph-gate g)))
    ;; Put back, for the close.
    (let ((mf (graph-db::memory-mmap (graph-db::heap g))))
      (graph-db::set-byte mf 4096
                          (logxor 1 (graph-db::get-byte mf 4096))))))

(test close-waits-for-a-checkpoint
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let* ((at-copy (bt:make-semaphore)) (go-on (bt:make-semaphore))
           (closed nil)
           (taker (%sg-thread
                   (lambda ()
                     (let ((graph-db::*checkpoint-cut*
                             (lambda (step)
                               (when (eql step 4)
                                 (bt:signal-semaphore at-copy)
                                 (bt:wait-on-semaphore go-on
                                                       :timeout 10)))))
                       (graph-db:checkpoint-graph g))))))
      (is-true (bt:wait-on-semaphore at-copy :timeout 10))
      (let ((closer (%sg-thread
                     (lambda ()
                       (close-graph g :snapshot-p nil)
                       (setf closed t)))))
        (sleep 0.3)
        (is-false closed)
        (bt:signal-semaphore go-on)
        (is-true (%sg-ended-p taker))
        (is-true (%sg-ended-p closer))
        (is-true closed)
        (is (= 1 (length (%ck-names root))))))))

;;; A checkpoint that is cut, and the open after it.  A kill cannot be
;;; made here: the store's directory is copied where the kill would
;;; come, and the copy is opened.

(defun %ck-cut-at (g root step copy)
  "Take a checkpoint of G that is cut after STEP, with the store's
directory copied to COPY just before."
  (catch 'ck-cut
    (let ((graph-db::*checkpoint-cut*
            (lambda (at)
              (when (eql at step)
                (graph-db::%copy-directory-tree root copy)
                (throw 'ck-cut nil)))))
      (graph-db:checkpoint-graph g))))

(defun %ck-after-a-cut (step &key same-id)
  "=> the names in checkpoints/ that an open finds and leaves when a
checkpoint of a store with one whole checkpoint is killed after STEP,
the whole one's name, the one's being taken, and the labels the opened
store holds.  With SAME-ID the second has the first's id."
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((first (graph-db:checkpoint-graph g)))
      (if same-id
          (graph-db:ensure-index 'ck-thing 'n :ck-graph)
          (%ck-commit "b" 2))
      (let ((second (if same-id
                        first
                        (graph-db::load-highest-transaction-id g))))
        (with-temp-directory (copy)
          (unwind-protect
               (progn
                 (%ck-cut-at g root step copy)
                 ;; The store that was not killed goes on.
                 (is-false (graph-db::store-gate-closed-p
                            (graph-db::graph-gate g)))
                 (%ck-commit "c" 3)
                 (is (integerp (graph-db:checkpoint-graph g)))
                 (is (= 1 (length (%ck-names root)))))
            (when same-id
              (graph-db:undef-index ck-thing :ck-graph :slots (n))))
          (close-graph g :snapshot-p nil)
          (let* ((before (%ck-names (namestring copy)))
                 (c (%ck-open (namestring copy)))
                 (found (graph-db:graph-checkpoint-id c))
                 (labels (mapcar #'car (%ck-things c))))
            (close-graph c :snapshot-p nil)
            (values (%ck-names (namestring copy))
                    (%ck-name first) (%ck-name second)
                    labels found first second before)))))))

(test checkpoint-cut-at-each-step
  (dolist (step '(2 3 4 5 6 7 8))
    (multiple-value-bind (names first second labels found first-id
                          second-id)
        (%ck-after-a-cut step)
      ;; One whole directory and no more: the one before up to the
      ;; rename, the new one after it.
      (let ((new-p (>= step 7)))
        (is (equal (list (if new-p second first)) names)
            "after a cut at step ~D an open leaves ~S" step names)
        (is (eql (if new-p second-id first-id) found)
            "after a cut at step ~D an open reads ~S" step found))
      (is (equal '("a" "b") labels)))))

(test checkpoint-of-the-same-id-cut-between-its-renames
  (dolist (step '(6 :between-renames 7))
    (multiple-value-bind (names first second labels found first-id
                          second-id before)
        (%ck-after-a-cut step :same-id t)
      (declare (ignore second second-id labels))
      (is (equal (list first) names)
          "after a cut at ~S an open leaves ~S" step names)
      (is (eql first-id found))
      (when (eq step :between-renames)
        ;; The old one was set aside, and the open puts it back.
        (is-true (member (concatenate 'string first ".old") before
                         :test #'string=))))))

;;; The open.

(defun %ck-make-directory (root name &optional (file "heap.dat"))
  (let ((path (merge-pathnames
               (format nil "checkpoints/~A/~A" name file) root)))
    (ensure-directories-exist path)
    (graph-db::%touch-file path)))

(test open-sweeps-what-a-cut-checkpoint-left
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (close-graph g :snapshot-p nil)
    ;; Two whole ones, one being made, one set aside beside its whole
    ;; one, one set aside alone, and a name that is no checkpoint's.
    (dolist (name (list (%ck-name 5) (%ck-name 9)
                        (concatenate 'string (%ck-name 12) ".tmp")
                        (concatenate 'string (%ck-name 9) ".old")
                        (concatenate 'string (%ck-name 11) ".old")
                        "notes"))
      (%ck-make-directory root name))
    (let ((o (open-graph :ck-graph root :buffer-pool-size 1000)))
      (is (eql 11 (graph-db:graph-checkpoint-id o)))
      (is (equal (list (%ck-name 11) "notes") (%ck-names root)))
      (close-graph o :snapshot-p nil))
    ;; A second open has nothing to do, and reads the id.
    (let ((events '()) (o nil))
      (with-flushes-recorded (events)
        (setf o (open-graph :ck-graph root :buffer-pool-size 1000)))
      (is (eql 11 (graph-db:graph-checkpoint-id o)))
      (is-false (find-if (lambda (event)
                           (%sfl-ends-with "checkpoints/"
                                           (second event)))
                         events))
      (close-graph o :snapshot-p nil))))

(test open-reads-the-checkpoint-id
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((id (graph-db:checkpoint-graph g)))
      (%ck-commit "b" 2)
      (close-graph g :snapshot-p nil)
      (let ((o (open-graph :ck-graph root :buffer-pool-size 1000)))
        (is (eql id (graph-db:graph-checkpoint-id o)))
        (is (equal (list (%ck-name id)) (%ck-names root)))
        ;; The first of an open copies, whatever was written.
        (let ((sentinel (merge-pathnames
                         "sentinel"
                         (graph-db::%checkpoint-directory root id))))
          (graph-db::%touch-file sentinel)
          (let ((*graph* o))
            (is (< id (graph-db:checkpoint-graph o))))
          (is (= 1 (length (%ck-names root)))))
        (close-graph o :snapshot-p nil)))))

(test an-open-makes-no-checkpoints-directory
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (close-graph g :snapshot-p nil)
    (let ((o (open-graph :ck-graph root :buffer-pool-size 1000)))
      (is (null (graph-db:graph-checkpoint-id o)))
      (is-false (probe-file (merge-pathnames "checkpoints/" root)))
      (close-graph o :snapshot-p nil))
    (is-false (probe-file (merge-pathnames "checkpoints/" root)))))

;;; The log is kept above a checkpoint (the plan's task 8): what a
;;; store wrote since its checkpoint is in no other place.

(defun %ck-above (id ids)
  (remove-if (lambda (other) (<= other id)) ids))

(defun %ck-claims-store (dir &rest keys)
  "A plain store of IX-CLAIMs in DIR that keeps none of its log for
readers: without a checkpoint it lets go of all but its last segment."
  (apply #'make-graph *ix-graph-name* (namestring dir)
         :buffer-pool-size 1000 :log-keep-size 0 keys))

(test log-is-kept-above-a-checkpoint
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (%fd-with-opened (g (%ck-claims-store dir))
        (%fd-commits 10)
        (let* ((id (graph-db:checkpoint-graph g))
               (due (%fd-commits 60)))
          (is (< 5 (length (%fd-segments g))))
          (graph-db::retire-log g)
          (is (equal due (%ck-above id (%fd-log-ids g))))
          (is (< 5 (length (%fd-segments g)))))))))

(test log-below-a-checkpoint-goes
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (%fd-with-opened (g (%ck-claims-store dir))
        (%fd-commits 3)
        (graph-db:checkpoint-graph g)
        (let* ((before (%fd-commits 30))
               (id (graph-db:checkpoint-graph g))
               (after (%fd-commits 30)))
          (graph-db::retire-log g)
          (let ((kept (%fd-log-ids g)))
            (is (equal after (%ck-above id kept)))
            ;; What was wholly below the second one is gone: a
            ;; segment holds seven commits or so.
            (is (< (nth 10 before) (first kept)))))))))

(test a-newer-checkpoint-lets-the-log-go
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (%fd-with-opened (g (%ck-claims-store dir))
        (%fd-commits 3)
        (graph-db:checkpoint-graph g)
        (%fd-commits 60)
        (graph-db::retire-log g)
        (is (< 5 (length (%fd-segments g))))
        (graph-db:checkpoint-graph g)
        (is-true (%lg-wait-until
                  (lambda () (>= 2 (length (%fd-segments g)))) 5))))))

(test log-is-kept-while-a-checkpoint-is-taken
  ;; The store's first: its id is on no slot until it is in place,
  ;; and commits go on from the moment the gate opens.
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (%fd-with-opened (g (%ck-claims-store dir))
        (%fd-commits 3)
        (let* ((due nil)
               (id (let ((graph-db::*checkpoint-cut*
                           (lambda (step)
                             (when (eql step 5)
                               (setf due (%fd-commits 60))
                               (graph-db::retire-log g)))))
                     (graph-db:checkpoint-graph g))))
          (is (= 60 (length due)))
          (is (equal due (%ck-above id (%fd-log-ids g))))
          (is (null (graph-db::checkpoint-pending-id g))))
        ;; One that fails leaves nothing held back.
        (%fd-commits 1)
        (let ((graph-db::*checkpoint-cut*
                (lambda (step)
                  (when (eql step 5) (error "a test cut it")))))
          (signals error (graph-db:checkpoint-graph g)))
        (is (null (graph-db::checkpoint-pending-id g)))))))

(test open-keeps-the-log-above-a-checkpoint
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (with-temp-directory (dir)
      (with-temp-directory (copy)
        (let (id due)
          (%fd-with-opened (g (%ck-claims-store dir))
            (%fd-commits 3)
            (setf id (graph-db:checkpoint-graph g)
                  due (%fd-commits 30))
            ;; As a kill would leave it, for the recovering open.
            (graph-db::%copy-directory-tree (namestring dir) copy))
          ;; A clean close and open of a plain store.
          (%fd-with-opened (g (open-graph *ix-graph-name* (namestring dir)
                                          :buffer-pool-size 1000
                                          :log-keep-size 0))
            (is (eql id (graph-db:graph-checkpoint-id g)))
            (is (equal due (%ck-above id (%fd-log-ids g)))))
          (%fd-with-opened (g (open-graph *ix-graph-name*
                                          (namestring copy)
                                          :buffer-pool-size 1000
                                          :log-keep-size 0
                                          :if-not-closed :recover))
            (is (eql id (graph-db:graph-checkpoint-id g)))
            (is (equal due (%ck-above id (%fd-log-ids g))))))))))

(test a-master-keeps-its-log-above-a-checkpoint
  (%tl-with ((graph-db::*log-segment-size* 4096))
    (%fd-with-master (g dir :log-keep-size 0)
      (%fd-commits 3)
      (let* ((id (graph-db:checkpoint-graph g))
             (due (%fd-commits 60)))
        (graph-db::retire-log g)
        (is (equal due (%ck-above id (%fd-log-ids g))))))))

(test a-hub-keeps-its-log-above-a-checkpoint
  (%tl-with ((graph-db::*log-segment-size* 400)
             (graph-db::*log-keep-size* 0))
    (with-ds-hub (hub restart)
      (is-true (functionp #'restart))
      (let* ((person (toy-person "p"))
             (id (graph-db:checkpoint-graph hub)))
        (dolist (age '(2 3 4 5 6 7 8 9)) (toy-set person 'age age))
        (is (< 3 (length (%fd-segments hub))))
        (graph-db::retire-log hub)
        (is (= 8 (length (%ck-above id (%fd-log-ids hub)))))
        (is (>= id (%pf-starts-above hub)))))))

(test a-device-keeps-its-log-above-a-checkpoint
  (%tl-with ((graph-db::*log-segment-size* 100))
    (%rl-with-store (path)
      (%rl-with-graph (g (%pf-device-with-ops path 2))
        (let ((id (graph-db:checkpoint-graph g)))
          (dotimes (i 3) (%pk-commit (format nil "v~D" i)))
          (let ((ids (mapcar #'first (%pf-ops g))))
            (is (= 5 (length ids)))
            ;; Its hub has all of them: without the checkpoint all
            ;; but the last segment would go.
            (graph-db::persist-peer-push-ack (first (last ids)) g)
            (graph-db::retire-log g)
            (is (equal (%ck-above id ids)
                       (%ck-above id (mapcar #'first (%pf-ops g)))))
            (is (= 3 (length (%ck-above id ids))))))))))

;;; Whole-directory copies (the plan's task 9): a copy of a store for
;;; another use leaves its checkpoints behind and is on the disk when
;;; it is used.  The tests' own copies, of a store that is open, take
;;; everything and flush nothing.

(defun %ck-top-names (dir)
  (sort (graph-db::%posix-directory-names
         (graph-db::%native-path (graph-db::%directory-pathname dir)))
        #'string<))

(test copy-of-a-store-takes-what-it-is-told
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((id (graph-db:checkpoint-graph g)))
      (close-graph g :snapshot-p nil)
      ;; All of it, and nothing flushed.
      (with-temp-directory (copy)
        (let ((events '()))
          (with-flushes-recorded (events)
            (graph-db::%copy-directory-tree root copy))
          (is (null events)))
        (is (equal (%ck-top-names root) (%ck-top-names copy)))
        (is-true (probe-file
                  (merge-pathnames
                   (format nil "checkpoints/~A/heap.dat" (%ck-name id))
                   copy))))
      ;; Without its checkpoints, and a file of its own.
      (with-temp-directory (copy)
        (graph-db::%copy-directory-tree
         root copy :except '("checkpoints" "schema.dat"))
        (is (equal (remove-if (lambda (name)
                                (member name
                                        '("checkpoints" "schema.dat")
                                        :test #'string=))
                              (%ck-top-names root))
                   (%ck-top-names copy)))
        ;; A name is left out at the top alone.
        (is-true (probe-file (merge-pathnames "vertex/table.dat" copy)))
        (is-true (probe-file (merge-pathnames "tx/" copy)))))))

(test copy-of-a-store-is-flushed-when-asked
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (close-graph g :snapshot-p nil)
    (with-temp-directory (parent)
      ;; By their truenames, as the copy knows them: macOS's temporary
      ;; folder is reached through a link (run 110).
      (let* ((copy (merge-pathnames "copy/" (truename parent)))
             (native (graph-db::%native-path copy))
             (events '()))
        (with-flushes-recorded (events)
          (graph-db::%copy-directory-tree root copy :flush t))
        (flet ((flushed-p (kind name)
                 (member (list kind (concatenate 'string native name))
                         events :test #'equal)))
          (is-true (flushed-p :file "heap.dat"))
          (is-true (flushed-p :file "vertex/table.dat"))
          (is-true (flushed-p :directory "vertex/"))
          (is-true (flushed-p :directory ""))
          ;; The log too, and the directory that lists the copy.
          (is-true (find-if (lambda (event)
                              (and (eq :file (first event))
                                   (search "copy/tx/log-" (second event))))
                            events))
          (is-true (flushed-p :directory "tx/"))
          (is-true (member (list :directory
                                 (graph-db::%native-path
                                  (truename parent)))
                           events :test #'equal)))))))

(defun %ck-copies-made (thunk)
  "Run THUNK.  => the arguments of each %COPY-DIRECTORY-TREE it made."
  (let ((calls '()))
    (%sfl-call-noting 'graph-db::%copy-directory-tree
                      (lambda (&rest arguments) (push arguments calls))
                      thunk)
    (reverse calls)))

(test shadow-copy-leaves-checkpoints-out-and-is-flushed
  (with-clocked-store (g clock sys)
    clock sys
    (with-transaction ((graph-db::transaction-manager g))
      (graph-db:make-vertex :generic nil :graph g))
    (is (integerp (graph-db:checkpoint-graph g)))
    (let ((shadow nil) (g2 nil))
      (unwind-protect
           (let ((calls (%ck-copies-made
                         (lambda ()
                           (multiple-value-setq (shadow g2)
                             (graph-db:shadow-store g))))))
             (is (= 1 (length calls)))
             (is (equal '("checkpoints") (getf (cddr (first calls))
                                               :except)))
             (is-true (getf (cddr (first calls)) :flush))
             (is-true (probe-file (merge-pathnames "heap.dat" shadow)))
             (is-false (probe-file
                        (merge-pathnames "checkpoints/" shadow)))
             ;; The store it was copied from keeps its own.
             (is (= 1 (length (%ck-names (graph-db::location g2))))))
        (when g2
          (let ((graph-db:*graph* g2))
            (ignore-errors (close-graph g2 :snapshot-p nil))))
        (when shadow
          (ignore-errors (graph-db::discard-shadow shadow)))))))

(test migration-backup-leaves-checkpoints-out-and-is-flushed
  (with-temp-directory (dir)
    (with-temp-directory (bak)
      (graph-db-test-scratch:delete-scratch-tree bak)
      (let ((graph-db:*store-migrations* (make-hash-table :test 'equal)))
        (let ((g (make-graph :sm-mig-g (namestring dir))))
          (%sm-add-item g "a")
          (is (integerp (graph-db:checkpoint-graph g)))
          (close-graph g))
        (%sm-define-item-step "ck-mig")
        (let* ((g nil)
               (calls (%ck-copies-made
                       (lambda ()
                         (setf g (open-graph
                                  :sm-mig-g (namestring dir)
                                  :if-migration-pending :migrate
                                  :migration-backup (namestring bak)))))))
          (unwind-protect
               (progn
                 (is (= 1 (length calls)))
                 (is (equal '("checkpoints")
                            (getf (cddr (first calls)) :except)))
                 (is-true (getf (cddr (first calls)) :flush))
                 (is-true (probe-file (merge-pathnames "schema.dat" bak)))
                 (is-false (probe-file
                            (merge-pathnames "checkpoints/" bak)))
                 (is (= 1 (length (%ck-names (namestring dir))))))
            (when g (close-graph g))))))))

;;; A memory graph's other files (the plan's task 9): its image is
;;; written whole, and the files beside it are copied at each
;;; checkpoint, with the gate closed.

(test memory-checkpoint-copies-its-other-files
  (with-ck-memory-graph (g root)
    (%ck-mem-doc "a")
    (%ck-mem-doc "b")
    (let ((id (graph-db:checkpoint-graph g)))
      (is (integerp id))
      (is (= id (graph-db::image-position g)))
      (is (eql id (graph-db:graph-checkpoint-id g)))
      (is (equal (list (%ck-name id)) (%ck-names root)))
      (let* ((there (%ck-root root id))
             (names (graph-db::%posix-directory-names there)))
        (is-true (member "schema.dat" names :test #'string=))
        (is-true (find-if (lambda (name) (search "vseg" name)) names)
                 "no vector segment in ~S" names)
        (is-false (member "graph.img" names :test #'string=))
        (is (= id (%ck-mark-of there)))
        (is (equal (%ck-side-print root) (%ck-side-print there))))))
  ;; A memory device: its peer files.
  (with-temp-directory (dir)
    (let ((g (%ml-make-peer (namestring dir) :device)))
      (unwind-protect
           (let ((*graph* g))
             (%pk-commit "u0")
             (graph-db::persist-peer-pull-cursor 7 g)
             (let* ((id (graph-db:checkpoint-graph g))
                    (there (%ck-root (namestring dir) id))
                    (names (graph-db::%posix-directory-names there)))
               (dolist (name '("pull-cursor.dat" "lamport.dat"))
                 (is-true (member name names :test #'string=)
                          "~A is not in ~S" name names))
               (is (equal (%ck-side-print (namestring dir))
                          (%ck-side-print there)))))
        (ignore-errors (close-graph g :snapshot-p nil))))))

(test memory-checkpoint-keeps-one
  (with-ck-memory-graph (g root)
    (%ck-mem-doc "a")
    (let ((first (graph-db:checkpoint-graph g)))
      ;; Again with nothing written: the same position, in its place.
      (is (eql first (graph-db:checkpoint-graph g)))
      (is (equal (list (%ck-name first)) (%ck-names root)))
      (%ck-mem-doc "b")
      (let ((second (graph-db:checkpoint-graph g)))
        (is (< first second))
        (is (equal (list (%ck-name second)) (%ck-names root)))))))

(test memory-close-takes-one
  (with-ck-memory-graph (g root)
    ;; The make took one, of a store that holds nothing.
    (is (equal (list (%ck-name 0)) (%ck-names root)))
    (%ck-mem-doc "a")
    (close-graph g)
    (let ((names (%ck-names root)))
      (is (= 1 (length names)))
      (is-false (equal (list (%ck-name 0)) names))
      (let ((o (graph-db::open-memory-graph :ck-mem-graph root)))
        (is (equal names
                   (list (%ck-name (graph-db:graph-checkpoint-id o)))))
        (is (= (graph-db::image-position o)
               (graph-db:graph-checkpoint-id o)))
        ;; A close that writes no image takes none.
        (let ((*graph* o)) (%ck-mem-doc "b"))
        (close-graph o :snapshot-p nil)
        (is (equal names (%ck-names root)))))))

(test checkpoint-graph-of-a-memory-graph-from-inside-a-write
  (with-ck-memory-graph (g root)
    (%ck-mem-doc "a")
    (graph-db::with-transaction-manager-lock
        ((graph-db::transaction-manager g))
      (signals graph-db:checkpoint-inside-write-error
        (graph-db:checkpoint-graph g)))
    (graph-db::with-store-gate (g)
      (signals graph-db:checkpoint-inside-write-error
        (graph-db::checkpoint-memory-graph g)))
    ;; The make's stands.
    (is (equal (list (%ck-name 0)) (%ck-names root)))
    (is-false (graph-db::store-gate-closed-p (graph-db::graph-gate g)))
    ;; Writers are held while it copies, and go on after.
    (is (integerp (graph-db:checkpoint-graph g)))
    (%ck-mem-doc "b")
    (is (= 2 (length (map-vertices #'identity g :collect-p t))))))

(test memory-close-of-a-hub-in-session
  ;; A device's session writes the hub's files under no manager lock:
  ;; the close's checkpoint holds it at the gate, and is whole.
  (with-temp-directory (dir)
    (let* ((g (%ml-make-peer (namestring dir) :hub))
           (stop nil) (written 0)
           (session
             (let ((*graph* g))
               (%sg-thread
                (lambda ()
                  (loop for i from 1
                        until stop
                        do (ignore-errors
                            (graph-db::record-peer-rejection
                             g (graph-db::make-peer-rejection
                                :op-id (id16 (1+ (mod i 200)))
                                :origin (id16 1) :lamport i
                                :device-seq i :condition "C"
                                :message "M"))
                            (graph-db::peer-observe-lamport
                             g (+ i (graph-db::lamport-counter g)))
                            (incf written))))))))
      (unwind-protect
           (progn
             (is-true (%sg-eventually (lambda () (< 20 written))))
             (let ((closer (%sg-thread (lambda () (close-graph g)))))
               (is-true (%sg-ended-p closer 30)))
             (setf stop t)
             (is-true (%sg-ended-p session))
             (let* ((root (namestring dir))
                    (names (%ck-names root)))
               (is (= 1 (length names)))
               (let ((there (merge-pathnames
                             (format nil "checkpoints/~A/" (first names))
                             dir)))
                 ;; Each whole: the list reads, the counter is 8 octets.
                 ;; The list is the store's own: no checkpoint holds
                 ;; it (GH #10120, decision 4).
                 (is-false (probe-file (merge-pathnames "rejections.dat"
                                                        there)))
                 (is (listp (with-open-file
                                (in (merge-pathnames "rejections.dat"
                                                     dir))
                              (with-standard-io-syntax
                                (let ((*package*
                                        (find-package :graph-db))
                                      (*read-eval* nil))
                                  (read in))))))
                 (is (= 8 (length (%sg-octets
                                   (merge-pathnames "lamport.dat"
                                                    there))))))))
        (setf stop t)
        (ignore-errors (close-graph g :snapshot-p nil))))))

(test compact-device-leaves-no-checkpoint
  ;; On disk the store is made again; in memory its files stay.
  (with-pv-device (g dir)
    (pv-ship g (gen-id) (pv-data "kept" 0.5 0.5))
    (is (integerp (graph-db:checkpoint-graph g)))
    (is (= 1 (length (%ck-names dir))))
    (graph-db::compact-device g)
    (is (null (%ck-names dir)))
    (setf g (pv-open #'open-graph dir))
    (is (null (graph-db:graph-checkpoint-id g))))
  (with-temp-directory (dir)
    (let ((g (%ml-make-peer (namestring dir) :device)))
      (unwind-protect
           (progn
             (is (integerp (graph-db:checkpoint-graph g)))
             (is (= 1 (length (%ck-names (namestring dir)))))
             (graph-db::compact-device g)
             (is (null (%ck-names (namestring dir))))
             (is-false (probe-file
                        (merge-pathnames "checkpoints/" dir))))
        (ignore-errors (close-graph g :snapshot-p nil))))))

(test memory-checkpoint-that-fails-leaves-no-half-copy
  (with-ck-memory-graph (g root)
    (%ck-mem-doc "a")
    (let ((made (%ck-names root)))
      (%sfl-call-noting
       'graph-db::flush-store-files
       (lambda (location &rest keys)
         (declare (ignore keys))
         (when (search ".tmp" (graph-db::%native-path location))
           (error "a flush made to fail")))
       (lambda ()
         (signals error (graph-db::checkpoint-memory-graph g))))
      (is (equal made (%ck-names root)))
      (is-false (graph-db::store-gate-closed-p (graph-db::graph-gate g)))
      ;; A directory left by one that was cut is cleared by the next.
      (%ck-make-directory
       root (concatenate 'string
                         (%ck-name
                          (graph-db::load-highest-transaction-id g))
                         ".tmp")
       "junk")
      (let ((id (graph-db:checkpoint-graph g)))
        (is (equal (list (%ck-name id)) (%ck-names root)))
        (is-false (member "junk" (graph-db::%posix-directory-names
                                  (%ck-root root id))
                          :test #'string=))))))

;;; Checkpoints under every kind of write (the plan's task 10).  The
;;; tripwire is on: a writer that the gate missed signals in its own
;;; thread, or at the checkpoint, and either ends the test.  Each
;;; checkpoint is copied aside as it is taken; once the threads have
;;; ended and the store is closed, each copy is opened and must hold
;;; what the commits at or below its id wrote, and no more.

(defparameter *cks-seconds* 20
  "How long the writers of CHECKPOINTS-UNDER-EVERY-WRITER run.")

(def-vertex cks-thing ()
  ((label :type string)
   (n :type integer))
  :ck-stress-graph)

(def-vertex cks-rich ()
  ((tag :type string :index t)
   (key :type string :unique t)
   (kind :type string)
   (spot :type graph-db:geometry)
   (embedding :vector-index t))
  :ck-stress-graph)

(defmethod node-geometry ((node cks-rich))
  (slot-value node 'spot))

(def-view cks-rich-by-tag :lessp (cks-rich :ck-stress-graph)
  (:map (lambda (rich) (yield (slot-value rich 'tag) nil))))

(def-count-index cks-rich (kind) :ck-stress-graph :name cks-rich-kinds)

(defvar *cks-last* nil
  "In a writer's thread, a cons whose car the commit hook sets to the
id of the thread's last commit.")

(defun %cks-note-commit (tx)
  (when *cks-last*
    (setf (car *cks-last*) (graph-db::transaction-id tx))))

(defstruct (%cks-run (:conc-name %cks-))
  graph
  (stop nil)
  (lock (bt:make-lock "cks"))
  (errors '())
  ;; (ID LABEL . N-OR-NIL), of every commit to a CKS-THING.
  (entries '())
  ;; (ID . DIRECTORY), of each checkpoint kept.
  (kept '()))

(defun %cks-spawn (run name function)
  "A thread of RUN that calls FUNCTION until the run stops; what it
signals is kept, and stops the run."
  (let ((*graph* (%cks-graph run)))
    (%sg-thread
     (lambda ()
       (let ((*cks-last* (list nil)))
         (handler-case (loop until (%cks-stop run) do (funcall function))
           (error (c)
             (bt:with-lock-held ((%cks-lock run))
               (push (format nil "~A: ~A: ~A" name (type-of c) c)
                     (%cks-errors run)))
             (setf (%cks-stop run) t))))))))

(defun %cks-thing-writer (run k)
  "Create, update and delete the CKS-THINGs of writer K, and note each
commit with its id."
  (let ((mine (make-hash-table :test 'equal)) (state (make-random-state t)))
    (lambda ()
      (let* ((label (format nil "t~D-~2,'0D" k (random 40 state)))
             (id (gethash label mine))
             (value nil))
        (setf (car *cks-last*) nil)
        (cond ((null id)
               (setf value (random 1000 state))
               (setf (gethash label mine)
                     (id (with-transaction ()
                           (make-cks-thing :label label :n value)))))
              ((zerop (random 4 state))
               (with-transaction ()
                 (graph-db:mark-deleted (lookup-vertex id)))
               (remhash label mine))
              (t
               (setf value (random 1000 state))
               (with-transaction ()
                 (let ((thing (copy (lookup-vertex id))))
                   (setf (slot-value thing 'n) value)
                   (save thing)))))
        (let ((commit (car *cks-last*)))
          (unless commit
            (error "a commit of ~A called no hook" label))
          (bt:with-lock-held ((%cks-lock run))
            (push (list* commit label value) (%cks-entries run))))))))

(defun %cks-rich-writer (k)
  "Commits to a type with an index, a unique slot, a count, a view, a
spatial slot and a vector slot."
  (let ((i 0) (ids '()) (state (make-random-state t)))
    (lambda ()
      (incf i)
      (cond ((and ids (zerop (random 3 state)))
             (with-transaction ()
               (graph-db:mark-deleted (lookup-vertex (pop ids)))))
            ((and ids (zerop (random 2 state)))
             (with-transaction ()
               (let ((rich (copy (lookup-vertex (first ids)))))
                 (setf (slot-value rich 'tag)
                       (format nil "g~D" (random 7 state))
                       (slot-value rich 'kind)
                       (format nil "k~D" (random 3 state)))
                 (save rich))))
            (t
             (push (id (with-transaction ()
                         (make-cks-rich
                          :tag (format nil "g~D" (random 7 state))
                          :key (format nil "key-~D-~D" k i)
                          :kind (format nil "k~D" (random 3 state))
                          :spot (graph-db:make-point
                                 (float (random 90 state) 1d0) 50d0)
                          :embedding (%sg-embedding
                                      (float (random 9 state))))))
                   ids))))))

(defun %cks-checkpointer (run keep-directory &key (most 20) before)
  "Take checkpoints of RUN's store, and copy each aside under
KEEP-DIRECTORY, MOST of them at most.  BEFORE is called before each,
and its value is kept with the copy."
  (let ((taken 0))
    (lambda ()
      (let* ((g (%cks-graph run))
             (noted (and before (funcall before)))
             (id (graph-db:checkpoint-graph g)))
        (when (and (< taken most)
                   (not (assoc id (%cks-kept run))))
          (let ((copy (merge-pathnames (format nil "~D/" (incf taken))
                                       keep-directory)))
            (graph-db::%copy-directory-tree
             (%ck-root (graph-db::location g) id) copy)
            (bt:with-lock-held ((%cks-lock run))
              (push (list id (namestring copy) noted)
                    (%cks-kept run)))))
        (sleep 0.2)))))

(defun %cks-expected (entries id)
  "((LABEL . N) ...), sorted: what the commits of ENTRIES at or below ID
leave."
  (let ((last (make-hash-table :test 'equal)))
    ;; Ids rise with the commits of one label: its writer is one thread.
    (dolist (entry (sort (copy-list entries) #'< :key #'first))
      (when (<= (first entry) id)
        (setf (gethash (second entry) last) (cddr entry))))
    (sort (loop for label being the hash-keys of last
                  using (hash-value n)
                when n collect (cons label n))
          #'string< :key #'car)))

(defun %cks-things (g)
  (sort (map-vertices (lambda (v)
                        (cons (slot-value v 'label) (slot-value v 'n)))
                      g :collect-p t :vertex-type 'cks-thing)
        #'string< :key #'car))

(defun %cks-check-rich (g)
  "What the indexes of CKS-RICH say agrees with a scan."
  (let ((rich (map-vertices #'identity g :collect-p t
                                         :vertex-type 'cks-rich)))
    (let ((keys (mapcar (lambda (r) (slot-value r 'key)) rich)))
      (is (= (length keys)
             (length (remove-duplicates keys :test #'string=)))))
    (dolist (kind '("k0" "k1" "k2"))
      (is (eql (count kind rich :test #'string=
                                :key (lambda (r) (slot-value r 'kind)))
               (or (graph-db:count-index-lookup g 'cks-rich '(kind) kind)
                   0))
          "the count of ~A differs from a scan" kind))
    (is (= (length rich)
           (length (graph-db:map-view #'list 'cks-rich 'cks-rich-by-tag
                                      :graph g :collect-p t)))
        "the view differs from a scan")))

(defun %cks-open (root)
  "Open ROOT as a store of the stress test's name that was killed."
  (unless (probe-file (graph-db::%marker-path root))
    (graph-db::%write-marker root))
  (open-graph :ck-stress-graph root :buffer-pool-size 1000
              :durability :relaxed :if-not-closed :recover))

(test checkpoints-under-every-writer
  (with-temp-directory (dir)
    (with-temp-directory (keep)
      (let* ((root (namestring dir))
             ;; Made, closed and opened: the open installs the view
             ;; (GH #10126).
             (g (progn
                  (close-graph (make-graph :ck-stress-graph root
                                           :buffer-pool-size 1000)
                               :snapshot-p nil)
                  (open-graph :ck-stress-graph root
                              :buffer-pool-size 1000
                              :durability :relaxed)))
             (run (make-%cks-run :graph g))
             (hooks graph-db::*after-commit-hooks*)
             (late 0))
        (unwind-protect
             (progn
               (setf graph-db::*after-commit-hooks*
                     (cons #'%cks-note-commit hooks))
               (is (eq t graph-db::*gate-tripwire*))
               (let ((threads
                       (list
                        (%cks-spawn run "things 0"
                                    (%cks-thing-writer run 0))
                        (%cks-spawn run "things 1"
                                    (%cks-thing-writer run 1))
                        (%cks-spawn run "rich 0" (%cks-rich-writer 0))
                        (%cks-spawn run "rich 1" (%cks-rich-writer 1))
                        (%cks-spawn
                         run "index"
                         (lambda ()
                           (graph-db:ensure-index 'cks-thing 'n
                                                  :ck-stress-graph)
                           (sleep 0.05)
                           (graph-db:undef-index cks-thing
                                                 :ck-stress-graph
                                                 :slots (n))
                           (sleep 0.05)))
                        (%cks-spawn
                         run "view"
                         (lambda ()
                           (graph-db::regenerate-view g 'cks-rich
                                                      'cks-rich-by-tag)
                           (sleep 0.05)))
                        (%cks-spawn
                         run "schema"
                         (lambda ()
                           (eval `(def-vertex
                                      ,(intern (format nil "CKS-LATE-~D"
                                                       (incf late))
                                               :graph-db/test)
                                      ()
                                    ((note :type string))
                                    :ck-stress-graph))
                           (sleep 0.3)))
                        (%cks-spawn
                         run "reader"
                         (lambda ()
                           (with-transaction ()
                             (map-vertices #'identity g
                                           :vertex-type 'cks-thing))))
                        (%cks-spawn
                         run "scan"
                         (lambda () (%cks-things g)))
                        (%cks-spawn run "checkpoints"
                                    (%cks-checkpointer run keep)))))
                 (loop repeat (* 10 *cks-seconds*)
                       until (%cks-stop run)
                       do (sleep 0.1))
                 (setf (%cks-stop run) t)
                 (is-true (every (lambda (thread)
                                   (%sg-ended-p thread 60))
                                 threads)))
               (is (null (%cks-errors run)) "~{~A~%~}" (%cks-errors run))
               ;; The store at rest: the heap's collection and the
               ;; compaction, which are for one, under checkpoints.
               (setf (%cks-stop run) nil)
               (let ((threads
                       (list
                        (%cks-spawn run "collect"
                                    (lambda ()
                                      (graph-db::gc-heap g)
                                      (graph-db::compact-vertices g)
                                      (sleep 0.05)))
                        (%cks-spawn run "checkpoints at rest"
                                    (%cks-checkpointer run keep
                                                       :most 0)))))
                 (sleep 3)
                 (setf (%cks-stop run) t)
                 (is-true (every (lambda (thread)
                                   (%sg-ended-p thread 60))
                                 threads)))
               (is (null (%cks-errors run)) "~{~A~%~}" (%cks-errors run))
               (is (< 20 (length (%cks-entries run))))
               (is (< 2 (length (%cks-kept run))))
               ;; As it stands, then each checkpoint that was kept.
               (let ((last (graph-db::load-highest-transaction-id g)))
                 (is (equal (%cks-expected (%cks-entries run) last)
                            (%cks-things g)))
                 (%cks-check-rich g))
               (close-graph g :snapshot-p nil)
               (loop for (id copy) in (%cks-kept run)
                     do (let ((c (%cks-open copy)))
                          (unwind-protect
                               (progn
                                 (is (equal (%cks-expected
                                             (%cks-entries run) id)
                                            (%cks-things c))
                                     "the checkpoint ~D differs from ~
what the commits up to it wrote" id)
                                 (%cks-check-rich c))
                            (close-graph c :snapshot-p nil)))))
          (setf (%cks-stop run) t
                graph-db::*after-commit-hooks* hooks)
          (let ((left (graph-db:lookup-graph :ck-stress-graph)))
            (when left
              (ignore-errors (close-graph left :snapshot-p nil))))
          (collect-garbage))))))

(test checkpoints-under-a-hubs-session
  ;; Commits, and a device's session as it writes the hub's files
  ;; outside any commit.
  (with-temp-directory (dir)
    (with-temp-directory (keep)
      (let* ((root (namestring dir))
             (g (%pf-make root :hub))
             (run (make-%cks-run :graph g))
             (codes '()) (i 0) (j 0))
        (unwind-protect
             (let ((threads
                     (list
                      (%cks-spawn
                       run "commits"
                       (lambda ()
                         (let ((code (format nil "h~D" (incf i))))
                           (%pk-commit code)
                           (bt:with-lock-held ((%cks-lock run))
                             (push code codes)))))
                      (%cks-spawn
                       run "session"
                       (lambda ()
                         (incf j)
                         (graph-db::record-peer-rejection
                          g (graph-db::make-peer-rejection
                             :op-id (id16 (1+ (mod j 200)))
                             :origin (id16 1) :lamport j
                             :device-seq j :condition "C"
                             :message "M"))
                         (graph-db::peer-observe-lamport
                          g (1+ (graph-db::lamport-counter g)))
                         (when (zerop (mod j 50))
                           (graph-db::clear-peer-rejections g))))
                      (%cks-spawn
                       run "checkpoints"
                       (%cks-checkpointer
                        run keep :most 6
                        :before (lambda ()
                                  (bt:with-lock-held ((%cks-lock run))
                                    (copy-list codes))))))))
               (loop repeat 60 until (%cks-stop run) do (sleep 0.1))
               (setf (%cks-stop run) t)
               (is-true (every (lambda (thread) (%sg-ended-p thread 60))
                               threads))
               (is (null (%cks-errors run)) "~{~A~%~}" (%cks-errors run))
               (is (< 1 (length (%cks-kept run))))
               (close-graph g :snapshot-p nil)
               ;; Each holds at least what was committed before it
               ;; began, and its peer files read.
               (loop for (id copy before) in (%cks-kept run)
                     do (unless (probe-file
                                 (graph-db::%marker-path copy))
                          (graph-db::%write-marker copy))
                        (let ((c (%pf-open copy :hub)))
                          (unwind-protect
                               (let ((held (%pk-codes c)))
                                 (is (null (set-difference
                                            before held
                                            :test #'string=))
                                     "the checkpoint ~D lacks a commit"
                                     id)
                                 (is (listp (graph-db::get-peer-rejections
                                             c))))
                            (close-graph c :snapshot-p nil)))))
          (setf (%cks-stop run) t)
          (ignore-errors (close-graph g :snapshot-p nil))
          (collect-garbage))))))

(test checkpoints-under-a-devices-pull
  ;; What a hub ships and streams, the cursor, and the device's own
  ;; commits.
  (with-pv-device (g dir)
    (with-temp-directory (keep)
      (let ((run (make-%cks-run :graph g))
            (shipped '()) (cursor 0))
        (let ((threads
                (list
                 (%cks-spawn
                  run "pull"
                  (lambda ()
                    (let ((id (gen-id)))
                      (pv-ship g id (pv-data "s" 0.5 0.5))
                      (pv-edit g id (pv-data "s" 0.5 0.5)
                               (pv-data "t" 0.4 0.6))
                      (graph-db::persist-peer-pull-cursor (incf cursor)
                                                          g)
                      (bt:with-lock-held ((%cks-lock run))
                        (push id shipped)))))
                 (%cks-spawn
                  run "commits"
                  (lambda ()
                    (with-transaction ()
                      (make-pv-doc :title "mine"
                                   :embedding (pv-vec 1 0)))))
                 (%cks-spawn
                  run "checkpoints"
                  (%cks-checkpointer
                   run keep :most 6
                   :before (lambda ()
                             (bt:with-lock-held ((%cks-lock run))
                               (copy-list shipped))))))))
          (loop repeat 60 until (%cks-stop run) do (sleep 0.1))
          (setf (%cks-stop run) t)
          (is-true (every (lambda (thread) (%sg-ended-p thread 60))
                          threads)))
        (is (null (%cks-errors run)) "~{~A~%~}" (%cks-errors run))
        (is (< 1 (length (%cks-kept run))))
        (close-graph g :snapshot-p nil)
        (loop for (id copy before) in (%cks-kept run)
              do (unless (probe-file (graph-db::%marker-path copy))
                   (graph-db::%write-marker copy))
                 (let ((c (pv-open (lambda (&rest arguments)
                                     (apply #'open-graph
                                            (append arguments
                                                    '(:if-not-closed
                                                      :recover))))
                                   copy)))
                   (unwind-protect
                        (dolist (node-id before)
                          (is-true (lookup-vertex node-id :graph c)
                                   "the checkpoint ~D lacks a node that ~
was shipped before it" id))
                     (close-graph c :snapshot-p nil))))
        ;; For the fixture's close.
        (setf g (pv-open #'open-graph dir))))))

;;; A checkpoint clones the store's files where the system can (GH
;;; #10128): macOS says a mapped file has no holes, so its copy read
;;; every reservation whole.

(test mapped-files-are-known-while-they-are-mapped
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((mapped (graph-db::%mapped-files-under root)))
      (is (< 5 (length mapped)))
      (is (= (length mapped) (graph-db::sync-mapped-files-under root))))
    (close-graph g :snapshot-p nil)
    (is (null (graph-db::%mapped-files-under root)))))

(defun %ck-checkpoint-with-clone (g clone)
  "Take a checkpoint of G on a system that says it can clone, with
CLONE, a function of a source and a destination, in its clone's place.
=> the checkpoint's id, and what happened, oldest first: :SYNC for the
flush of the mappings, and the name of each file handed to CLONE."
  (let ((can (fdefinition 'graph-db::%posix-clones-files-p))
        (real (fdefinition 'graph-db::%posix-clonefile))
        (sync (fdefinition 'graph-db::sync-mapped-files-under))
        (events '()))
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::%posix-clones-files-p)
                 (constantly t)
                 (fdefinition 'graph-db::%posix-clonefile)
                 (lambda (source destination)
                   (push (file-namestring source) events)
                   (funcall clone source destination))
                 (fdefinition 'graph-db::sync-mapped-files-under)
                 (lambda (location)
                   (push :sync events)
                   (funcall sync location)))
           ;; Without the tests' tripwire, which flushes and clones
           ;; for its fingerprints: the checkpoint's own calls.
           (values (let ((graph-db::*gate-tripwire* nil))
                     (graph-db:checkpoint-graph g))
                   (reverse events)))
      (setf (fdefinition 'graph-db::%posix-clones-files-p) can
            (fdefinition 'graph-db::%posix-clonefile) real
            (fdefinition 'graph-db::sync-mapped-files-under) sync))))

(defun %ck-check-cloned-checkpoint (clone)
  "A checkpoint taken through CLONE holds the store, and its mappings
were flushed before the first file was handed over."
  (with-ck-graph (g root)
    (dotimes (i 50)
      (%ck-commit (format nil "a~2,'0D" i) i))
    (let ((held (%ck-things g)))
      (multiple-value-bind (id events) (%ck-checkpoint-with-clone g clone)
        (is (eq :sync (first events)))
        (is (= 1 (count :sync events)))
        (is (< 5 (length (rest events))))
        (is-true (member "heap.dat" events :test #'equal))
        ;; The mark is written, never copied.
        (is-false (member "transaction-id.dat" events :test #'equal))
        (%ck-commit "later" 1)
        (with-ck-copy (copy root id)
          (close-graph g :snapshot-p nil)
          (let ((c (%ck-open copy)))
            (is (equal held (%ck-things c)))
            (is (= id (graph-db::load-highest-transaction-id c)))))))))

(test a-checkpoint-clones-where-the-system-can
  (%ck-check-cloned-checkpoint
   (lambda (source destination)
     (graph-db::%copy-file-sparse source destination)
     t)))

(test a-checkpoint-copies-what-a-volume-will-not-clone
  (%ck-check-cloned-checkpoint
   (lambda (source destination)
     (declare (ignore source destination))
     nil)))

(test the-system-s-clone-is-a-whole-copy-or-says-no
  (with-temp-directory (dir)
    (let ((a (merge-pathnames "a.dat" dir))
          (b (merge-pathnames "b.dat" dir))
          (octets (make-array 5000 :element-type '(unsigned-byte 8)
                                   :initial-element 7)))
      (with-open-file (out a :direction :output
                             :element-type '(unsigned-byte 8))
        (write-sequence octets out))
      (let ((cloned (graph-db::%posix-clonefile a b)))
        (cond ((graph-db::%posix-clones-files-p)
               ;; A temporary folder there is on a volume with clones.
               (is-true cloned)
               (is (equalp octets (alexandria:read-file-into-byte-vector
                                   b))))
              (t
               (is (null cloned))
               (is (null (probe-file b)))))))))

(test a-checkpoint-clones-only-where-the-system-has-clones
  "With nothing swapped: every file by a clone on macOS, none
elsewhere."
  (with-ck-graph (g root)
    (%ck-commit "a" 1)
    (let ((real (fdefinition 'graph-db::%posix-clonefile))
          (answers '()))
      (unwind-protect
           (progn
             (setf (fdefinition 'graph-db::%posix-clonefile)
                   (lambda (source destination)
                     (let ((answer (funcall real source destination)))
                       (push answer answers)
                       answer)))
             (graph-db:checkpoint-graph g))
        (setf (fdefinition 'graph-db::%posix-clonefile) real))
      (if (graph-db::%posix-clones-files-p)
          (progn (is (< 5 (length answers)))
                 (is-true (every #'identity answers)))
          (is (null answers))))))

(test a-fingerprint-through-a-clone-is-the-files-own
  "The tests' tripwire reads clones where the system has them: a mapped
file shows no holes there (GH #10128)."
  (with-ck-graph (g root)
    (dotimes (i 20)
      (%ck-commit (format nil "a~2,'0D" i) i))
    (let ((direct (graph-db::%held-fingerprint root))
          (can (fdefinition 'graph-db::%posix-clones-files-p))
          (real (fdefinition 'graph-db::%posix-clonefile))
          (clones 0))
      (flet ((path (name)
               (if (pathnamep name)
                   name
                   (uiop:parse-native-namestring name))))
        (unwind-protect
             (progn
               (setf (fdefinition 'graph-db::%posix-clones-files-p)
                     (constantly t)
                     (fdefinition 'graph-db::%posix-clonefile)
                     (lambda (source destination)
                       (incf clones)
                       (graph-db::%copy-file-sparse (path source)
                                                    (path destination))
                       t))
               (is (equal direct (graph-db::%held-fingerprint root))))
          (setf (fdefinition 'graph-db::%posix-clones-files-p) can
                (fdefinition 'graph-db::%posix-clonefile) real)))
      (is (< 5 clones))
      ;; Each clone is deleted.
      (is (null (remove-if-not (lambda (file) (search ".print.tmp" file))
                               (graph-db::%held-files root)))))))
