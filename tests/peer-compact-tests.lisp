;;;; A device's store, compacted after a purge (GH #570).
;;;;
;;;; A purge takes a node out of every lookup, and its id and values stayed
;;;; in the device's files: the freed blocks of the heap, unlinked index
;;;; nodes, the snapshot backups, the log of the device's own ops, a memory
;;;; device's journal and image.  COMPACT-DEVICE rewrites the store with only
;;;; its live nodes.  What the file system and the disk keep is outside the
;;;; engine.  The device helpers are peer-vector-tests.lisp's.

(in-package #:graph-db/test)

(def-suite peer-compact-suite
  :description "Compacting a device's store."
  :in graph-db-suite)

(in-suite peer-compact-suite)

(defparameter *pcd-marker* "pcd-purged-marker-570"
  "A value no other node has, to look for in the store's files.")

(defun pcd-octets (string)
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defun %pcd-search (octets buffer end)
  "True when OCTETS occur in BUFFER below END.  CL:SEARCH took minutes over
an index's large, mostly empty file."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets buffer)
           (fixnum end)
           (optimize speed))
  (let ((n (length octets))
        (first (aref octets 0)))
    (loop for i fixnum from 0 to (- end n)
          thereis (and (= (aref buffer i) first)
                       (loop for j fixnum from 1 below n
                             always (= (aref buffer (+ i j))
                                       (aref octets j)))))))

(defun pcd-data-extents (path length)
  "The (START . END) byte ranges of the file at PATH, LENGTH bytes long, that
can hold data.  The stores' files are sparse, about a gigabyte each, and
reading their holes took a minute a scan: on Linux SEEK_DATA and SEEK_HOLE
skip them, and on Windows the engine's own list of ranges; elsewhere the
whole file is one range."
  #-(or linux win32) (declare (ignore path))
  #-(or linux win32) (list (cons 0 length))
  #+win32
  (multiple-value-bind (extents size supported)
      (graph-db::%posix-data-extents path)
    (declare (ignore size))
    (if supported extents (list (cons 0 length))))
  #+linux
  (let ((fd (cffi:foreign-funcall "open" :string (namestring path)
                                         :int 0 :int)))
    (if (minusp fd)
        (list (cons 0 length))
        (unwind-protect
             (loop with extents = '()
                   with at = 0
                   for data = (cffi:foreign-funcall "lseek" :int fd
                                                    :int64 at :int 3
                                                    :int64)
                   while (and (<= 0 data) (< data length))
                   do (let ((hole (cffi:foreign-funcall "lseek" :int fd
                                                        :int64 data :int 4
                                                        :int64)))
                        (when (minusp hole)
                          (setf hole length))
                        (push (cons data hole) extents)
                        (setf at hole))
                   finally (return (nreverse extents)))
          (cffi:foreign-funcall "close" :int fd :int)))))

(defun pcd-file-traces (path patterns)
  "Those of PATTERNS that occur in the bytes of the file at PATH, read once."
  (let* ((patterns (mapcar (lambda (octets)
                             (coerce octets
                                     '(simple-array (unsigned-byte 8) (*))))
                           patterns))
         (n (reduce #'max patterns :key #'length))
         (buffer (make-array (+ 1048576 n) :element-type '(unsigned-byte 8)))
         (found '()))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (dolist (extent (pcd-data-extents path (file-length in)) found)
        (file-position in (car extent))
        (let ((carry 0)
              (left (- (cdr extent) (car extent))))
          (loop
            (let ((end (read-sequence buffer in
                                      :start carry
                                      :end (min (length buffer)
                                                (+ carry left)))))
              (decf left (- end carry))
              (dolist (octets patterns)
                (when (and (not (member octets found))
                           (%pcd-search octets buffer end))
                  (push octets found)))
              (when (or (= (length found) (length patterns))
                        (<= left 0)
                        (< end (length buffer)))
                (return))
              ;; Keep the last N-1 bytes: a match may span two reads.
              (setf carry (min (1- n) end))
              (replace buffer buffer :start2 (- end carry) :end2 end))))
        (when (= (length found) (length patterns))
          (return found))))))

(defun pcd-traces (dir &rest patterns)
  "For each of PATTERNS, the files under DIR whose bytes contain it."
  (let ((traces (make-list (length patterns))))
    (dolist (path (remove-if-not #'pathname-name
                                 (directory (merge-pathnames "**/*.*" dir)))
                  traces)
      (let ((found (pcd-file-traces path patterns)))
        (loop for octets in patterns
              for cell on traces
              when (find (coerce octets '(simple-array (unsigned-byte 8) (*)))
                         found :test #'equalp)
                do (push path (car cell)))))))

(defun pcd-ship-marked (graph count)
  "Ship COUNT nodes with the marker as their title.  => their ids"
  (loop repeat count
        collect (pv-ship graph (gen-id) (pv-data *pcd-marker* 0.5 0.5))))

(defun pcd-op-count (graph)
  (let ((n 0))
    (graph-db::map-unpushed-ops (lambda (&rest packets)
                                  (declare (ignore packets))
                                  (incf n))
                                graph)
    n))

(test a-compacted-device-keeps-nothing-of-a-purged-node
  "The purge leaves the marker in the store's files; the compaction takes it
out, with the first node's id, and keeps the rest."
  (with-pv-device (g dir)
    (let* ((purged (pcd-ship-marked g 20))
           (kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))))
      ;; An op from the hub, so the cursor and the stamps are not empty.
      (pv-edit g kept (pv-data "kept" 0.25 0.75) (pv-data "kept" 0.75 0.25))
      (graph-db::apply-peer-purge g purged)
      (let ((cursor (graph-db::load-peer-pull-cursor g)))
        (close-graph g :snapshot-p nil)
        (is-true (first (pcd-traces dir (pcd-octets *pcd-marker*)))
                 "the purge leaves the marker (the issue's finding)")
        (setf g (pv-open #'open-graph dir))
        (graph-db::compact-device g)
        (destructuring-bind (marker id)
            (pcd-traces dir (pcd-octets *pcd-marker*) (first purged))
          (is (null marker) "the marker is in ~S" marker)
          (is (null id) "the first id is in ~S" id))
        (setf g (pv-open #'open-graph dir))
        (let ((*graph* g))
          (is (null (lookup-vertex (first purged))))
          (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))
          (is (equalp (list kept) (pv-hits g (pv-vec 0.75 0.25))))
          (is (eql cursor (graph-db::load-peer-pull-cursor g))))))))

(test a-device-with-an-op-to-push-is-not-compacted
  "Its feed has the op the hub has yet to have: sync first."
  (with-pv-device (g dir)
    (with-transaction ()
      (make-pv-doc :title "mine"))
    (signals graph-db::device-not-compactable
      (graph-db::compact-device g))
    (is-true (graph-db::graph-open-p g) "it stays open, as it was")
    (is (= 1 (pcd-op-count g)))))

(test a-local-op-after-a-compaction-is-pushed
  "A fresh store's ids would start below the push-ack, and an op of the
device with such an id is never pushed."
  (with-pv-device (g dir)
    ;; Ids well past those a fresh store's replay takes.
    (dotimes (i 20)
      (with-transaction ()
        (make-pv-doc :title "mine")))
    ;; As if the hub has had them.
    (graph-db::persist-peer-push-ack
     (graph-db::load-highest-transaction-id g) g)
    (is (= 0 (pcd-op-count g)))
    (graph-db::compact-device g)
    (setf g (pv-open #'open-graph dir))
    (let ((*graph* g))
      (with-transaction ()
        (make-pv-doc :title "after"))
      (is (= 1 (pcd-op-count g))))))

(defun pcd-memory-device (opener dir)
  (funcall opener *pv-graph-name* dir
           :peer-role :device :origin-id (id16 3)
           :peer-host "localhost" :replication-port 0))

(test a-compacted-memory-device-keeps-nothing-of-a-purged-node
  "Its image had the marker, and its journal and its log had a node of its
own with it, pushed since."
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (pcd-memory-device #'graph-db::make-memory-graph dir)))
      (unwind-protect
           (let* ((*graph* g)
                  (purged (pcd-ship-marked g 5))
                  (kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75)))
                  (mine nil))
             (graph-db::checkpoint-memory-graph g)
             (with-transaction ()
               (setf mine (id (make-pv-doc :title *pcd-marker*))))
             (graph-db::persist-peer-push-ack
              (graph-db::load-highest-transaction-id g) g)
             (graph-db::apply-peer-purge g (cons mine purged))
             (is-true (first (pcd-traces dir (pcd-octets *pcd-marker*))))
             (graph-db::compact-device g)
             (destructuring-bind (marker id)
                 (pcd-traces dir (pcd-octets *pcd-marker*) (first purged))
               (is (null marker) "the marker is in ~S" marker)
               (is (null id) "the first id is in ~S" id))
             ;; Its commit log went with what it had pushed (GH #10079).
             (is (null (directory (merge-pathnames "tx/log-*.vgl" dir))))
             (is (null (directory (merge-pathnames "tx/*.log" dir))))
             (setf g (pcd-memory-device #'graph-db::open-memory-graph dir))
             (let ((*graph* g)
                   (pushed (graph-db::load-peer-push-ack g)))
               (is (null (lookup-vertex (first purged))))
               (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))
               ;; And an op made now is one to push.
               (with-transaction () (make-pv-doc :title "after"))
               (let ((ids '()))
                 (graph-db::map-peer-ops
                  (lambda (meta header writes)
                    (declare (ignore meta writes))
                    (push (graph-db::transaction-id (%sv-header header))
                          ids))
                  g :above pushed :upto :appended)
                 (is (= 1 (length ids)))
                 (is (< pushed (first ids))))))
        (ignore-errors (close-graph g :snapshot-p nil))))))

(defmacro pcd-with-replacement-rename-failing (&body body)
  "BODY with every rename of a replacement into its store's place failing."
  (let ((rename (gensym "RENAME")))
    `(let ((,rename (fdefinition 'graph-db::%posix-rename)))
       (setf (fdefinition 'graph-db::%posix-rename)
             (lambda (old new)
               (if (alexandria:ends-with-subseq ".replacement" old)
                   (error "the rename into the store's place failed")
                   (funcall ,rename old new))))
       (unwind-protect (progn ,@body)
         (setf (fdefinition 'graph-db::%posix-rename) ,rename)))))

(defun pcd-cut-short (graph)
  "COMPACT-DEVICE killed between its two renames.  => true when it was"
  (pcd-with-replacement-rename-failing
    (handler-case (progn (graph-db::compact-device graph) nil)
      (error () t))))

(test a-compaction-cut-short-between-its-renames-is-finished-at-the-open
  "Killed with the old store moved aside and the new one not yet in its
place, the device's location is empty: the next open puts the new one in."
  (with-pv-device (g dir)
    (let ((purged (pcd-ship-marked g 3))
          (kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))))
      (graph-db::apply-peer-purge g purged)
      (is-true (pcd-cut-short g))
      (is-false (uiop:directory-exists-p dir) "the location is empty")
      (setf g (pv-open #'open-graph dir))
      (let ((*graph* g))
        (is (null (lookup-vertex (first purged))))
        (is (equal "kept" (slot-value (lookup-vertex kept) 'title))))
      (is-false (first (pcd-traces dir (pcd-octets *pcd-marker*))))
      (dolist (suffix '(".replacement" ".replaced"))
        (is-false (uiop:directory-exists-p
                   (graph-db::%replacement-sibling dir suffix))))
      (is-false (probe-file (merge-pathnames "replacement.dat" dir))))))

(test a-directory-in-the-way-of-a-compaction-is-left-alone
  "A directory beside the store under a name a compaction uses, without its
marker, is someone else's: neither the compaction nor an open removes it."
  (with-pv-device (g dir)
    (let* ((other (graph-db::%replacement-sibling dir ".replacement"))
           (file (merge-pathnames "keep.txt" other)))
      (ensure-directories-exist file)
      (with-open-file (out file :direction :output)
        (write-line "not the store's" out))
      (unwind-protect
           (progn
             (signals graph-db::device-not-compactable
               (graph-db::compact-device g))
             (is-true (graph-db::graph-open-p g) "it stays open")
             (close-graph g :snapshot-p nil)
             (setf g (pv-open #'open-graph dir))
             (is-true (probe-file file)))
        (graph-db-test-scratch:delete-scratch-tree other)))))

(defun pcd-unique-device (opener dir)
  (funcall opener *pu-graph-name* dir
           :peer-role :device :origin-id *pu-dev-origin*
           :peer-host "localhost" :replication-port 0
           :buffer-pool-size 1000))

(test a-compacted-device-still-refuses-a-value-unique-by-origin
  "The replay keys :ORIGIN-scoped values without the nodes' origins; the
device's next open must key them with them.  Schema: peer-unique-tests."
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (pcd-unique-device #'make-graph dir)))
      (unwind-protect
           (progn
             (let ((*graph* g))
               (with-transaction ()
                 (make-pu-user :code "same"))
               (graph-db::persist-peer-push-ack
                (graph-db::load-highest-transaction-id g) g))
             (graph-db::compact-device g)
             (setf g (pcd-unique-device #'open-graph dir))
             (let ((*graph* g))
               (signals graph-db::unique-constraint-violation
                 (with-transaction ()
                   (make-pu-user :code "same")))))
        (ignore-errors (close-graph g :snapshot-p nil))))))

(test a-cut-short-replacement-is-never-finished-over-another-directory
  "Something made at the empty location after the crash is not the
replacement: the open signals, and both stores stay."
  (with-pv-device (g dir)
    (let ((kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))))
      (is-true (pcd-cut-short g))
      (ensure-directories-exist (uiop:ensure-directory-pathname dir))
      (signals graph-db:store-replacement-cut-short
        (pv-open #'open-graph dir))
      (dolist (suffix '(".replacement" ".replaced"))
        (is-true (uiop:directory-exists-p
                  (graph-db::%replacement-sibling dir suffix))))
      ;; As the error says: move it aside, and the open finishes it.
      (uiop:delete-empty-directory (uiop:ensure-directory-pathname dir))
      (setf g (pv-open #'open-graph dir))
      (let ((*graph* g))
        (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))))))

(test a-replacement-does-not-hide-another-stores-recovery
  "While one store's replacement is built, another store's cut-short
replacement is still finished at its open."
  (with-pv-device (g dir)
    (let ((kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))))
      (is-true (pcd-cut-short g))
      (with-temp-directory (other)
        (graph-db::%replace-store
         other
         (lambda (directory)
           (setf g (pv-open #'open-graph dir))
           (with-open-file (out (merge-pathnames "built" directory)
                                :direction :output)
             (write-line "built" out))))
        (is-true (probe-file (merge-pathnames "built" other))))
      (let ((*graph* g))
        (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))))))

(test what-a-kill-leaves-of-a-replacement-is-cleared
  "An empty directory, or one with only a marker being written, is what a
kill leaves around a marker; it does not stop the next compaction."
  (with-pv-device (g dir)
    (let* ((new (graph-db::%replacement-sibling dir ".replacement"))
           (old (graph-db::%replacement-sibling dir ".replaced"))
           (temp (merge-pathnames "replacement.tmp" old)))
      (ensure-directories-exist new)
      (ensure-directories-exist temp)
      (with-open-file (out temp :direction :output)
        (write-string "(\"x\" :com" out))
      (graph-db::compact-device g)
      (is-false (uiop:directory-exists-p new))
      (is-false (uiop:directory-exists-p old))
      (setf g (pv-open #'open-graph dir)))))

(defun pcd-link (target link)
  #+win32 (assert (%make-directory-link target link))
  #-win32
  (assert (zerop (cffi:foreign-funcall "symlink" :string target
                                                 :string link :int))))

(test a-device-reached-through-a-link-is-compacted-where-it-points
  "The directory the link names is the one replaced, and the link still
reaches it; nothing is deleted through the link."
  (with-temp-directory (temp)
    (let* ((real (namestring temp))
           (target (string-right-trim "/" real))
           (alias (concatenate 'string target "-alias"))
           (g (pv-open #'make-graph real)))
      (unwind-protect
           (let* ((*graph* g)
                  (purged (pcd-ship-marked g 3))
                  (kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))))
             (graph-db::apply-peer-purge g purged)
             (close-graph g :snapshot-p nil)
             (pcd-link target alias)
             (setf g (pv-open #'open-graph (concatenate 'string alias "/")))
             (graph-db::compact-device g)
             (is (equal target (graph-db::%posix-readlink alias)))
             (is-false (first (pcd-traces real (pcd-octets *pcd-marker*))))
             (dolist (base (list target alias))
               (dolist (suffix '(".replacement" ".replaced"))
                 (is-false (probe-file (concatenate 'string base suffix)))))
             (setf g (pv-open #'open-graph (concatenate 'string alias "/")))
             (let ((*graph* g))
               (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))))
        (ignore-errors (close-graph g :snapshot-p nil))
        (ignore-errors (graph-db::%posix-unlink alias))))))

(test a-location-without-a-last-name-is-left-to-the-open
  "No replacement uses the directory beside \"../\"; the recovery must not
fail an open of one (it signalled TYPE-ERROR)."
  (is (null (graph-db::%finish-store-replacement "../")))
  (is (null (graph-db::%finish-store-replacement
             "no-such-directory-570/../"))))

(test a-link-in-the-store-is-removed-not-followed
  "Deleting the old store unlinks a link in it; what the link reaches stays."
  (with-temp-directory (outside)
    (let ((precious (merge-pathnames "precious" outside)))
      (with-open-file (out precious :direction :output)
        (write-line "not the store's" out))
      (with-pv-device (g dir)
        (pcd-link (string-right-trim "/" (namestring outside))
                  (concatenate 'string dir "external"))
        (graph-db::compact-device g)
        (setf g (pv-open #'open-graph dir))
        (is-true (probe-file precious))))))

(test a-cut-short-compaction-through-links-is-finished-at-the-open
  "Between the renames a link to the store dangles; an open through it, and
through a link to that link, still finds the replacement."
  (with-temp-directory (temp)
    (let* ((real (namestring temp))
           (target (string-right-trim "/" real))
           (alias (concatenate 'string target "-alias"))
           (alias2 (concatenate 'string target "-alias2"))
           (g (pv-open #'make-graph real)))
      (unwind-protect
           (let ((kept (let ((*graph* g))
                         (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75)))))
             (close-graph g :snapshot-p nil)
             (pcd-link target alias)
             (pcd-link alias alias2)
             (setf g (pv-open #'open-graph (concatenate 'string alias2 "/")))
             (is-true (pcd-cut-short g))
             (is-false (uiop:directory-exists-p real) "between the renames")
             (setf g (pv-open #'open-graph (concatenate 'string alias2 "/")))
             (let ((*graph* g))
               (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))))
        (ignore-errors (close-graph g :snapshot-p nil))
        (dolist (link (list alias2 alias))
          (ignore-errors (graph-db::%posix-unlink link)))))))

(test a-link-where-a-compaction-would-build-is-in-the-way
  "Even a link to an empty directory: the build would go through it."
  (with-pv-device (g dir)
    (with-temp-directory (elsewhere)
      (let ((link (graph-db::%directory-namestring-bare
                   (graph-db::%replacement-sibling dir ".replacement"))))
        (pcd-link (string-right-trim "/" (namestring elsewhere)) link)
        (unwind-protect
             (progn
               (signals graph-db::device-not-compactable
                 (graph-db::compact-device g))
               (is-true (graph-db::graph-open-p g))
               (is (null (uiop:directory-files elsewhere)))
               (is-true (graph-db::%link-p link)))
          (graph-db::%posix-unlink link))))))

(test the-replacement-opened-as-a-store-keeps-its-marker
  "MAKE-GRAPH opens the replacement as a store while it is built, and an
application may open it after a crash: its marker names the store it
replaces, and stays."
  (with-pv-device (g dir)
    (let ((kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))))
      (is-true (pcd-cut-short g))
      (close-graph (pv-open #'open-graph
                            (graph-db::%replacement-sibling dir
                                                            ".replacement"))
                   :snapshot-p nil)
      (setf g (pv-open #'open-graph dir))
      (let ((*graph* g))
        (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))))))

(test links-that-lead-nowhere-in-the-store-are-removed
  "A dangling link and a link to itself, which UIOP's listings leave out, so
the old store's directory never emptied and every later open failed."
  (with-pv-device (g dir)
    (let ((sub (concatenate 'string dir "sub/")))
      (ensure-directories-exist sub)
      (pcd-link "missing" (concatenate 'string sub "dangling"))
      (pcd-link "self" (concatenate 'string sub "self"))
      (graph-db::compact-device g)
      (dolist (suffix '(".replacement" ".replaced"))
        (is-false (uiop:directory-exists-p
                   (graph-db::%replacement-sibling dir suffix))))
      (setf g (pv-open #'open-graph dir))
      (is-true (graph-db::graph-open-p g)))))

(defun pcd-root-p ()
  "True for the user whom no mode stops."
  #+win32 nil
  #-win32 (zerop (cffi:foreign-funcall "geteuid" :unsigned-int)))

#+win32
(defvar *pcd-held* (make-hash-table :test #'equal)
  "The handle PCD-CHMOD has on each path.")

#+win32
(defun pcd-chmod (path mode)
  "What the mode does elsewhere, by a handle on a file: #o500 keeps the one
in the folder PATH from being deleted, #o000 keeps PATH, or the marker in the
folder PATH, from being read.  Any other mode lets go."
  (let ((held (gethash path *pcd-held*)))
    (when held
      (graph-db::%posix-close held)
      (remhash path *pcd-held*)))
  (flet ((hold (name share)
           (let ((handle (%w32-hold name share)))
             (assert (/= -1 handle))
             (setf (gethash path *pcd-held*) handle)))
         (inside (name) (concatenate 'string path "/" name)))
    (case mode
      (#o500 (hold (inside (first (graph-db::%posix-directory-names path)))
                   3))
      (#o000 (hold (if (graph-db::%posix-directory-p path)
                       (inside "replacement.dat")
                       path)
                   0)))))

#-win32
(defun pcd-chmod (path mode)
  (cffi:foreign-funcall "chmod" :string path :unsigned-int mode :int))

(test a-leftover-the-open-cannot-remove-does-not-stop-the-open
  "The open logs it and goes on; a compaction refuses while it is there,
for it holds the old store; once it can go, the next open removes it."
  (with-pv-device (g dir)
    (let* ((kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75)))
           (old (graph-db::%replacement-sibling dir ".replaced"))
           (locked (concatenate 'string
                                (graph-db::%directory-namestring-bare old)
                                "/locked")))
      (is-true (pcd-cut-short g))
      (ensure-directories-exist (concatenate 'string locked "/file"))
      (with-open-file (out (concatenate 'string locked "/file")
                           :direction :output)
        (write-line "x" out))
      (pcd-chmod locked #o500)
      (unwind-protect
           (progn
             (setf g (pv-open #'open-graph dir))
             (let ((*graph* g))
               (is (equal "kept" (slot-value (lookup-vertex kept) 'title))))
             ;; Root deletes in spite of the mode.
             (unless (pcd-root-p)
               (is-true (uiop:directory-exists-p old) "the open left it")
               (signals graph-db::device-not-compactable
                 (graph-db::compact-device g))
               (is-true (graph-db::graph-open-p g))))
        (pcd-chmod locked #o700))
      (close-graph g :snapshot-p nil)
      (setf g (pv-open #'open-graph dir))
      (is-false (uiop:directory-exists-p old)))))

(test a-link-to-a-name-with-wildcard-characters-opens
  "readlink's target is a native name: a * in it is a character, and the
recovery finds the directory the link names."
  (with-temp-directory (temp)
    (let* ((base (namestring temp))
           (plain (concatenate 'string base "plain/"))
           (starred (concatenate 'string base
                                 #-win32 "a*[1]" #+win32 "a^[1]"))
           (alias (concatenate 'string base "alias"))
           (g (pv-open #'make-graph plain)))
      (unwind-protect
           (progn
             (close-graph g :snapshot-p nil)
             (graph-db::%posix-rename (string-right-trim "/" plain) starred)
             (pcd-link starred alias)
             (is (equal (graph-db::%posix-realpath starred)
                        (graph-db::%directory-namestring-bare
                         (graph-db::%store-directory
                          (concatenate 'string alias "/")))))
             (setf g (pv-open #'open-graph (concatenate 'string alias "/")))
             (is-true (graph-db::graph-open-p g)))
        (ignore-errors (close-graph g :snapshot-p nil))
        (graph-db::%posix-unlink alias)
        (graph-db::%delete-contents starred)
        (graph-db::%posix-rmdir starred)))))

(test make-graph-never-builds-over-a-store-put-back
  "The open put the replacement back and then could not clear the old
store: MAKE-GRAPH still refuses, rather than build over it."
  (with-pv-device (g dir)
    (let* ((kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75)))
           (old (graph-db::%replacement-sibling dir ".replaced"))
           (locked (concatenate 'string
                                (graph-db::%directory-namestring-bare old)
                                "/locked")))
      (is-true (pcd-cut-short g))
      (ensure-directories-exist (concatenate 'string locked "/file"))
      (with-open-file (out (concatenate 'string locked "/file")
                           :direction :output)
        (write-line "x" out))
      (pcd-chmod locked #o500)
      (unwind-protect
           ;; Its own refusal, before it touches anything: a later error
           ;; came after it had reset the heap's allocation pointer.  The
           ;; retry finds the store already back, and refuses all the same.
           (dotimes (i 2)
             (is (search "holds a store again"
                         (handler-case (progn (pv-open #'make-graph dir) "")
                           (error (c) (princ-to-string c))))
                 "make-graph number ~D" (1+ i)))
        (pcd-chmod locked #o700))
      (setf g (pv-open #'open-graph dir))
      (let ((*graph* g))
        (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))))))

(test a-failed-restore-stops-the-open-and-make-graph
  "Neither goes on at the empty location: MAKE-GRAPH would make another
store there."
  (with-pv-device (g dir)
    (let ((kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))))
      (is-true (pcd-cut-short g))
      (pcd-with-replacement-rename-failing
        (signals error (pv-open #'make-graph dir))
        (signals error (pv-open #'open-graph dir)))
      (is-false (probe-file (merge-pathnames "heap.dat" dir))
                "nothing was made at the location")
      (setf g (pv-open #'open-graph dir))
      (let ((*graph* g))
        (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))))))

(test a-foreign-store-at-a-cut-short-location-is-never-built-over
  "Another store was moved to the empty location, and the replacement beside
it cannot be read: the check that the location is the replacement's comes
before anything that can fail."
  (with-pv-device (g dir)
    (pv-ship g (gen-id) (pv-data "a" 0.25 0.75))
    (is-true (pcd-cut-short g))
    (with-temp-directory (temp)
      (let* ((other (namestring temp))
             (b (pv-open #'make-graph other))
             (new (graph-db::%directory-namestring-bare
                   (graph-db::%replacement-sibling dir ".replacement"))))
        (let ((*graph* b))
          (pv-ship b (gen-id) (pv-data "b" 0.25 0.75)))
        (close-graph b :snapshot-p nil)
        (graph-db::%posix-rename (string-right-trim "/" other)
                                 (string-right-trim "/" dir))
        (pcd-chmod new #o000)
        (unwind-protect
             (signals graph-db:store-replacement-cut-short
               (pv-open #'make-graph dir))
          (pcd-chmod new #o700)
          ;; Back as it was, for the fixture to remove.
          (ensure-directories-exist temp))))))

(test make-graph-refuses-a-location-an-unfinished-replacement-owns
  "The old store is aside and the replacement is not marked whole, or its
marker cannot be read: MAKE-GRAPH would put an empty store there."
  (with-pv-device (g dir)
    (let* ((kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75)))
           (new (graph-db::%replacement-sibling dir ".replacement"))
           (marker (concatenate 'string
                                (graph-db::%directory-namestring-bare new)
                                "/replacement.dat"))
           (store (graph-db::%store-directory dir)))
      (is-true (pcd-cut-short g))
      (graph-db::%write-replacement-marker new store :building)
      (signals graph-db:store-replacement-cut-short
        (pv-open #'make-graph dir))
      (graph-db::%write-replacement-marker new store :complete)
      (pcd-chmod marker #o000)
      (unwind-protect
           (signals graph-db:store-replacement-cut-short
             (pv-open #'make-graph dir))
        (pcd-chmod marker #o600))
      (is-false (probe-file (merge-pathnames "heap.dat" dir)))
      (setf g (pv-open #'open-graph dir))
      (let ((*graph* g))
        (is (equal "kept" (slot-value (lookup-vertex kept) 'title)))))))

(test make-graph-refuses-a-location-whose-old-store-it-cannot-read
  "The replacement is gone and the old store's marker cannot be read: it
may be the only copy, and MAKE-GRAPH would leave it beside an empty store."
  (with-pv-device (g dir)
    (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))
    (is-true (pcd-cut-short g))
    (graph-db::%delete-replacement-directory
     (graph-db::%replacement-sibling dir ".replacement"))
    (let ((marker (concatenate
                   'string
                   (graph-db::%directory-namestring-bare
                    (graph-db::%replacement-sibling dir ".replaced"))
                   "/replacement.dat")))
      (pcd-chmod marker #o000)
      (unwind-protect
           (signals graph-db:store-replacement-cut-short
             (pv-open #'make-graph dir))
        (pcd-chmod marker #o600))
      (is-false (probe-file (merge-pathnames "heap.dat" dir))))))

(test an-open-sibling-is-never-deleted
  "The old store, set aside by a cut-short compaction and opened there by an
application, holds a .dirty: the open of the location leaves it."
  (with-pv-device (g dir)
    (let* ((kept (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75)))
           (old (graph-db::%replacement-sibling dir ".replaced"))
           (dirty (concatenate 'string
                               (graph-db::%directory-namestring-bare old)
                               "/.dirty")))
      (is-true (pcd-cut-short g))
      (with-open-file (out dirty :direction :output)
        (write-line "open" out))
      (setf g (pv-open #'open-graph dir))
      (let ((*graph* g))
        (is (equal "kept" (slot-value (lookup-vertex kept) 'title))))
      (is-true (uiop:directory-exists-p old) "left, with its .dirty")
      (close-graph g :snapshot-p nil)
      (delete-file dirty)
      (setf g (pv-open #'open-graph dir))
      (is-false (uiop:directory-exists-p old) "gone once it was closed"))))

(defun pcr-write (directory name)
  "Make DIRECTORY with a file NAME in it."
  (with-open-file (out (ensure-directories-exist
                        (merge-pathnames name directory))
                       :direction :output :if-exists :supersede)
    (write-line "x" out)))

(defmacro with-pcr-store ((store new old) &body body)
  "Plain directories: STORE, holding a file \"old\", and the NEW and OLD a
replacement of it uses, not made."
  `(with-temp-directory (temp)
     (pcr-write (merge-pathnames "store/" temp) "old")
     (let* ((,store (graph-db::%store-directory
                     (merge-pathnames "store/" temp)))
            (,new (graph-db::%replacement-sibling ,store ".replacement"))
            (,old (graph-db::%replacement-sibling ,store ".replaced")))
       (declare (ignorable ,new ,old))
       ,@body)))

(defun pcr-names (directory)
  (and (uiop:directory-exists-p directory)
       (sort (graph-db::%posix-directory-names directory) #'string<)))

(test a-replacement-whose-build-fails-leaves-the-store
  "The build's error reaches the caller, and what it built is gone."
  (with-pcr-store (store new old)
    (is (equal "no" (handler-case
                        (graph-db::%replace-store
                         store (lambda (directory)
                                 (pcr-write directory "built")
                                 (error "no")))
                      (error (c) (princ-to-string c)))))
    (is (equal '("old") (pcr-names store)))
    (is-false (uiop:directory-exists-p new))
    (is-false (uiop:directory-exists-p old))))

(test a-replacement-cut-short-before-its-first-rename-is-abandoned
  "The store is still in its place: the next open drops the replacement and
the store's marker, and the store is as it was."
  (with-pcr-store (store new old)
    (pcr-write new "built")
    (graph-db::%write-replacement-marker new store :complete)
    (graph-db::%write-replacement-marker store store :replaced)
    (is (eq t (graph-db::%finish-store-replacement store)))
    (is (equal '("old") (pcr-names store)))
    (is-false (uiop:directory-exists-p new))
    (is (null (graph-db::%finish-store-replacement store)))))

(test a-marker-cut-short-in-the-store-is-removed
  "A kill while the store's own marker was written, its replacement gone."
  (with-pcr-store (store new old)
    (pcr-write store "replacement.tmp")
    (is (eq t (graph-db::%finish-store-replacement store)))
    (is (equal '("old") (pcr-names store)))))

(test an-obstacle-stops-a-replacement-before-it-builds
  "%REPLACE-STORE checks for itself, not only COMPACT-DEVICE before it."
  (with-pcr-store (store new old)
    (pcr-write old "someone's")
    (is (search "in the way"
                (handler-case (graph-db::%replace-store
                               store (lambda (d) (declare (ignore d))
                                       (fail "it built")))
                  (error (c) (princ-to-string c)))))
    (is (equal '("old") (pcr-names store)))
    (is (equal '("someone's") (pcr-names old)))
    (is-false (uiop:directory-exists-p new))))

(test another-stores-replacement-beside-a-store-is-left-alone
  "Markers that name another store claim nothing here, though the names of
the directories do."
  (with-pcr-store (store new old)
    (let ((other (merge-pathnames "other/" temp)))
      (dolist (directory (list new old))
        (pcr-write directory "theirs")
        (graph-db::%write-replacement-marker directory other :complete))
      (is (null (graph-db::%replacement-claim old store)))
      (is (null (graph-db::%finish-store-replacement store)))
      (dolist (directory (list new old))
        (is (equal '("replacement.dat" "theirs") (pcr-names directory)))))))

(test a-replacement-beside-an-unknown-old-directory-is-kept
  "Which of the two is the store's is not known, so neither goes."
  (with-pcr-store (store new old)
    (pcr-write new "built")
    (graph-db::%write-replacement-marker new store :complete)
    (pcr-write old "someone's")
    (is (null (graph-db::%finish-store-replacement store)))
    (is (equal '("built" "replacement.dat") (pcr-names new)))
    (is (equal '("someone's") (pcr-names old)))))

(test a-marker-being-written-stays-beside-another-stores-marker
  "The store is then a replacement of that other one, not finished here."
  (with-pcr-store (store new old)
    (graph-db::%write-replacement-marker
     store (merge-pathnames "other/" temp) :building)
    (pcr-write store "replacement.tmp")
    (is (null (graph-db::%finish-store-replacement store)))
    (is (equal '("old" "replacement.dat" "replacement.tmp")
               (pcr-names store)))))

(test links-beside-a-store-are-no-replacements-of-it
  "Though what they reach is marked as one: nothing is deleted there."
  (with-pcr-store (store new old)
    (let ((elsewhere (merge-pathnames "elsewhere/" temp)))
      (pcr-write elsewhere "precious")
      (graph-db::%write-replacement-marker elsewhere store :complete)
      (graph-db::%write-replacement-marker store store :complete)
      (dolist (directory (list new old))
        (pcd-link (graph-db::%directory-namestring-bare elsewhere)
                  (graph-db::%directory-namestring-bare directory))
        (is (null (graph-db::%replacement-state directory store)))
        (is (null (graph-db::%replacement-claim directory store)))
        (is (null (graph-db::%replacement-debris-p directory)))
        (signals error
          (graph-db::%delete-replacement-directory directory)))
      (graph-db::%finish-store-replacement store)
      (is (equal '("precious" "replacement.dat") (pcr-names elsewhere)))
      (dolist (directory (list new old))
        (is-true (graph-db::%link-p directory))))))

(test an-old-store-that-cannot-be-read-does-not-stop-the-open
  "Its marker is unreadable and the store is in its place: the old one is
left, and nothing is signalled."
  (with-pcr-store (store new old)
    (pcr-write old "theirs")
    (pcr-write old "replacement.dat")
    (is (eq :unreadable (graph-db::%replacement-claim old store)))
    (is (null (graph-db::%finish-store-replacement store)))
    (is (equal '("old") (pcr-names store)))
    (is (equal '("replacement.dat" "theirs") (pcr-names old)))))

(test only-debris-is-removed-as-debris
  "And a directory with no marker is still deleted whole when asked."
  (with-pcr-store (store new old)
    (is (null (graph-db::%remove-replacement-debris new)))
    (pcr-write new "built")
    (graph-db::%remove-replacement-debris new)
    (is (equal '("built") (pcr-names new)))
    (graph-db::%delete-replacement-directory new)
    (is-false (uiop:directory-exists-p new))))

(test a-stores-own-marker-does-not-make-it-a-leftover
  "Only a marker naming another store does."
  (with-pcr-store (store new old)
    (graph-db::%write-replacement-marker store store :replaced)
    (is-false (graph-db::%replacement-leftover-p store))
    (graph-db::%write-replacement-marker
     store (merge-pathnames "other/" temp) :replaced)
    (is-true (graph-db::%replacement-leftover-p store))))

(test make-graph-refuses-what-a-compaction-left
  "A kill during the clear left the old store's directory holding only its
marker; a store made there would be taken for it and deleted."
  (with-pv-device (g dir)
    (let ((old (graph-db::%replacement-sibling dir ".replaced")))
      (ensure-directories-exist old)
      (graph-db::%write-replacement-marker
       old (graph-db::%store-directory dir) :replaced)
      (is (search "what a compaction of another store left"
                  (handler-case (progn (pv-open #'make-graph old) "")
                    (error (c) (princ-to-string c)))))
      (is-false (probe-file (merge-pathnames "heap.dat" old)))
      (graph-db::%delete-replacement-directory old))))

;;; A compaction keeps the mark of a full sync that is due: a device
;;; that was put back from a checkpoint has it on disk too (GH #10121).

(test a-compacted-device-is-still-marked-for-a-full-sync
  (with-pv-device (g dir)
    (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))
    (graph-db::%mark-device-restored dir)
    (graph-db::compact-device g)
    (is-true (probe-file (merge-pathnames "resync-needed.dat" dir)))
    (setf g (pv-open #'open-graph dir))
    (is-true (probe-file (graph-db::peer-resync-needed-file g)))))

(test a-compacted-memory-device-is-still-marked-for-a-full-sync
  (with-temp-directory (temp)
    (let* ((dir (namestring temp))
           (g (pcd-memory-device #'graph-db::make-memory-graph dir)))
      (unwind-protect
           (let ((*graph* g))
             (pv-ship g (gen-id) (pv-data "kept" 0.25 0.75))
             (graph-db::checkpoint-memory-graph g)
             (graph-db::%mark-device-restored dir)
             (graph-db::compact-device g)
             (is-true (probe-file
                       (merge-pathnames "resync-needed.dat" dir)))
             (setf g (pcd-memory-device #'graph-db::open-memory-graph
                                        dir))
             (is-true (probe-file
                       (graph-db::peer-resync-needed-file g))))
        (ignore-errors (close-graph g :snapshot-p nil))))))
