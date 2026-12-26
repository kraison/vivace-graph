;;;; A store's files as other programs and other systems treat them: holes,
;;;; links, names, and files in use, in a copy, a swap, a restore, a
;;;; compaction and a backup (GH #10009).  The fixtures are those of
;;;; detach-tests.lisp, system-restore-tests.lisp, peer-vector-tests.lisp
;;;; and peer-compact-tests.lisp.

(in-package #:graph-db/test)

(def-suite store-files-suite
  :description "A store's files, copied, renamed and deleted."
  :in graph-db-suite)

(in-suite store-files-suite)

(defparameter *sf-mib* (* 1024 1024))

(defun %sf-page (octet)
  (make-array 4096 :element-type '(unsigned-byte 8) :initial-element octet))

(defun %sf-octets-at (path offset count)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array count :element-type '(unsigned-byte 8))))
      (file-position in offset)
      (read-sequence octets in)
      octets)))

(defun %sf-length (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (file-length in)))

(defun %sf-room (directory)
  "The octets that the files under DIRECTORY take on the disk."
  (nth-value 1 (%directory-usage directory)))

(defun %sf-vertex-count (graph)
  (let ((*graph* graph))
    (length (graph-db:map-vertices #'identity graph :collect-p t))))

(defun %sf-add-vertices (graph count)
  (let ((graph-db:*graph* graph))
    (dotimes (i count)
      (with-transaction ((graph-db::transaction-manager graph))
        (graph-db:make-vertex :generic nil :graph graph)))))

(defun %sf-open-shadow (shadow name clock)
  "The shadow at SHADOW of the store NAME, open, with a lease of 1000."
  (multiple-value-bind (start end) (graph-db:clock-lease-epochs clock 1000)
    (graph-db:open-shadow-graph shadow name :lease (cons start end))))

;;; Holes

(test a-copied-file-keeps-its-holes
  "Into a new file, and over a longer one without a hole."
  (with-temp-directory (dir)
    (let ((source (merge-pathnames "source.dat" dir))
          (copy (merge-pathnames "copy.dat" dir)))
      (%make-sparse-file source)
      (with-open-file (out source :direction :output :if-exists :overwrite
                                  :element-type '(unsigned-byte 8))
        (write-sequence (%sf-page 1) out)
        (file-position out (* 32 *sf-mib*))
        (write-sequence (%sf-page 2) out))
      (%truncate-file source (* 64 *sf-mib*))
      (flet ((copy-and-check (what)
               (graph-db::%copy-file-sparse source copy)
               (is (= 67108864 (%sf-length copy)) "~A: its length" what)
               (loop for (offset octet) in `((0 1) (4096 0)
                                             (,(* 16 *sf-mib*) 0)
                                             (,(* 32 *sf-mib*) 2)
                                             (,(- 67108864 4096) 0))
                     do (is (equalp (%sf-page octet)
                                    (%sf-octets-at copy offset 4096))
                            "~A: the octets at ~D" what offset))
               (let ((room (graph-db::%posix-allocated-size copy)))
                 (is (< room 1048576) "~A: ~D octets on the disk"
                     what room))))
        (copy-and-check "a new file")
        (with-open-file (out copy :direction :output :if-exists :supersede
                                  :element-type '(unsigned-byte 8))
          (let ((ones (make-array *sf-mib* :element-type '(unsigned-byte 8)
                                           :initial-element 255)))
            (dotimes (i 65)
              (write-sequence ones out))))
        (copy-and-check "over a longer one")))))

(test a-copied-store-takes-the-room-of-its-data
  "A new store is 12 GB long and holds almost nothing."
  (with-temp-directory (dir)
    (let ((from (merge-pathnames "store/" dir))
          (to (merge-pathnames "copy/" dir)))
      (let ((graph (make-graph :store-files-1 (namestring from)
                               :buffer-pool-size 1000)))
        (%sf-add-vertices graph 10)
        (close-graph graph))
      (graph-db::%copy-directory-tree from to)
      (let ((room (%sf-room to)))
        (is (< room (* 50 *sf-mib*)) "~D octets on the disk" room))
      (let ((copy (open-graph :store-files-1 (namestring to))))
        (unwind-protect (is (= 10 (%sf-vertex-count copy)))
          (close-graph copy :snapshot-p nil))))))

(defun %sf-same-data-p (file other)
  "True when both have the same length and octets.  Reads no hole of both."
  (and (= (%sf-length file) (%sf-length other))
       (loop for path in (list file other)
             always
             (loop for (start . end) in (graph-db::%posix-data-extents
                                         (namestring path))
                   always
                   (loop for at from start below end by *sf-mib*
                         for count = (min *sf-mib* (- end at))
                         always (not (mismatch
                                      (%sf-octets-at file at count)
                                      (%sf-octets-at other at count)
                                      :test #'=)))))))

(test a-migrated-peer-store-takes-the-room-of-its-data
  "The two files of APPLIED-OPS/ are 1,000 MB long each, and hold next to
nothing.  An op applied before the migration is still known (GH #10066)."
  (with-temp-directory (root)
    (let* ((old (merge-pathnames "old/" root))
           (new (merge-pathnames "new/" root))
           (op-id (graph-db::gen-op-id))
           (device (pv-open #'make-graph (namestring old))))
      (let ((*graph* device))
        (graph-db::apply-peer-authored-op
         device
         (graph-db::make-peer-op
          :kind :authored :op-id op-id :origin *pv-hub-origin*
          :lamport (incf *pv-epoch*) :tx-id *pv-epoch*
          :writes (list (make-instance
                         'graph-db::tx-create
                         :node (pv-node device (gen-id)
                                        (pv-data "shipped" 1 0))))))
        (close-graph device :snapshot-p nil))
      (close-graph (graph-db::migrate-graph
                    *pv-graph-name* (namestring old) (namestring new)
                    :package :graph-db/test
                    :snapshot-file (namestring
                                    (merge-pathnames "pv.snapshot" root)))
                   :snapshot-p nil)
      (dolist (name '("applied-ops/table.dat" "applied-ops/overflow.dat"))
        (let* ((from (merge-pathnames name old))
               (to (merge-pathnames name new))
               (room (graph-db::%posix-allocated-size to)))
          (is (< room (* 2 1048576)) "~A: ~D octets on the disk" name room)
          (is-true (%sf-same-data-p from to) "~A differs" name)))
      (setf device (pv-open #'open-graph (namestring new)))
      (let ((*graph* device))
        (unwind-protect
             (is-true (graph-db::op-applied-p device op-id))
          (close-graph device :snapshot-p nil))))))

#+win32
(test w32-a-shadow-with-a-path-past-the-limit-is-a-whole-copy
  "The store's longest path has 255 characters, its shadow's 7 more, and
Windows takes a plain name of up to 259."
  (with-temp-directory (sys)
    (with-temp-directory (dir)
      (let* ((graph-db::*system-directory* (namestring sys))
             (graph-db::*store-registry* nil)
             (clock (open-system-clock
                     (namestring (merge-pathnames "clock/" sys))))
             (first (merge-pathnames "first/" dir))
             (longest 0))
        (flet ((make (location)
                 (let ((graph (make-graph :store-files-long
                                          (namestring location)
                                          :buffer-pool-size 1000
                                          :system-clock clock)))
                   (%sf-add-vertices graph 1)
                   graph)))
          (unwind-protect
               (progn
                 (close-graph (make first))
                 (uiop:collect-sub*directories
                  first t t
                  (lambda (sub)
                    (dolist (file (uiop:directory-files sub))
                      (setf longest
                            (max longest
                                 (length (namestring
                                          (uiop:enough-pathname
                                           file first))))))))
                 (let* ((room (- 255 longest 1 (length (namestring dir))))
                        (location (merge-pathnames
                                   (format nil "~A/"
                                           (make-string (max 1 room)
                                                        :initial-element #\s))
                                   dir)))
                   (if (< room 1)
                       (skip "The temporary folder's own path is too long.")
                       (multiple-value-bind (shadow now)
                           (graph-db:shadow-store (make location))
                         (let ((opened (%sf-open-shadow
                                        shadow :store-files-long clock)))
                           (%sf-add-vertices opened 1)
                           (is (= 2 (%sf-vertex-count opened)))
                           (close-graph opened :snapshot-p nil))
                         (graph-db:abandon-shadow now shadow)
                         (is (null (probe-file shadow)))
                         (%sf-add-vertices now 1)
                         (is (= 2 (%sf-vertex-count now)))
                         (close-graph now :snapshot-p nil)))))
            (close-system-clock clock)))))))

;;; Deletes

(defun %sf-write (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out)))

(defun %sf-junction (target link)
  "Make LINK a junction to TARGET, native paths: Windows' older kind."
  (graph-db-test-scratch::%windows-junction target link))

(defun %sf-plant-links (tree outside)
  "Give the directory TREE a file, a .dirty, a folder, a dangling link and
links to the directory OUTSIDE, which gets keep.txt.  Returns false where
this user may make no links."
  (%sf-write (merge-pathnames "keep.txt" outside) "kept")
  (%sf-write (merge-pathnames "own/own.txt" tree) "gone")
  (%sf-write (merge-pathnames ".dirty" tree) "gone")
  (let ((tree (%w32-bare tree))
        (outside (%w32-bare outside)))
    #+win32 (%sf-junction outside (concatenate 'string tree "/own/junction"))
    (and (%make-directory-link outside (concatenate 'string tree "/link"))
         (%make-directory-link (concatenate 'string outside "/nothing")
                               (concatenate 'string tree "/dangling")))))

(defun %sf-kept-p (outside)
  (equal "kept" (ignore-errors
                 (uiop:read-file-string
                  (merge-pathnames "keep.txt" outside)))))

(test discarding-a-shadow-leaves-what-its-links-reach
  (with-temp-directory (dir)
    (let ((shadow (merge-pathnames "store-shadow/" dir))
          (outside (merge-pathnames "outside/" dir)))
      (unless (%sf-plant-links shadow outside)
        (skip "No links without Developer Mode."))
      (graph-db:discard-shadow shadow)
      (is-true (%sf-kept-p outside))
      (is (equal '("outside") (graph-db::%posix-directory-names dir)))
      (graph-db:discard-shadow shadow))))

(test a-shadow-that-is-a-link-loses-only-the-link
  (with-temp-directory (dir)
    (let ((shadow (merge-pathnames "store-shadow/" dir))
          (outside (merge-pathnames "outside/" dir)))
      (%sf-write (merge-pathnames "keep.txt" outside) "kept")
      (if (%make-directory-link (%w32-bare outside) (%w32-bare shadow))
          (progn
            (graph-db:discard-shadow shadow)
            (is-true (%sf-kept-p outside))
            (is (equal '("outside") (graph-db::%posix-directory-names dir))))
          (skip "No links without Developer Mode.")))))

(test deleting-a-generation-leaves-what-its-links-reach
  (with-temp-directory (dir)
    (with-restore-system (g clock sys)
      sys
      (%rs-write g)
      (multiple-value-bind (new retired) (%rs-swap g clock)
        (setq g new)
        (let ((retired (uiop:ensure-directory-pathname retired))
              (outside (merge-pathnames "outside/" dir)))
          (unless (%sf-plant-links retired outside)
            (skip "No links without Developer Mode."))
          (is (= 1 (length (graph-db:prune-retired-generations
                            clock (first (%rs-gen-epochs clock))))))
          (is-true (%sf-kept-p outside))
          (is (null (probe-file retired))))))))

(test a-directory-that-cannot-be-read-is-not-called-deleted
  "Or its generation would be journaled as gone."
  (with-temp-directory (dir)
    (let ((store (merge-pathnames "store-shadow/" dir)))
      (%sf-write (merge-pathnames "keep.txt" store) "kept")
      (call-with-engine-function
       'graph-db::%posix-directory-p
       (lambda (old)
         (declare (ignore old))
         (constantly nil))
       (lambda ()
         (signals error (graph-db:discard-shadow store))))
      (is-true (%sf-kept-p store))
      (graph-db:discard-shadow store)
      (is-false (probe-file store))
      (finishes (graph-db:discard-shadow store)))))

(test only-a-retired-generation-is-deleted
  "A journal may name any directory; only a name that a swap or a restore
gives a generation is deleted."
  (with-temp-directory (dir)
    (dolist (name '("store/" "store-retired-/" "store-retired-9x/"
                    "store-retired-9/inside/"))
      (let ((store (merge-pathnames name dir)))
        (%sf-write (merge-pathnames "keep.txt" store) "kept")
        (signals error
          (graph-db::%delete-generation
           nil (graph-db::%make-generation :retired (namestring store))))
        (is-true (%sf-kept-p store) "~A" name)))))

#+win32
(test w32-a-shadow-with-a-file-in-use-is-discarded-once-it-is-free
  (with-temp-directory (dir)
    (let* ((shadow (merge-pathnames "store-shadow/" dir))
           (file (merge-pathnames "sub/heap.dat" shadow)))
      (%sf-write file "x")
      (let* ((handle (%w32-hold file))
             (thread (bordeaux-threads:make-thread
                      (lambda ()
                        (sleep 0.3)
                        (graph-db::%posix-close handle)))))
        (is (/= -1 handle))
        (finishes (graph-db:discard-shadow shadow))
        (bordeaux-threads:join-thread thread)
        (is (null (graph-db::%posix-directory-names dir)))))))

;;; Swaps

(defun %sf-siblings (location &optional (part "-retired-"))
  "The names beside the directory LOCATION that begin with its name and
have PART in them."
  (let* ((bare (%w32-bare (uiop:ensure-directory-pathname location)))
         (slash (position #\/ bare :from-end t)))
    (remove-if-not (lambda (name)
                     (and (uiop:string-prefix-p (subseq bare (1+ slash)) name)
                          (search part name)))
                   (graph-db::%posix-directory-names (subseq bare 0 slash)))))

(test a-swap-whose-second-rename-fails-puts-the-old-store-back
  "Under its own name and in service, and the shadow can still be swapped
in (GH #10009)."
  (with-clocked-store (g clock sys)
    clock sys
    (%sf-add-vertices g 2)
    (multiple-value-bind (shadow live) (graph-db:shadow-store g)
      (setq g live)
      (let* ((location (graph-db::location g))
             (e (handler-case
                    (with-posix-rename-failing-when
                        (old new (search "-shadow" (princ-to-string old)))
                      (graph-db:swap-in-shadow g shadow)
                      nil)
                  (error (e) e))))
        (is-true (search "injected" (princ-to-string e)))
        (is-false (typep e 'graph-db::shadow-recovery-failed) "~A" e)
        (setq g (graph-db:lookup-graph :detach-store-1))
        (is-true (and g (graph-db::graph-open-p g)))
        (when g
          (is (= 2 (%sf-vertex-count g)))
          (%sf-add-vertices g 1)
          (is (= 3 (%sf-vertex-count g))))
        (is (null (%sf-siblings location)))
        (is-true (probe-file shadow))
        (when g
          (setq g (graph-db:swap-in-shadow g shadow))
          (is (= 2 (%sf-vertex-count g)))
          (is (= 1 (length (%sf-siblings location)))))))))

;; RESTORE-SYSTEM moves the live store away in two places.
(defun %sf-check-stranded (e clock location count)
  "E says that the store at LOCATION, of COUNT nodes, is at a retired path;
nothing is at LOCATION, and the repair and an open bring it back."
  (let ((text (princ-to-string e)))
    (is-true (typep e 'graph-db:shadow-recovery-failed) "~A" text)
    (is-false (probe-file location))
    (when (typep e 'graph-db:shadow-recovery-failed)
      (let ((retired (graph-db:shadow-recovery-failed-retired e)))
        (is-true (and retired (probe-file (concatenate 'string retired "/"))))
        (is-true (and retired (search retired text)) "~A" text)))
    (is-true (search "REPAIR-INTERRUPTED-SWAP" text) "~A" text)
    (is (eq :repaired (graph-db:repair-interrupted-swap
                       clock :restore-store-1 location)))
    (let ((g (open-graph :restore-store-1 (namestring location)
                         :system-clock clock)))
      (is (= count (%sf-vertex-count g)))
      g)))

(test a-restore-that-cannot-be-undone-says-where-the-store-is
  "The generation does not go to the live path, nor the old store back."
  (with-restore-system (g clock sys)
    sys
    (let ((epoch (%rs-write g)))
      (setq g (values (%rs-swap g clock)))
      (let* ((location (graph-db::location g))
             (live (graph-db::%trimmed-namestring location))
             (e (handler-case
                    (with-posix-rename-failing-when
                        (old new (string= new live))
                      (with-posix-rename-failing-when
                          (old new (string= new live))
                        (graph-db:restore-system clock epoch)
                        nil))
                  (error (e) e))))
        (%sf-check-stranded e clock location 2)
        (graph-db:restore-system clock epoch)
        (is (= 1 (%sf-vertex-count
                  (graph-db:lookup-graph :restore-store-1))))))))

(test a-rebuild-that-cannot-be-undone-says-where-the-store-is
  "The journal refuses the record, and the old store does not go back."
  (with-restore-system (g clock sys :policy :derivable)
    sys
    (let ((epoch (%rs-write g)))
      (multiple-value-bind (new retired) (%rs-swap g clock)
        (setq g new)
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname retired)
                                    :validate t))
      (let* ((location (graph-db::location g))
             (live (graph-db::%trimmed-namestring location))
             (e (call-with-engine-function
                 'graph-db:journal-append
                 (lambda (old)
                   (lambda (clock kind &rest args)
                     (if (eq kind :retire-live)
                         (error "injected: no journal")
                         (apply old clock kind args))))
                 (lambda ()
                   (handler-case
                       (with-posix-rename-failing-when
                           (old new (string= new live))
                         (graph-db:restore-system
                          clock epoch
                          :rebuild (lambda (name graph)
                                     (declare (ignore name graph))))
                         nil)
                     (error (e) e))))))
        (%sf-check-stranded e clock location 2)))))

(test a-snapshot-that-cannot-have-its-name-leaves-no-file
  (with-temp-directory (dir)
    (let* ((g (make-graph :sf-snapshot (namestring dir)
                          :buffer-pool-size 1000))
           (*graph* g))
      (unwind-protect
           (progn
             (%sf-add-vertices g 1)
             (signals error
               (with-posix-rename-failing-when
                   (old new (search "in-progress" (princ-to-string old)))
                 (graph-db::snapshot g)))
             (is (equal '("in-progress")
                        (remove-if-not
                         (lambda (name)
                           (or (search "progress" name) (search "snap-" name)))
                         (graph-db::%posix-directory-names
                          (merge-pathnames "txn-log/" dir)))))
             (is (null (graph-db::%posix-directory-names
                        (merge-pathnames "txn-log/in-progress/" dir))))
             (is (= 1 (graph-db::snapshot g))))
        (close-graph g :snapshot-p nil)))))

(test a-store-left-closed-says-what-to-do
  "Each of the two ways to it names both causes."
  (flet ((text (&rest args)
           (princ-to-string (apply #'make-condition
                                   'graph-db:shadow-recovery-failed
                                   :original "first" :recovery "second"
                                   args))))
    (let ((reopen (text)) (rename (text :retired "/x-retired-9")))
      (is (search "OPEN-GRAPH" reopen))
      (is (search "REPAIR-INTERRUPTED-SWAP" rename))
      (is (search "/x-retired-9" rename))
      (dolist (text (list reopen rename))
        (is (< 0 (search "first" text) (search "second" text)))))))

(test a-swap-that-cannot-be-undone-says-where-the-store-is
  "The old store cannot be put back either."
  (with-clocked-store (g clock sys)
    sys
    (%sf-add-vertices g 2)
    (multiple-value-bind (shadow live) (graph-db:shadow-store g)
      (setq g live)
      (let* ((location (graph-db::location g))
             (e (handler-case
                    (with-posix-rename-failing-when
                        (old new (search "-retired-" (princ-to-string old)))
                      (with-posix-rename-failing-when
                          (old new (search "-shadow" (princ-to-string old)))
                        (graph-db:swap-in-shadow g shadow)
                        nil))
                  (error (e) e)))
             (text (princ-to-string e)))
        (is-true (typep e 'graph-db::shadow-recovery-failed) "~A" text)
        (is-true (search (first (%sf-siblings location)) text) "~A" text)
        (is-true (search "REPAIR-INTERRUPTED-SWAP" text) "~A" text)
        (is (eq :repaired (graph-db:repair-interrupted-swap
                           clock :detach-store-1 location)))
        (setq g (open-graph :detach-store-1 (namestring location)))
        (is (= 2 (%sf-vertex-count g)))))))

#+win32
(test w32-a-swap-with-a-file-in-use-changes-nothing
  (with-clocked-store (g clock sys)
    clock sys
    (%sf-add-vertices g 2)
    (multiple-value-bind (shadow live) (graph-db:shadow-store g)
      (setq g live)
      (let* ((location (graph-db::location g))
             (handle (%w32-hold (merge-pathnames "heap.dat" location)))
             (graph-db::*folder-wait* 1))
        (is (/= -1 handle))
        (unwind-protect
             (multiple-value-bind (seconds e)
                 (%w32-seconds
                  (lambda () (graph-db:swap-in-shadow g shadow)))
               (is (<= 0.9 seconds) "gave up after ~A s" seconds)
               (is-true (and e (= 5 (graph-db::win32-error-code e))) "~A" e))
          (graph-db::%posix-close handle))
        (setq g (graph-db:lookup-graph :detach-store-1))
        (is-true (and g (graph-db::graph-open-p g)))
        (when g
          (%sf-add-vertices g 1)
          (is (= 3 (%sf-vertex-count g)))
          (is (null (%sf-siblings location)))
          (setq g (graph-db:swap-in-shadow g shadow))
          (is (= 2 (%sf-vertex-count g))))))))

;;; Names

(defparameter *sf-odd-names* '("a^b" #+win32 "c^d [1]")
  "What is an escape to some Lisp, and a wildcard: the second only on
Windows, for elsewhere no store opens in such a folder (GH #10020).")

(defun %sf-odd-folder (dir name &rest parts)
  "The native name of a folder NAME in DIR, through PARTS and one that is
not ASCII."
  (format nil "~A/~A~{/~A~}/~A" (%w32-bare dir)
          (map 'string #'code-char '(#x422 #x435 #x441 #x442)) parts name))

(defun %sf-check-folder (store count step)
  "The folder of the store at the native name STORE holds COUNT names, all
of them STORE's with something after it."
  (let* ((slash (position #\/ store :from-end t))
         (names (graph-db::%posix-directory-names (subseq store 0 slash))))
    (is (= count (length names)) "~A: ~S" step names)
    (is (every (lambda (name)
                 (uiop:string-prefix-p (subseq store (1+ slash)) name))
               names)
        "~A: ~S" step names)))

(defun %sf-move-a-store (dir store)
  "Snapshot, reopen, shadow, swap and restore a store at the native name
STORE; the clock and the registry go in DIR."
  (let* ((graph-db::*system-directory*
           (namestring (merge-pathnames "system/" dir)))
         (graph-db::*store-registry* nil)
         (location (namestring (graph-db::%native-directory store)))
         (clock (open-system-clock
                 (namestring (merge-pathnames "clock/" dir)))))
    (labels ((live () (graph-db:lookup-graph :restore-store-1))
             (shut ()
               (let ((*graph* (live)))
                 (when *graph* (close-graph *graph* :snapshot-p nil))))
             (check (step nodes folders)
               (is (= nodes (%rs-count (live))) "~A" step)
               (%sf-check-folder store folders step)))
      (unwind-protect
           (let ((epoch nil) (swapped nil))
             (make-graph :restore-store-1 location :buffer-pool-size 1000
                         :system-clock clock :recovery-policy :authored)
             (setf epoch (%rs-write (live)))
             (check "make" 1 1)
             (graph-db:snapshot (live))
             (is (= 1 (count-if (lambda (name)
                                  (uiop:string-prefix-p "snap-" name))
                                (graph-db::%posix-directory-names
                                 (concatenate 'string store "/txn-log")))))
             (shut)
             (open-graph :restore-store-1 location :system-clock clock)
             (check "open" 1 1)
             (%rs-swap (live) clock)
             (check "swap" 2 2)
             (setf swapped (graph-db:clock-current-epoch clock))
             (graph-db:restore-system clock epoch)
             (check "restore" 1 2)
             (%rs-write (live))
             (check "commit" 2 2)
             (graph-db:restore-system clock swapped)
             (check "restore again" 2 2)
             (is (= 1 (length (graph-db:retired-generations clock)))))
        (shut)
        (close-system-clock clock)))))

(test every-move-of-a-store-works-in-an-oddly-named-folder
  (dolist (name *sf-odd-names*)
    (with-temp-directory (dir)
      (%sf-move-a-store dir (%sf-odd-folder dir name)))))

(defun %sf-compact-a-device (store)
  (let* ((location (namestring (graph-db::%native-directory store)))
         (id (gen-id))
         (*graph* (pv-open #'make-graph location)))
    (unwind-protect
         (progn
           (pv-ship *graph* id (pv-data "a" 0.25 0.75))
           (graph-db::compact-device *graph*)
           (%sf-check-folder store 1 "compact")
           (setf *graph* (pv-open #'open-graph location))
           (is-true (lookup-vertex id :graph *graph*)))
      (ignore-errors (close-graph *graph* :snapshot-p nil)))))

(defun %sf-use-in-memory (store)
  "Make, commit to, checkpoint, close and open a memory graph, and compact a
device in memory, at native names that begin with STORE."
  (let* ((location (namestring (graph-db::%native-directory store)))
         (*graph* (graph-db::make-memory-graph :sf-odd-memory location)))
    (unwind-protect
         (progn
           (%sf-add-vertices *graph* 1)
           (graph-db::checkpoint-memory-graph *graph*)
           (%sf-add-vertices *graph* 1)
           (close-graph *graph* :snapshot-p nil)
           (%sf-check-folder store 1 "close")
           (setf *graph* (graph-db::open-memory-graph :sf-odd-memory location))
           (is (= 2 (%sf-vertex-count *graph*))))
      (ignore-errors (close-graph *graph* :snapshot-p nil))))
  (let* ((store (concatenate 'string store "-device"))
         (location (namestring (graph-db::%native-directory store)))
         (id (gen-id))
         (*graph* (ppk-memory-device #'graph-db::make-memory-graph location)))
    (unwind-protect
         (progn
           (pv-ship *graph* id (pv-data "a" 0.25 0.75))
           (graph-db::compact-device *graph*)
           (setf *graph* (ppk-memory-device #'graph-db::open-memory-graph
                                            location))
           (is-true (lookup-vertex id :graph *graph*)))
      (ignore-errors (close-graph *graph* :snapshot-p nil)))))

(test a-memory-graph-works-in-an-oddly-named-folder
  (dolist (name *sf-odd-names*)
    (with-temp-directory (dir)
      (%sf-use-in-memory (%sf-odd-folder dir name)))))

(test a-device-is-compacted-in-an-oddly-named-folder
  (dolist (name *sf-odd-names*)
    (with-temp-directory (dir)
      (%sf-compact-a-device (%sf-odd-folder dir name)))))

(test a-peer-log-works-in-an-oddly-named-folder
  "A failure to write one is only logged, so no store shows it (GH
#10091)."
  (dolist (name '("a^b" "c^d [1]"))
    (with-temp-directory (dir)
      (let* ((folder (graph-db::%native-directory (%sf-odd-folder dir name)))
             (file (merge-pathnames "field-stamps.log" folder))
             (log (graph-db::make-peer-log file))
             (record (graph-db::peer-record '(1 2)))
             (read '()))
        (ensure-directories-exist folder)
        (unwind-protect
             (progn
               (graph-db::append-to-peer-log log record)
               ;; And a part of one, as a kill leaves it.
               (graph-db::append-to-peer-log log (subseq record 0 3)))
          (graph-db::close-peer-log log))
        (graph-db::map-peer-log (lambda (list) (push list read)) file)
        (is (equal '((1 2)) read))
        (is (= (length record) (graph-db::peer-file-size file)))))))

#+win32
(test w32-every-move-of-a-store-works-past-the-limit
  "Names of more than Windows' 259 characters."
  (let ((part (make-string 200 :initial-element #\n)))
    (with-temp-directory (dir)
      (%sf-move-a-store dir (%sf-odd-folder dir "a^b" part)))
    (with-temp-directory (dir)
      (%sf-compact-a-device (%sf-odd-folder dir "a^b" part)))
    (with-temp-directory (dir)
      (%sf-use-in-memory (%sf-odd-folder dir "a^b" part)))))

;; Class names a file cannot be named after on Windows.  The first two would
;; share a file if only the characters it refuses were replaced.
(def-vertex odd<name ()
  ((embedding :vector-index t))
  :store-files-odd-test)

#+win32
(def-vertex odd%3cname ()
  ((embedding :vector-index t))
  :store-files-odd-test)

(def-vertex |ODD:NAME| ()
  ((embedding :vector-index t))
  :store-files-odd-test)

(defparameter *sf-odd-classes* '(odd<name #+win32 odd%3cname |ODD:NAME|))

(defun %sf-segment-files (location)
  (remove-if-not (lambda (name) (uiop:string-prefix-p "vseg-" name))
                 (graph-db::%posix-directory-names location)))

#+win32
(test w32-file-name-parts
  (loop for (name part) in '(("a<b" "a%3Cb") ("a%3Cb" "a%253Cb")
                             ("a:b" "a%3Ab") ("a/b\\c" "a%2Fb%5Cc")
                             ("a[1]^*?" "a%5B1%5D%5E%2A%3F")
                             ("a\"b|c>" "a%22b%7Cc%3E")
                             ("price-usd" "price-usd"))
        do (is (equal part (graph-db::%file-name-part name))))
  (is (equal "a%0Ab" (graph-db::%file-name-part
                      (format nil "a~Ab" (code-char 10)))))
  (let ((name (map 'string #'code-char '(#x446 #x435 #x43D #x430))))
    (is (equal name (graph-db::%file-name-part name)))))

(test vectors-of-classes-with-odd-names
  "Each class has a file of its own, and its search finds its own node: at
once, after an open, and when the files are gone, as when a store comes
from Linux without them."
  (with-temp-directory (dir)
    (let ((location (namestring dir))
          (ids '()))
      (flet ((check (step)
               (is (= (length *sf-odd-classes*)
                      (length (%sf-segment-files dir)))
                   "~A: ~S" step (%sf-segment-files dir))
               (loop for class in *sf-odd-classes*
                     for id in ids
                     for hits = (vector-search *graph* class 'embedding
                                               (%si-embedding 8 1.0) 5)
                     do (is (equalp (list id)
                                    (mapcar #'cdr hits))
                            "~A: ~S found ~S" step class hits))))
        (let ((*graph* (make-graph :store-files-odd-test location
                                   :buffer-pool-size 1000)))
          (unwind-protect
               (progn
                 (dolist (class *sf-odd-classes*)
                   (with-transaction ()
                     (push (id (funcall (intern (format nil "MAKE-~A" class)
                                                :graph-db/test)
                                        :embedding (%si-embedding 8 1.0)))
                           ids)))
                 (setf ids (nreverse ids))
                 (check "commit"))
            (close-graph *graph* :snapshot-p nil)))
        (dolist (step '("open" "files gone"))
          (when (equal step "files gone")
            (dolist (name (%sf-segment-files dir))
              (graph-db::%posix-unlink
               (format nil "~A/~A" (%w32-bare dir) name))))
          (let ((*graph* (open-graph :store-files-odd-test location
                                     :buffer-pool-size 1000)))
            (unwind-protect (check step)
              (close-graph *graph* :snapshot-p nil))))))))
;;; A close that could not delete its marker

;; Typed: a generic node in a snapshot cannot be read back (GH #10068).
(def-vertex sf-thing ()
  ((title))
  :sf-closer)

(defparameter *sf-closers*
  '(:detach :shadow :swap :restore :migrate-graph :migrate :compact
    :compact-memory)
  "What closes a store and goes on with its files.")

(defun %sf-call-with-device (function graph location opener)
  "%SF-CALL-WITH-STORE for the peer device GRAPH, compacted.  *GRAPH* is then
what OPENER opened last."
  (dotimes (i 2)
    (pv-ship graph (gen-id) (pv-data "a" 0.25 0.75)))
  (flet ((open-it ()
           (setf *graph* (funcall opener))
           (= 2 (%sf-vertex-count *graph*))))
    (funcall function location
             (lambda () (graph-db::compact-device graph) (open-it))
             #'open-it)))

(defun %sf-call-with-store (kind function)
  "Make a store of two nodes for KIND, one of *SF-CLOSERS*, and call FUNCTION
with its location and two functions.  The first does KIND, and is true when
the store then serves the nodes it should; the second opens the store again,
and is true when it has its two."
  (ecase kind
    ((:detach :shadow :swap)
     (with-clocked-store (g clock sys)
       sys
       (%sf-add-vertices g 2)
       (let ((location (graph-db::location g))
             (shadow nil))
         (when (eq kind :swap)
           (multiple-value-setq (shadow g) (graph-db:shadow-store g)))
         (funcall function location
                  (lambda ()
                    (setq g (ecase kind
                              (:detach
                               (let ((detachment (graph-db:detach-store g))
                                     (graph-db::*system-clock* clock))
                                 (graph-db:reattach-store detachment)))
                              (:shadow
                               (nth-value 1 (graph-db:shadow-store g)))
                              (:swap
                               (values (graph-db:swap-in-shadow g shadow)))))
                    (= 2 (%sf-vertex-count g)))
                  (lambda ()
                    (setq g (open-graph :detach-store-1
                                        (namestring location)))
                    (= 2 (%sf-vertex-count g)))))))
    (:restore
     (with-restore-system (g clock sys)
       sys
       (let ((epoch (%rs-write g)))
         (setq g (values (%rs-swap g clock)))
         (let ((location (graph-db::location g)))
           (funcall function location
                    (lambda ()
                      (graph-db:restore-system clock epoch)
                      (setq g (graph-db:lookup-graph :restore-store-1))
                      (= 1 (%sf-vertex-count g)))
                    (lambda ()
                      (setq g (open-graph :restore-store-1
                                          (namestring location)))
                      (= 2 (%sf-vertex-count g))))))))
    ((:migrate-graph :migrate)
     (with-temp-directory (dir)
       (let* ((graph-db:*store-migrations* (make-hash-table :test 'equal))
              (old (namestring (merge-pathnames "store/" dir)))
              (new (namestring (merge-pathnames "store-new/" dir)))
              (g (make-graph :sf-closer old :buffer-pool-size 1000)))
         (unwind-protect
              (progn
                (let ((*graph* g))
                  (dolist (title '("a" "b"))
                    (with-transaction () (make-sf-thing :title title)))
                  (close-graph g :snapshot-p nil))
                (when (eq kind :migrate)
                  (def-store-migration "sf-step" :phase :before-serving
                    :pending-p (lambda (g) (plusp (%sf-vertex-count g)))
                    :run (lambda (g &key limit)
                           (declare (ignore g limit))
                           (values t '()))))
                (funcall
                 function old
                 (lambda ()
                   (setf g (if (eq kind :migrate)
                               (open-graph :sf-closer old
                                           :if-migration-pending :migrate
                                           :migration-backup new)
                               (graph-db::migrate-graph
                                :sf-closer old new :package :graph-db/test
                                :snapshot-file (namestring
                                                (merge-pathnames "sf.snapshot"
                                                                 dir)))))
                   (= 2 (%sf-vertex-count g)))
                 (lambda ()
                   (setf g (open-graph :sf-closer old
                                       :if-migration-pending :open))
                   (= 2 (%sf-vertex-count g)))))
           (when (graph-db::graph-open-p g)
             (let ((*graph* g)) (close-graph g :snapshot-p nil)))))))
    (:compact
     (with-pv-device (g dir)
       (%sf-call-with-device function g dir
                             (lambda () (pv-open #'open-graph dir)))
       (setf g *graph*)))
    (:compact-memory
     (with-temp-directory (temp)
       (let* ((dir (namestring temp))
              (*graph* (ppk-memory-device #'graph-db::make-memory-graph dir)))
         (unwind-protect
              (%sf-call-with-device
               function *graph* dir
               (lambda ()
                 (ppk-memory-device #'graph-db::open-memory-graph dir)))
           (close-graph *graph* :snapshot-p nil)))))))

(defun %sf-call-with-marker-held (seconds function)
  "Call FUNCTION while no .dirty can be deleted until SECONDS after the first
try at it; with NIL, not at all."
  (let ((tried (make-hash-table :test #'equal)))
    (call-with-engine-function
     'graph-db::%delete-file
     (lambda (old)
       (lambda (file &rest args)
         (let* ((name (namestring file))
                (now (get-internal-real-time)))
           (when (and (search ".dirty" name)
                      (or (null seconds)
                          (< (- now (or (gethash name tried)
                                        (setf (gethash name tried) now)))
                             (* seconds internal-time-units-per-second))))
             (error "injected: held"))
           (apply old file args))))
     function)))

(defun %sf-dirty-p (location)
  (probe-file (merge-pathnames ".dirty" location)))

(test a-marker-that-goes-late-stops-nothing
  (dolist (kind *sf-closers*)
    (%sf-call-with-store
     kind
     (lambda (location operate reopen)
       (declare (ignore location reopen))
       (let ((warnings '()))
         (handler-bind ((warning (lambda (c)
                                   (push (princ-to-string c) warnings))))
           (is-true (handler-case (%sf-call-with-marker-held 0.3 operate)
                      (error (e) (fail "~S: ~A" kind e) t))
                    "~S: other nodes" kind))
         (is (null warnings) "~S: ~S" kind warnings))))))

(test detaching-with-the-marker-left-returns-the-handle
  "The store is closed and saved, and its lease journaled."
  (with-clocked-store (g clock sys)
    sys
    (%sf-add-vertices g 2)
    (let ((graph-db::*folder-wait* 1)
          (location (graph-db::location g))
          (warnings '())
          (detachment nil))
      (handler-bind ((dirty-marker-left-warning
                       (lambda (c) (push c warnings) (muffle-warning c))))
        (setf detachment (%sf-call-with-marker-held
                          nil (lambda () (graph-db:detach-store g)))))
      (is (= 1 (length warnings)))
      (is (equal (namestring location)
                 (namestring (dirty-marker-left-location (first warnings)))))
      (is (search "held" (princ-to-string
                          (dirty-marker-left-cause (first warnings)))))
      (is (search "REATTACH-STORE" (princ-to-string (first warnings))))
      (is-false (graph-db::graph-open-p g))
      (let ((record (find :detach (journal-records clock)
                          :key (lambda (r) (getf r :kind)))))
        (is (eql (getf record :lease-start)
                 (graph-db::store-detachment-lease-start detachment))))
      (is-true (%sf-dirty-p location))
      (delete-file (merge-pathnames ".dirty" location))
      (let ((graph-db::*system-clock* clock))
        (setq g (graph-db:reattach-store detachment)))
      (is (= 2 (%sf-vertex-count g))))))

(test a-marker-that-someone-else-deletes-stops-nothing
  "As the error's own text asks a person to."
  (with-clocked-store (g clock sys)
    clock sys
    (let ((marker (merge-pathnames ".dirty" (graph-db::location g)))
          (tries 0)
          (warnings '()))
      (handler-bind ((warning (lambda (c)
                                (push (princ-to-string c) warnings))))
        (call-with-engine-function
         'graph-db::%delete-file
         (lambda (old)
           (lambda (file &rest args)
             (when (search ".dirty" (namestring file))
               (when (= 2 (incf tries)) (delete-file marker))
               (error "injected: held"))
             (apply old file args)))
         (lambda ()
           (is (typep (graph-db:detach-store g)
                      'graph-db:store-detachment)))))
      (is (= 2 tries))
      (is (null warnings) "~S" warnings)
      (is-false (probe-file marker)))))

(test the-others-stop-with-the-store-in-place
  "Their next step opens or moves the store's directory."
  (dolist (kind (remove :detach *sf-closers*))
    (%sf-call-with-store
     kind
     (lambda (location operate reopen)
       (let ((graph-db::*folder-wait* 1)
             (before (%sf-siblings location "")))
         (is (typep (handler-case (%sf-call-with-marker-held nil operate)
                      (error (e) e))
                    'dirty-marker-left-error)
             "~S" kind)
         (is (equal before (%sf-siblings location "")) "~S" kind)
         (is-true (%sf-dirty-p location) "~S" kind)
         (delete-file (merge-pathnames ".dirty" location))
         (is-true (funcall reopen) "~S: nodes lost" kind))))))

(test lost-writes-stop-every-one-of-them
  "At once: there is no marker to wait for."
  (dolist (kind *sf-closers*)
    (%sf-call-with-store
     kind
     (lambda (location operate reopen)
       (declare (ignore reopen))
       (let ((graph-db::*folder-wait* 60)
             (before (%sf-siblings location ""))
             (start (get-internal-real-time)))
         (is (typep (handler-case (with-lost-flushes (path (stringp path))
                                    (funcall operate))
                      (error (e) e))
                    'close-lost-writes-error)
             "~S" kind)
         (is (> 30 (/ (- (get-internal-real-time) start)
                      internal-time-units-per-second))
             "~S waited" kind)
         (is (equal before (%sf-siblings location "")) "~S" kind)
         (is-true (%sf-dirty-p location) "~S" kind))))))

(test a-failed-migration-is-cleared-away-when-its-marker-goes-late
  "So that it can be run again."
  (with-temp-directory (dir)
    (let ((old (namestring (merge-pathnames "store/" dir)))
          (new (namestring (merge-pathnames "store-new/" dir))))
      (let ((*graph* (make-graph :sf-closer old :buffer-pool-size 1000)))
        (with-transaction () (make-sf-thing :title "a"))
        (close-graph *graph* :snapshot-p nil))
      (flet ((migrate ()
               (graph-db::migrate-graph
                :sf-closer old new :package :graph-db/test
                :snapshot-file (namestring
                                (merge-pathnames "sf.snapshot" dir)))))
        (signals error
          (call-with-engine-function
           'graph-db::%carry-peer-sidecars
           (lambda (old)
             (declare (ignore old))
             (lambda (&rest args)
               (declare (ignore args))
               (error "injected: no sidecars")))
           (lambda () (%sf-call-with-marker-held 0.3 #'migrate))))
        (is (null (graph-db::%posix-directory-names new)))
        (let ((*graph* (migrate)))
          (is (= 1 (%sf-vertex-count *graph*)))
          (close-graph *graph* :snapshot-p nil))))))

#+win32
(test w32-a-copy-to-a-disk-without-sparse-files-names-the-file
  (with-temp-directory (dir)
    (let ((from (merge-pathnames "from.dat" dir))
          (to (merge-pathnames "to.dat" dir)))
      (%sf-write from "text")
      (let ((text (call-with-engine-function
                   'graph-db::%mark-sparse
                   (lambda (old)
                     (declare (ignore old))
                     (lambda (fd)
                       (declare (ignore fd))
                       (error "injected: no holes")))
                   (lambda ()
                     (handler-case (graph-db::%copy-file-sparse from to)
                       (error (e) (princ-to-string e)))))))
        (is-true (and (stringp text) (search "to.dat" text)
                      (search "sparse" text) (search "no holes" text))
                 "~A" text)))))
