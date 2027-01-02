;;;; checkpoint.lisp -- a whole copy of a store's files, taken with the
;;;; store's writers held and its readers running (GH #10119; the
;;;; checkpoint design, docs/superpowers/specs/
;;;; 2026-12-31-checkpoints-design.md, sections 5, 7 and 16).
;;;;
;;;; A checkpoint is the directory checkpoints/<id>/ of a store, <id>
;;;; the store's mark in 16 hex digits when its files were copied.  It
;;;; holds every file a checkpoint holds (store-flush.lisp) and a mark
;;;; file of its own.  The store's log is kept above it
;;;; (LOG-RETIRE-FLOOR).  Nothing restores from one yet (GH #10120).
;;;; Paths here are strings as the system reads them, unless a name
;;;; says pathname.

(in-package :graph-db)

(defvar *checkpoint-cut* nil
  "Tests: a function called with a step's number after each step of
CHECKPOINT-GRAPH (4: after the copy, with the gate still closed), and
with :BETWEEN-RENAMES.  It leaves by THROW where a kill would come.")

(defun %checkpoint-step (step)
  (when *checkpoint-cut*
    (funcall *checkpoint-cut* step)))

(defun %checkpoints-root (location)
  "LOCATION's checkpoints/, with its last slash."
  (concatenate 'string (%store-root location) "checkpoints/"))

(defun %checkpoint-name (id &optional (suffix ""))
  (format nil "~(~16,'0X~)~A" id suffix))

(defun %checkpoint-root (location id &optional (suffix ""))
  "The directory of LOCATION's checkpoint ID, with its last slash; SUFFIX
is .tmp for one being made and .old for one being replaced."
  (concatenate 'string (%checkpoints-root location)
               (%checkpoint-name id suffix) "/"))

(defun %checkpoint-directory (location id &key tmp)
  "The pathname of LOCATION's checkpoint ID, or with TMP of the
directory it is made in."
  (uiop:parse-native-namestring
   (%checkpoint-root location id (if tmp ".tmp" ""))
   :ensure-directory t))

(defun %checkpoint-id-of (name &optional (suffix ""))
  "The id that NAME, a name in checkpoints/, is of when it is 16 hex
digits and SUFFIX, or NIL."
  (let ((digits (- (length name) (length suffix))))
    (and (= 16 digits)
         (string= suffix name :start2 16)
         (every (lambda (ch) (digit-char-p ch 16)) (subseq name 0 16))
         (parse-integer name :end 16 :radix 16))))

(defun %checkpoint-names (location)
  "The names in LOCATION's checkpoints/, or NIL when there is none."
  (let ((root (%checkpoints-root location)))
    (when (%posix-directory-p root)
      (%posix-directory-names root))))

(defun %whole-checkpoint-ids (location)
  "The ids of LOCATION's whole checkpoints, the highest first."
  (sort (loop for name in (%checkpoint-names location)
              for id = (%checkpoint-id-of name)
              when (and id (%posix-directory-p
                            (%checkpoint-root location id)))
                collect id)
        #'>))

(defun %delete-checkpoint-tree (root)
  "Delete the directory ROOT, under a checkpoints/, and all in it, by
the store's own delete (GH #10008): nothing when it is not there."
  (unless (search "/checkpoints/" root)
    (error "~A is not under a checkpoints directory" root))
  (%delete-store-tree
   (uiop:parse-native-namestring root :ensure-directory t)))

(defun %unslashed (root)
  "ROOT, a directory's name, without its last slash: rename(2)'s."
  (string-right-trim "/" root))

(defun %sweep-checkpoints (location)
  "Leave in LOCATION's checkpoints/ the newest whole checkpoint alone:
delete what a cut checkpoint left (<id>.tmp/), put back or delete one
that was being replaced (<id>.old/), delete the whole ones below the
highest.  => the highest whole id, or NIL.  Writes nothing when there
is nothing to do, and makes no checkpoints/."
  (let ((changed nil))
    (dolist (name (%checkpoint-names location))
      (let ((tmp (%checkpoint-id-of name ".tmp"))
            (old (%checkpoint-id-of name ".old")))
        (cond (tmp
               (%delete-checkpoint-tree
                (%checkpoint-root location tmp ".tmp"))
               (setf changed t))
              (old
               (let ((whole (%checkpoint-root location old))
                     (kept (%checkpoint-root location old ".old")))
                 (if (%posix-directory-p whole)
                     (%delete-checkpoint-tree kept)
                     (%posix-rename (%unslashed kept) (%unslashed whole)))
                 (setf changed t))))))
    (let ((ids (%whole-checkpoint-ids location)))
      (dolist (id (rest ids))
        (%delete-checkpoint-tree (%checkpoint-root location id))
        (setf changed t))
      (when changed
        (%posix-fsync-directory (%checkpoints-root location)))
      (first ids))))

(defun %held-octets (location)
  "The octets of data in the files under LOCATION that a checkpoint
holds: what a copy of them writes."
  (loop for file in (%held-files location)
        ;; Not a pipe or a file of another user's: the flush walk
        ;; passes them over too (FLUSH-STORE-FILES).
        when (%posix-openable-file-p file)
          sum (or (%posix-allocated-size file)
                (ignore-errors
                 (%file-size (uiop:parse-native-namestring file)))
                0)))

(defun %check-checkpoint-room (location)
  "Signal DISK-ROOM-LOW-ERROR when the volume of LOCATION is known to
have less room than its held files and a tenth more."
  (let ((room (ignore-errors (%volume-room (%store-root location)))))
    (when room
      (let ((needed (ceiling (* 11 (%held-octets location)) 10)))
        (when (< room needed)
          (error 'disk-room-low-error :location location
                                      :room room :needed needed))))))

(defun %check-checkpointable (graph)
  "Signal unless GRAPH is a store that a checkpoint can be taken of, by
this thread, now (step 1)."
  (let ((manager (and (slot-boundp graph 'transaction-manager)
                      (transaction-manager graph))))
    (unless (and manager (graph-open-p graph))
      (error 'store-not-accepting-error :name (graph-name graph)
                                        :reason :closed))
    (when (inside-store-write-p graph)
      (error 'checkpoint-inside-write-error))
    (unless (eq t (accepting-p manager))
      (error 'store-not-accepting-error
             :name (graph-name graph)
             :reason (let ((state (accepting-p manager)))
                       (if (eq state :read-only) :shadow-load state))))
    (unless (commit-log graph)
      (error "~A keeps no commit log: a checkpoint of it could not be ~
gone on from (GH #10119)." (graph-name graph)))
    (%check-store-can-checkpoint graph)))

(defun %check-store-can-checkpoint (graph)
  "Signal STORE-NOT-ACCEPTING-ERROR when GRAPH has stopped or its log is
in doubt: its files are then not known to go with its log."
  (check-store-not-stopped graph)
  (when (commit-log-in-doubt (commit-log graph))
    (error 'store-not-accepting-error :name (graph-name graph)
                                      :reason :stopped)))

(defvar *tripwire-roots-lock* (bt:make-lock "tripwire roots"))

(defun %call-tripwired (location function)
  "Call FUNCTION, the copy of LOCATION's held files with the store's
gate closed.  Under the tests' tripwire a write to them meanwhile
signals: in the writer, where that can be told (%TRIPWIRE-CHECK), and
here, by what the files hold before and after."
  (if (not *gate-tripwire*)
      (funcall function)
      (let ((root (%store-root location))
            (before (progn
                      ;; The fingerprints are of clones there, which
                      ;; hold what the file system has (GH #10128).
                      (when (%posix-clones-files-p)
                        (sync-mapped-files-under location))
                      (%held-fingerprint location
                                         :except #'%gate-free-name-p))))
        (bt:with-lock-held (*tripwire-roots-lock*)
          (push root *tripwire-roots*))
        (unwind-protect (funcall function)
          (bt:with-lock-held (*tripwire-roots-lock*)
            (setf *tripwire-roots*
                  (remove root *tripwire-roots* :count 1))))
        (let* ((after (%held-fingerprint location
                                         :except #'%gate-free-name-p))
               (changed (mapcar #'first
                                (set-exclusive-or before after
                                                  :test #'equal))))
          (when changed
            (error 'gate-passed-error
                   :files (remove-duplicates changed
                                             :test #'string=)))))))

(defun %write-mark-file (file mark)
  "Make FILE, a native name, a mark file that holds MARK."
  (let ((octets (make-byte-vector 8)))
    (serialize-uint64 octets mark 0)
    (with-open-file (out (uiop:parse-native-namestring file)
                         :direction :output :if-exists :supersede
                         :element-type '(unsigned-byte 8))
      (write-sequence octets out))))

(defun %copy-held-files (location to mark &key except clone)
  "Copy each file under LOCATION that a checkpoint holds into TO, a
directory's name with its last slash, but the mark's, which a commit
without a record writes meanwhile: TO's is written here, with MARK.
Names that end in .tmp are left out: a rename puts such a file in
place, and it is whole before or after.  So are the names of EXCEPT.
With CLONE each file is cloned where the volume can (%POSIX-CLONEFILE),
and copied where it cannot."
  (let ((root (%store-root location)))
    (dolist (file (%held-files location))
      (let ((name (subseq file (length root))))
        (unless (or (string= name "transaction-id.dat")
                    (member name except :test #'string=)
                    (not (%posix-openable-file-p file))
                    (and (> (length name) 4)
                         (string= ".tmp" name
                                  :start2 (- (length name) 4))))
          (let ((copy (uiop:parse-native-namestring
                       (concatenate 'string to name))))
            (ensure-directories-exist copy)
            (let ((source (uiop:parse-native-namestring file)))
              (unless (and clone (%posix-clonefile source copy))
                (%copy-file-sparse source copy)))))))
    (ensure-directories-exist
     (uiop:parse-native-namestring to :ensure-directory t))
    (%write-mark-file (concatenate 'string to "transaction-id.dat")
                      mark)))

(defun %delete-other-checkpoints (location id)
  "Delete every whole checkpoint of LOCATION but ID's, the one just
taken: the ones before, and one of a higher id that files put back by
hand, or another store's, left there."
  (dolist (other (%whole-checkpoint-ids location))
    (unless (eql other id)
      (%delete-checkpoint-tree (%checkpoint-root location other)))))

(defun %put-checkpoint-in-place (location id)
  "Rename LOCATION's <id>.tmp/ to <id>/ (step 7).  One of the same id
that is there, the last one, is set aside first and deleted after."
  (let ((tmp (%checkpoint-root location id ".tmp"))
        (whole (%checkpoint-root location id))
        (old (%checkpoint-root location id ".old"))
        (replaced nil))
    ;; One left by a replacement whose last delete was cut.
    (when (%posix-directory-p old)
      (if (%posix-directory-p whole)
          (%delete-checkpoint-tree old)
          (%posix-rename (%unslashed old) (%unslashed whole))))
    (when (%posix-directory-p whole)
      (%posix-rename (%unslashed whole) (%unslashed old))
      (setf replaced t))
    ;; One that is set aside and not replaced is put back: a store
    ;; is not left without the checkpoint it had.
    (let ((in-place nil))
      (unwind-protect
           (progn
             (when replaced
               (%checkpoint-step :between-renames))
             (%posix-rename (%unslashed tmp) (%unslashed whole))
             (setf in-place t))
        (when (and replaced (not in-place))
          (%posix-rename (%unslashed old) (%unslashed whole)))))
    (%posix-fsync-directory (%checkpoints-root location))
    (when replaced
      (%delete-checkpoint-tree old))))

(defun %take-checkpoint (graph)
  "CHECKPOINT-GRAPH's steps for GRAPH, a store on disk, with its
checkpoint lock held.  => the id."
  (let* ((location (location graph))
         (gate (graph-gate graph))
         (log (commit-log graph))
         (id nil) (passes nil) (in-place nil))
    (%check-checkpointable graph)
    (%check-checkpoint-room location)
    (%checkpoint-step 1)
    (unwind-protect
         (progn
           (with-store-gate-closed (gate)
             (%checkpoint-step 2)
             (commit-log-flush log)
             (%checkpoint-step 3)
             (setf passes (store-gate-passes gate))
             ;; No writer has passed since the last one: it stands.
             (when (and (graph-checkpoint-id graph)
                        (eql passes (checkpoint-passes graph)))
               (return-from %take-checkpoint
                 (graph-checkpoint-id graph)))
             (setf id (with-recursive-lock-held ((watermark-lock graph))
                        (load-highest-transaction-id graph)))
             ;; With the gate still closed: no record is above ID yet,
             ;; and none that comes may leave the log (LOG-RETIRE-FLOOR).
             (setf (checkpoint-pending-id graph) id)
             (let ((tmp (%checkpoint-root location id ".tmp")))
               (when (%posix-directory-p tmp)
                 (%delete-checkpoint-tree tmp))
               (%call-tripwired
                location
                (lambda ()
                  ;; macOS says a mapped file has no holes, so a copy
                  ;; reads all of each reservation; a clone reads
                  ;; nothing.  What was written through the mappings
                  ;; goes to the file system first: the writers are
                  ;; held, so nothing is written after (GH #10128).
                  (let ((clone (%posix-clones-files-p)))
                    (when clone
                      (sync-mapped-files-under location))
                    (%copy-held-files location tmp id :clone clone))
                  (%checkpoint-step 4)))))
           (%checkpoint-step 5)
           (%check-store-can-checkpoint graph)
           (flush-store-files (%checkpoint-root location id ".tmp"))
           (%checkpoint-step 6)
           (%put-checkpoint-in-place location id)
           (setf in-place t)
           ;; Each time: a call that failed may have made checkpoints/.
           (%posix-fsync-directory (%store-root location))
           (%checkpoint-step 7)
           (setf (graph-checkpoint-id graph) id
                 (checkpoint-passes graph) passes)
           (%delete-other-checkpoints location id)
           (%posix-fsync-directory (%checkpoints-root location))
           (commit-log-retire-soon log)
           (%checkpoint-step 8)
           id)
      (setf (checkpoint-pending-id graph) nil)
      ;; What failed is signalled; its half-made copy goes.
      (when (and id (not in-place))
        (ignore-errors
         (%delete-checkpoint-tree
          (%checkpoint-root location id ".tmp")))))))

(defun %checkpoint-side-files (graph position)
  "Copy the files of GRAPH, a memory graph, that its image does not
hold to checkpoints/<POSITION>/, and delete the ones before: its
schema, its views, its vector segments, a peer's files.  They are
written in place as a store on disk's are, and the image, written
whole, is the rest of its checkpoint (the checkpoint design, section
16, point 12).  The caller holds GRAPH's gate closed.  => POSITION."
  (let* ((location (location graph))
         (tmp (%checkpoint-root location position ".tmp"))
         (in-place nil))
    (when (%posix-directory-p tmp)
      (%delete-checkpoint-tree tmp))
    (unwind-protect
         (progn
           (%call-tripwired
            location
            (lambda ()
              (%copy-held-files location tmp position
                                :except '("graph.img"))))
           (flush-store-files tmp)
           (%put-checkpoint-in-place location position)
           (setf in-place t)
           (%posix-fsync-directory (%store-root location))
           (setf (graph-checkpoint-id graph) position
                 (checkpoint-passes graph)
                 (store-gate-passes (graph-gate graph)))
           (%delete-other-checkpoints location position)
           (%posix-fsync-directory (%checkpoints-root location))
           position)
      (unless in-place
        (ignore-errors (%delete-checkpoint-tree tmp))))))

(defgeneric checkpoint-graph (graph)
  (:documentation "Take a checkpoint of GRAPH: a whole copy of its
store's files in checkpoints/<id>/, replacing the one before.  Writers
of the store wait while the files are copied; readers, and transactions
that only read, go on.  => the checkpoint's id, the store's mark at the
copy.  When nothing was written since the last checkpoint of this open,
that one stands and its id is returned.

Signals CHECKPOINT-INSIDE-WRITE-ERROR from inside a write of the same
store, STORE-NOT-ACCEPTING-ERROR for a store that is closed, stopped or
being detached, DISK-ROOM-LOW-ERROR when the volume is known to lack
room for the copy, and an error for a store without a commit log.  One
checkpoint of a store runs at a time, and a close waits for it.  Trap:
nothing restores from a checkpoint yet (GH #10120), and the store's log
is kept above its id for as long as it stands."))

(defmethod checkpoint-graph ((graph graph))
  ;; Before the lock: another checkpoint may hold it and wait for this
  ;; thread (the review of the branch, I1).
  (when (inside-store-write-p graph)
    (error 'checkpoint-inside-write-error))
  (with-recursive-lock-held ((checkpoint-lock graph))
    (%take-checkpoint graph)))
