;;;; store-restore.lisp -- what an open finds before it reads a store's
;;;; files, whether its checkpoint can be restored from, and the restore
;;;; (GH #10120; the checkpoint design, docs/superpowers/specs/
;;;; 2026-12-31-checkpoints-design.md, sections 6, 8 and 16; the plan,
;;;; docs/superpowers/plans/2027-01-01-checkpoints-3-restore-and-count.md).
;;;; Paths here are strings as the system reads them, unless a name
;;;; says pathname.

(in-package :graph-db)

;;; The notes of a restore, each with the checkpoint's id.
;;; checkpoints/restoring: one is under way; while it is there the
;;; held files are part old and part the checkpoint's, and only the
;;; restore, again, mends them.  checkpoints/restored: the files are
;;; the checkpoint's, and no open has completed on them yet; the one
;;; that does says so, and takes the note away.

(defun %restore-note (location name)
  (concatenate 'string (%checkpoints-root location) name))

(defun %restoring-note (location)
  (%restore-note location "restoring"))

(defun %write-restore-note (location name id)
  (let* ((note (%restore-note location name))
         (path (uiop:parse-native-namestring note)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (format out "~(~16,'0X~)~%" id))
    (%flush-written note :new-p t)
    note))

(defun %read-restore-note (location name)
  "=> whether LOCATION holds the note NAME, and the id in it, or NIL
for one that cannot be read.  Never signals."
  (let ((path (uiop:parse-native-namestring
               (%restore-note location name))))
    (if (not (probe-file path))
        (values nil nil)
        (values t (ignore-errors
                   (with-open-file (in path)
                     (let ((line (read-line in nil "")))
                       (and (= 16 (length line))
                            (parse-integer line :radix 16)))))))))

(defun %write-restoring-note (location id)
  "Say in LOCATION, on the disk, that a restore from its checkpoint ID
has begun."
  (%write-restore-note location "restoring" id))

(defun %read-restoring-note (location)
  (%read-restore-note location "restoring"))

(defun %read-restored-note (location)
  "The id of the checkpoint that LOCATION's files were restored from
with no open completed since, or NIL: 0 for a note that cannot be
read."
  (multiple-value-bind (there id)
      (%read-restore-note location "restored")
    (and there (or id 0))))

(defun %clear-restored-note (location)
  "An open has completed on LOCATION's restored files."
  (let ((path (uiop:parse-native-namestring
               (%restore-note location "restored"))))
    (when (probe-file path)
      (%delete-file path)
      (%posix-fsync-directory (%checkpoints-root location)))))

;;; The log's note (commit-log.lisp) holds the boot a flush failed in.
;;; In that boot the system may show records it never wrote: a replay
;;; there would build on them (the plan's decision 3).

(defun %log-note-kind (location)
  "NIL when the log of LOCATION is not in doubt; :BEFORE when its note
is of an earlier boot; :NOW when it is of this one, or names none: an
older engine's is empty."
  (let ((note (%store-file location
                           (concatenate 'string "tx/"
                                        *log-in-doubt-name*))))
    (when (probe-file note)
      (let ((then (ignore-errors
                   (with-open-file (in note) (read-line in nil nil))))
            (now (boot-identity)))
        (if (and then now (plusp (length then)) (string/= then now))
            :before
            :now)))))

(defun store-open-finding (location)
  "What an open of the store at LOCATION finds, by its files alone, the
first of these that holds: :RESTORING (a restore was cut; the second
value is the checkpoint's id, or NIL when the note cannot be read),
:LOG-IN-DOUBT-NOW (a flush of the log failed in this boot), :POWER-LOSS
(a marker of another boot: the files may be torn), :LOG-IN-DOUBT (a
flush failed in an earlier boot), :KILLED or :CLEAN (STORE-STOP-KIND's)."
  (multiple-value-bind (restoring id) (%read-restoring-note location)
    (if restoring
        (values :restoring id)
        (let ((note (%log-note-kind location))
              (stop (%marker-stop-kind location)))
          (values (cond ((eq note :now) :log-in-doubt-now)
                        ((eq stop :power-loss) :power-loss)
                        ((eq note :before) :log-in-doubt)
                        (t stop))
                  nil)))))

;;; Whether a checkpoint can be restored from.

(defun log-starts-above-at (directory)
  "What COMMIT-LOG-STARTS-ABOVE would answer for the log in DIRECTORY,
which is not open: the id below which a reader would miss a record.
NIL when it holds no whole segment.  Reads, and writes nothing."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (oldest (and (probe-file directory)
                      (first (%segment-files directory)))))
    (when oldest
      (destructuring-bind (id . file) oldest
        (%call-with-segment-fd
         file +o-rdonly+
         (lambda (fd)
           (when (%read-segment-header fd id)
             (let ((lowest 0))
               (block first-record
                 (%scan-segment fd +log-header-size+
                                (%posix-file-size-fd fd) 0
                                (lambda (record-id kind body)
                                  (declare (ignore kind body))
                                  (setf lowest record-id)
                                  (return-from first-record))))
               (if (plusp lowest)
                   (min (1- id) (1- lowest))
                   (1- id))))))))))

(defparameter *checkpoint-tables*
  '("vertex/" "edge/" "ve-index-in/" "ve-index-out/" "vev-index/")
  "The hash tables of a store on disk, each four files.")

(defparameter *table-files*
  '("struct.dat" "config.dat" "table.dat" "overflow.dat"))

(defun %checkpoint-mark (root)
  "The id that the mark file of the checkpoint at ROOT holds, or NIL."
  (ignore-errors
   (with-open-file (in (uiop:parse-native-namestring
                        (concatenate 'string root "transaction-id.dat"))
                       :element-type '(unsigned-byte 8))
     (let ((octets (make-byte-vector 8)))
       (and (= 8 (read-sequence octets in))
            (deserialize-uint64 octets 0))))))

(defun %checkpoint-sound-p (location id)
  "True when LOCATION's checkpoint ID passes what can be checked of it:
its mark file holds ID, and each file a store cannot open without is
there and opens; for a memory graph's, which holds the files beside an
image, the mark alone.  A file cut short after the checkpoint was
flushed is not seen: a checkpoint keeps no list of lengths."
  (let ((root (%checkpoint-root location id)))
    (flet ((there-p (name)
             (%posix-openable-file-p (concatenate 'string root name))))
      (and (eql id (%checkpoint-mark root))
           (or (probe-file (%store-file location "graph.img"))
               (and (every #'there-p
                           '("heap.dat" "indexes.dat" "schema.dat"))
                    (every (lambda (table)
                             (every (lambda (file)
                                      (there-p (concatenate
                                                'string table file)))
                                    *table-files*))
                           *checkpoint-tables*)))))))

(defun usable-checkpoint (location)
  "The id of the checkpoint that the store at LOCATION can be restored
from, or NIL and why not: :NONE, no whole checkpoint; :DAMAGED, it
does not pass %CHECKPOINT-SOUND-P; :LOG-STARTS-ABOVE, the log does not
reach back to it, or there is none: an engine before checkpoints let
it go; :LOG-DAMAGED, the log cannot be read through; :OLDER-THAN-IMAGE,
of a memory graph; :UNLOGGED-CHANGE, a change without a log record was
begun since
it was taken, and then the id is the third value.  Clears what a cut
checkpoint left first (%SWEEP-CHECKPOINTS)."
  (let ((id (%sweep-checkpoints location)))
    (cond ((null id) (values nil :none))
          ((not (%checkpoint-sound-p location id))
           (values nil :damaged))
          ((let ((starts (log-starts-above-at
                          (%store-file location "tx/"))))
             (or (null starts) (< id starts)))
           (values nil :log-starts-above))
          ;; The whole log, before a file is replaced: the files may
          ;; hold what a log with a fault cannot bring back.
          ((handler-case
               (progn (check-commit-log-readable
                       (%store-file location "tx/"))
                      nil)
             (commit-log-damaged-error () t))
           (values nil :log-damaged))
          ;; A memory graph's replay starts at its image: files older
          ;; than the image would lack what the image holds.
          ((and (probe-file (%store-file location "graph.img"))
                (let ((position (%memory-image-position-at location)))
                  (or (null position) (< id position))))
           (values nil :older-than-image))
          ((/= (unlogged-count (%checkpoint-root location id) :held t)
               (unlogged-count location))
           (values nil :unlogged-change id))
          (t id))))

(defun %memory-image-position-at (location)
  "The position of the memory graph's image at LOCATION, or NIL when it
cannot be read.  A native image has it in its head, the eight octets
after its magic and version; a cl-store image holds it inside, and is
read whole for it: the open after a power loss reads such an image
twice."
  (let ((file (%store-file location "graph.img")))
    (ignore-errors
     (let ((version (%image-version file)))
       (if (and version (/= version +store-image-version+))
           (with-open-file (in file :element-type '(unsigned-byte 8))
             (when (<= 16 (file-length in))
               (file-position in 8)
               (loop for i below 8
                     sum (ash (read-byte in) (* 8 i)))))
           (or (getf (%restore-node-image file) :highest-tx-id) 0))))))

(defun %device-store-p (location)
  "True when the files at LOCATION are a device's, whatever role its
opener names: it has pulled, or pushed, or was restored as one.  What a
device pulled has no log record: only an open as a device, whose next
sync is a full one, restores such a store (GH #10121)."
  (and (some (lambda (name) (probe-file (%store-file location name)))
             '("pull-cursor.dat" "pull-pending.dat" "push-ack.dat"
               "resync-needed.dat"))
       t))

;;; The restore (the design's section 6).

(defvar *restore-cut* nil
  "Tests: a function called with a step's number after each step of
RESTORE-FROM-CHECKPOINT.  It leaves by THROW where a power loss or a
kill would come.")

(defun %restore-step (step)
  (when *restore-cut*
    (funcall *restore-cut* step)))

(defun %restorable-files (location except)
  "=> the files under LOCATION that a restore replaces: those a
checkpoint holds, but the names of EXCEPT and what this process cannot
open, a link that leads nowhere aside; and the directories walked,
LOCATION last."
  (multiple-value-bind (files directories) (%held-files location)
    (let ((root (%store-root location)))
      (values (remove-if-not
               (lambda (file)
                 (and (not (member (subseq file (length root)) except
                                   :test #'string=))
                      (or (%posix-readlink file)
                          (%posix-openable-file-p file))))
               files)
              directories))))

(defun %octets-of (files)
  (loop for file in files
        sum (or (ignore-errors (%posix-allocated-size file)) 0)))

(defun %check-restore-room (location id except)
  "Signal DISK-ROOM-LOW-ERROR when the volume of LOCATION is known to
lack the room that checkpoint ID's files need, and a tenth more,
beyond what the files they replace give back.  Nothing is touched.
Where the system has clones the files they replace give back nothing
that can be counted on: a checkpoint's files there share their blocks
with the store's, and a block goes free only when both are gone (GH
#10128)."
  (let ((room (ignore-errors (%volume-room (%store-root location)))))
    (when room
      (let ((needed (ceiling (* 11 (%held-octets
                                    (%checkpoint-root location id)))
                             10))
            (freed (if (%posix-clones-files-p)
                       0
                       (%octets-of
                        (%restorable-files location except)))))
        (when (< (+ room freed) needed)
          (error 'disk-room-low-error :location location
                                      :room (+ room freed)
                                      :needed needed))))))

(defun %delete-held-files (location except)
  "Delete the files under LOCATION that a restore replaces, and the
directories that are empty then."
  (multiple-value-bind (files directories)
      (%restorable-files location except)
    (dolist (file files)
      (%delete-file (uiop:parse-native-namestring file)))
    (dolist (directory (butlast directories))
      (ignore-errors (%posix-rmdir (%unslashed directory))))))

(defun restore-from-checkpoint (location id &key except (from-step 1))
  "Replace the files of the store at LOCATION that a checkpoint holds,
but the names of EXCEPT, by those of its checkpoint ID.  Nothing of the
store is open or mapped, and no gate is there to enter.  1: the room is
asked, and the note checkpoints/restoring written and flushed.  2: the
files are deleted.  3: the checkpoint's are copied in, and each flushed
with its directory.  4: the marker of this boot is written and flushed,
and the note checkpoints/restored; then the log's note of doubt and
the restore's first note are taken away.
FROM-STEP 2 is for an open that found the note.  A power loss or a kill
at any step is met by the next open, which restores again.  => ID.
The log, the dumps, the checkpoint itself and the rest of
*UNHELD-NAMES* are not touched."
  (let ((root (%store-root location)))
    (log:warn "Restoring ~A from its checkpoint ~(~16,'0X~)."
              location id)
    (when (<= from-step 1)
      (%check-restore-room location id except)
      (%write-restoring-note location id)
      (%restore-step 1))
    (%delete-held-files location except)
    (%restore-step 2)
    (%copy-held-files (%checkpoint-root location id) root id
                      :except except)
    (flush-store-files location)
    (%restore-step 3)
    ;; The marker first: a store whose log fell in doubt after a close
    ;; has none, and would read as closed cleanly once the notes go.
    (%write-marker location)
    ;; For the open that completes on these files, this one or a
    ;; later: it is the one that says they were restored.
    (%write-restore-note location "restored" id)
    (let ((doubt (%store-file location
                              (concatenate 'string "tx/"
                                           *log-in-doubt-name*))))
      (when (probe-file doubt)
        (%delete-file doubt)
        (%posix-fsync-directory
         (%native-path (%store-file location "tx/")))))
    (%delete-file (uiop:parse-native-namestring
                   (%restoring-note location)))
    (%posix-fsync-directory (%checkpoints-root location))
    (%restore-step 4)
    id))

(defun %checkpoint-of-cut-restore (location note-id)
  "The id of the checkpoint that a restore of LOCATION which was cut is
made from again.  Signals when it is gone: the files are part deleted,
and nothing here can mend them."
  (let ((id (%sweep-checkpoints location)))
    (unless (and id
                 (or (null note-id) (eql id note-id))
                 (%checkpoint-sound-p location id))
      (error 'no-whole-checkpoint-error
             :location location :found :restoring
             :why (if id :damaged :none)))
    id))

(defun restore-at-open (location recover-p &key device-p except)
  "What an open of the store at LOCATION does before it reads a file of
it (the plan's decisions 1 to 3 and 10).  RECOVER-P is the caller's own
word to recover.  A restore that was cut is made again; after a power
loss, or with a log in doubt since an earlier boot, the store is
restored from its checkpoint when it has one that can be used.  =>
the checkpoint's id, or NIL when nothing was restored and the open goes
on as it did before.  Signals STORE-NOT-CLOSED-CLEANLY-ERROR for a cut
restore without RECOVER-P, UNLOGGED-CHANGE-ERROR (restarts
RESTORE-ANYWAY and TRUST-FILES), and under *REFUSE-UNTRUSTED-FILES*
NO-WHOLE-CHECKPOINT-ERROR (restart TRUST-FILES, after a power loss).
A device's store is restored for an opener that is a device
(DEVICE-P), and for no other (%DEVICE-STORE-P): its caller then marks
it (%MARK-DEVICE-RESTORED, GH #10121)."
  (multiple-value-bind (finding note-id) (store-open-finding location)
    (flet ((restore (id &optional (from-step 1))
             (restore-from-checkpoint location id :except except
                                                  :from-step from-step)))
      (case finding
        (:restoring
         (unless recover-p
           (error 'store-not-closed-cleanly-error :location location
                                                  :found :restoring))
         (restore (%checkpoint-of-cut-restore location note-id) 2))
        ((:power-loss :log-in-doubt)
         (when (and recover-p
                    (or device-p
                        (not (%device-store-p location))))
           (multiple-value-bind (id why behind)
               (usable-checkpoint location)
             (cond
               (id (restore id))
               ((eq why :unlogged-change)
                (restart-case
                    (error 'unlogged-change-error
                           :location location
                           :checkpoint (unlogged-count
                                        (%checkpoint-root location
                                                          behind)
                                        :held t)
                           :now (unlogged-count location))
                  (restore-anyway ()
                    :report "Restore from the checkpoint all the same."
                    ;; The change is undone by it: the checkpoint is
                    ;; behind nothing then.  First, so that a cut of
                    ;; the restore does not ask again.
                    (%write-unlogged
                     location nil
                     (unlogged-count (%checkpoint-root location behind)
                                     :held t))
                    (restore behind))
                  (trust-files ()
                    :report "Go on with the files as they are."
                    nil)))
               ((not *refuse-untrusted-files*) nil)
               ((eq finding :log-in-doubt)
                (error 'no-whole-checkpoint-error
                       :location location :found finding :why why))
               (t
                (restart-case
                    (error 'no-whole-checkpoint-error
                           :location location :found finding
                           :why why)
                  (trust-files ()
                    :report "Go on with the files as they are."
                    nil)))))))
        (t nil)))))
