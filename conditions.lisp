(in-package :graph-db)

(define-condition slave-auth-error (error)
  ((reason :initarg :reason)
   (host :initarg :host))
  (:report (lambda (error stream)
             (with-slots (reason host) error
               (format stream "Slave auth error ~A: ~A." host reason)))))

(define-condition transaction-error (error)
  ((reason :initarg :reason))
  (:report (lambda (error stream)
             (with-slots (reason) error
               (format stream "Transaction error: ~A." reason)))))

(define-condition transaction-file-id-mismatch (transaction-error)
  ((file :initarg :file :reader mismatch-file)
   (header-id :initarg :header-id :reader header-id)
   (filename-id :initarg :filename-id :reader filename-id))
  (:documentation "Recovery met a .txn file whose header id is neither 0
nor its filename's id: the file was renamed or does not belong to this
store (#422).")
  (:report (lambda (error stream)
             (with-slots (file header-id filename-id) error
               (format stream "Transaction file ~A carries id ~16,'0X in ~
its header but ~16,'0X in its name: the file was renamed or does not ~
belong to this store (#422)."
                       (namestring file) header-id filename-id)))))

(define-condition transaction-file-patch-error (transaction-error)
  ((file :initarg :file :reader patch-file)
   (transaction-id :initarg :transaction-id :reader patch-transaction-id)
   (cause :initarg :cause :reader patch-cause))
  (:documentation "No longer signalled: the id is written into the .txn
file's header before the commit point, so a failure there leaves the
transaction uncommitted (#537).  In 5.0 and 5.1 it meant: committed and
applied, but writing the id afterwards failed (#422).")
  (:report (lambda (error stream)
             (with-slots (file transaction-id cause) error
               (format stream "Transaction ~16,'0X is committed and ~
applied, but its file ~A could not be patched with its id: ~A (#422)."
                       transaction-id (namestring file) cause)))))

(define-condition cross-graph-transaction-error (error)
  ((node :initarg :node)
   (transaction-graph :initarg :transaction-graph)
   (node-graph :initarg :node-graph))
  (:report (lambda (error stream)
             (with-slots (node transaction-graph node-graph) error
               ;; NODE is a full node object on the write path but a raw id
               ;; byte vector on the read path (GH #53); STRING-ID has a
               ;; method for both, so use it rather than printing the array.
               (format stream "Cross-graph access in a read-write transaction: ~
node ~A belongs to ~A but the transaction is on ~A. A read-write transaction ~
is single-graph; use one transaction per graph."
                       (string-id node) (and node-graph (graph-name node-graph))
                       (and transaction-graph (graph-name transaction-graph)))))))

(define-condition serialization-error (error)
  ((instance :initarg :instance)
   (reason :initarg :reason))
  (:report (lambda (error stream)
             (with-slots (instance reason) error
               (format stream "Serialization failed for ~a because of ~a."
                       instance reason)))))

(define-condition deserialization-error (error)
  ((instance :initarg :instance)
   (reason :initarg :reason))
  (:report (lambda (error stream)
             (with-slots (instance reason) error
               (format stream "Deserialization failed for ~a because of ~a."
                       instance reason)))))

(define-condition duplicate-node-class-error (error)
  ;; One CL class namespace, per-graph schemas: a second graph reusing a name
  ;; would silently clobber the first class's slots (GH #53).
  ((name :initarg :name) (existing-graph :initarg :existing-graph)
   (new-graph :initarg :new-graph))
  (:report (lambda (error stream)
             (with-slots (name existing-graph new-graph) error
               (format stream "Node class ~A is already defined for graph ~A; ~
cannot redefine it for ~A. Class names are global; remove the old definition ~
to re-home it." name existing-graph new-graph)))))

(define-condition system-directory-required (error)
  ;; *SYSTEM-DIRECTORY* is where the type-id registry lives; a store opened
  ;; without one would mint ids no other store in the system agrees with
  ;; (GH #186).
  ((operation :initarg :operation :initform nil
              :reader system-directory-required-operation))
  (:report (lambda (error stream)
             (format stream "~@[~A: ~]GRAPH-DB:*SYSTEM-DIRECTORY* is NIL. ~
Type-ids are assigned from the system-wide registry that lives there, so a ~
store cannot be created or opened without it.  Bind or SETF ~
*SYSTEM-DIRECTORY* to your system's directory (GH #186)."
                     (system-directory-required-operation error)))))

(define-condition store-not-closed-cleanly-error (error)
  ;; A .dirty marker under LOCATION means a live holder or a crashed
  ;; store; OPEN-GRAPH and MAKE-GRAPH both refuse on it (GH #246).
  ;; FOUND is what STORE-STOP-KIND read there (GH #10118).
  ((location :initarg :location
             :reader store-not-closed-location)
   (found :initarg :found :initform :killed
          :reader store-not-closed-found))
  (:report (lambda (error stream)
             (let ((dirty (format nil "~A.dirty"
                                  (store-not-closed-location error))))
               (case (store-not-closed-found error)
                 (:restoring
                  (format stream "A restore of the store at ~A from its ~
checkpoint was cut.  Reopen it with :IF-NOT-CLOSED :RECOVER: the restore ~
is made again, and the log replayed above the checkpoint."
                          (store-not-closed-location error)))
                 (:power-loss
                  (format stream "~A exists, and is of another boot: the ~
machine went down while the store was open.  Its files may be torn, and ~
taking the marker away by hand would vouch for them.  Reopen with ~
:IF-NOT-CLOSED :RECOVER: the store is then restored from its checkpoint ~
and its log replayed above it.  Where it has no checkpoint that open goes ~
on with the files as they are and says so (FILES-NOT-TRUSTED-WARNING); ~
then a backup is the safe way." dirty))
                 (t
                  (format stream "~A exists; graph not closed properly.  ~
Run recovery -- the procedure is: delete ~A and reopen; OPEN-GRAPH ~
then runs recovery itself.  A caller that knows no live process holds ~
the store may instead reopen with :IF-NOT-CLOSED :RECOVER."
                          dirty dirty)))))))

(define-condition files-not-trusted-warning (warning)
  ;; An open goes on with files that a power loss may have torn: there
  ;; is no checkpoint to restore yet (GH #10118; the checkpoint design,
  ;; section 16, point 4).
  ((location :initarg :location :reader files-not-trusted-location)
   (found :initarg :found :reader files-not-trusted-found))
  (:report (lambda (c stream)
             (format stream "~A was open when the machine went down (its ~
marker is of another boot, or this machine has no boot identity).  Its ~
files may be torn; the open goes on with them as after a killed process."
                     (files-not-trusted-location c)))))

(define-condition no-whole-checkpoint-error (error)
  ;; An open has reason not to trust a store's files and no checkpoint
  ;; to restore them from (GH #10120; the checkpoint design, 6).
  ((location :initarg :location :reader no-whole-checkpoint-location)
   (found :initarg :found :reader no-whole-checkpoint-found)
   (why :initarg :why :initform :none :reader no-whole-checkpoint-why))
  (:report
   (lambda (c stream)
     (let ((location (no-whole-checkpoint-location c))
           (reason (ecase (no-whole-checkpoint-why c)
                     (:none "It has no checkpoint to restore from.")
                     (:damaged "Its checkpoint is damaged.")
                     (:log-starts-above
                      "Its log does not reach back to its checkpoint: ~
an engine before checkpoints let the records between go.")
                     (:log-damaged
                      "Its log cannot be read through, so a restore ~
could not bring back what the files hold.")
                     (:older-than-image
                      "Its checkpoint is older than its image.")
                     (:unlogged-change
                      "Its checkpoint is older than a change that no ~
log record says."))))
       (case (no-whole-checkpoint-found c)
         (:restoring
          (format stream "A restore of the store at ~A was cut, and the ~
checkpoint it was made from cannot be used again.  ~?  Restore the store ~
from a backup." location reason nil))
         (:log-in-doubt
          (format stream "A flush of the commit log of ~A failed, and ~
the log may be behind the store's files.  ~?  Restore the store from a ~
backup." location reason nil))
         (t
          (format stream "~A was open when the machine went down, and ~
its files may be torn.  ~?  Restore the store from a backup; or, to go ~
on with the files as they are, invoke the restart TRUST-FILES."
                  location reason nil)))))))

(define-condition unlogged-change-error (error)
  ;; A restore would undo a change that no log record says, and replay
  ;; the log over the store as it was before it (the design, 8).
  ((location :initarg :location :reader unlogged-change-location)
   (checkpoint :initarg :checkpoint :reader unlogged-change-checkpoint)
   (now :initarg :now :reader unlogged-change-now))
  (:report
   (lambda (c stream)
     (format stream "~A was open when the machine went down, and its ~
checkpoint was taken before a change that no log record says: a vector ~
segment's reset, a deleted view, or a dump replayed into it (~D such ~
change~:P begun, ~D in the checkpoint).  A restore would undo it and ~
replay the log over the store as it was before.  Take a checkpoint ~
after such a change to clear this.  Restore the store from a backup; or ~
invoke the restart RESTORE-ANYWAY, to restore from the checkpoint all ~
the same, or TRUST-FILES, to go on with the files as they are."
             (unlogged-change-location c)
             (unlogged-change-now c)
             (unlogged-change-checkpoint c)))))

(define-condition store-restored-warning (warning)
  ;; An open put a store back from its checkpoint (the design, 6).
  ((location :initarg :location :reader store-restored-location)
   (checkpoint :initarg :checkpoint :reader store-restored-checkpoint)
   (replayed :initarg :replayed :reader store-restored-replayed))
  (:report
   (lambda (c stream)
     (format stream "~A was restored from its checkpoint ~(~16,'0X~), ~
and ~D record~:P of its log replayed above it: it was open when the ~
machine went down, or a flush of its log had failed.  A restore left ~
its conflicts, rejections, policy and migration record as they were."
             (store-restored-location c)
             (store-restored-checkpoint c)
             (store-restored-replayed c)))))

(define-condition checkpoint-inside-write-error (error)
  ;; A checkpoint waits for every writer, so one asked for by a writer
  ;; would wait for itself (GH #10119; the checkpoint design, 5).
  ()
  (:report (lambda (c stream)
             (declare (ignore c))
             (format stream "A checkpoint, or a close while one is ~
being taken, was asked for from inside a write of the same store (a ~
view's map function during a rebuild, a commit's validator), or by a ~
thread that holds the store's transaction manager lock.  Ask for it ~
once the write is done."))))

(define-condition gate-order-error (error)
  ;; The tests' tripwire: a thread entered a store's gate with one of
  ;; the store's locks in hand (store-gate.lisp, GH #10119).
  ((lock :initarg :lock :reader gate-order-lock)
   (graph :initarg :graph :reader gate-order-graph))
  (:report (lambda (c stream)
             (format stream "A thread entered the gate of ~A while it ~
held the store's ~A.  The gate is entered first: a thread that waited ~
there with that lock would stop the store's readers."
                     (gate-order-graph c) (gate-order-lock c)))))

(define-condition gate-passed-error (error)
  ;; The tests' tripwire: a held file of a store was written while a
  ;; checkpoint held the store's gate closed (GH #10119).
  ((path :initarg :path :initform nil :reader gate-passed-path)
   (files :initarg :files :initform nil :reader gate-passed-files))
  (:report (lambda (c stream)
             (format stream "A store's file was written while a ~
checkpoint held the store's gate closed: ~A.  Its writer does not ~
enter the gate (docs/codebase-notes.md)."
                     (or (gate-passed-path c)
                         (format nil "~{~A~^, ~}"
                                 (gate-passed-files c)))))))

(define-condition unfinished-peer-op-error (error)
  ;; An open that is no peer's cannot record a peer's op as applied, nor
  ;; keep its stamps and its author (GH #10115).  The restart
  ;; APPLY-UNRECORDED finishes it all the same.
  ((name :initarg :name :reader unfinished-peer-op-error-name)
   (id :initarg :id :reader unfinished-peer-op-error-id))
  (:report (lambda (error stream)
             (format stream "~A has an op of a hub or a device to ~
finish, transaction ~D, and is not being opened as a peer.  Open it in ~
its own role first, with :IF-NOT-CLOSED :RECOVER.  This open would apply ~
the op's writes and not record it as applied, so it would be applied ~
again when it is pushed again, and its field stamps would be lost.  For ~
a copy that will not be a peer's again, the restart APPLY-UNRECORDED ~
does that."
                     (unfinished-peer-op-error-name error)
                     (unfinished-peer-op-error-id error)))))

;; A store's files under LOCATION: MAKE-GRAPH and MAKE-MEMORY-GRAPH
;; refuse rather than build over it (GH #587).
(define-condition store-already-exists-error (error)
  ((location :initarg :location
             :reader store-already-exists-location))
  (:report (lambda (error stream)
             (format stream "~A already holds a store; open it with ~
OPEN-GRAPH (OPEN-MEMORY-GRAPH for a memory graph), or make the graph ~
elsewhere." (store-already-exists-location error)))))

(define-condition dirty-marker-already-gone-warning (warning)
  ;; Named, not a bare string WARN, so a caller or test can HANDLER-BIND
  ;; on it specifically (GH #246; convention per GH #170's
  ;; RECOVERY-POLICY-MISMATCH-WARNING).
  ((location :initarg :location
             :reader dirty-marker-already-gone-location))
  (:report (lambda (c s)
             (format s "CLOSE-GRAPH ~A: the .dirty marker was already ~
gone (deleted mid-session, or a bug); the close itself completed ~
(GH #246)."
                     (dirty-marker-already-gone-location c)))))

(define-condition flush-failed-warning (warning)
  ;; MUNMAP-FILE signals it; CLOSE-GRAPH collects them (GH #10021).
  ((path :initarg :path :reader flush-failed-path))
  (:report (lambda (c s)
             (format s "~A was closed, but what was written to it last ~
may not be on disk." (flush-failed-path c)))))

(define-condition close-lost-writes-error (error)
  ;; The close is complete; .dirty stays (GH #10021).
  ((location :initarg :location :reader close-lost-writes-location)
   (files :initarg :files :reader close-lost-writes-files))
  (:report (lambda (c s)
             (format s "~A is closed, but not all of it could be saved ~
\(~{~A~^, ~}): what was written since it was last closed cleanly may be ~
missing.  Its disk may be full or failing.  The store stays marked as not ~
closed cleanly.  Recovery does not bring such writes back; if they matter, ~
restore a backup."
                     (close-lost-writes-location c)
                     (close-lost-writes-files c)))))

(define-condition dirty-marker-left (condition)
  ((location :initarg :location :reader dirty-marker-left-location)
   (cause :initarg :cause :reader dirty-marker-left-cause)))

(define-condition dirty-marker-left-warning (dirty-marker-left warning)
  ;; DETACH-STORE's, whose caller has a handle all the same (GH #10009).
  ()
  (:report (lambda (c s)
             (format s "~A is detached, closed and saved, but its .dirty ~
marker could not be deleted: ~A.  Delete the marker by hand, or ~
REATTACH-STORE refuses the store (GH #10009)."
                     (dirty-marker-left-location c)
                     (dirty-marker-left-cause c)))))

(define-condition dirty-marker-left-error (dirty-marker-left error)
  ()
  (:report (lambda (c s)
             (format s "~A is closed and saved, but its .dirty marker ~
could not be deleted: ~A.  Delete the marker by hand, or the next open ~
refuses the store (GH #10021)."
                     (dirty-marker-left-location c)
                     (dirty-marker-left-cause c)))))

(define-condition disk-room-low-error (error)
  ;; CHECK-DISK-ROOM: nothing was written (GH #10008).
  ((location :initarg :location :reader disk-room-low-location)
   (room :initarg :room :reader disk-room-low-room)
   (needed :initarg :needed :reader disk-room-low-needed))
  (:report (lambda (c s)
             (format s "The disk of ~A has ~D MB free and ~D MB are needed ~
(*MINIMUM-DISK-ROOM*, and room for what is to be written), so nothing was ~
changed.  Free some space and try again."
                     (disk-room-low-location c)
                     (floor (disk-room-low-room c) (* 1024 1024))
                     (ceiling (disk-room-low-needed c) (* 1024 1024))))))

(define-condition write-during-commit-error (error)
  ;; %CHECK-NOT-COMMITTING, %COMMIT (GH #10053).  OPERATION is :MAKE, :SET,
  ;; :SAVE, :DELETE or :COMMIT; SLOT is NIL unless it is :SET.
  ((operation :initarg :operation :reader write-during-commit-error-operation)
   (node :initarg :node :initform nil :reader write-during-commit-error-node)
   (slot :initarg :slot :initform nil :reader write-during-commit-error-slot))
  (:report (lambda (c s)
             (format s "A function that a commit calls may only read, and ~
this one was to ~A.  A view's map and reduce functions, a :CANONICALIZE or ~
:CURRENT-P function, a NODE-GEOMETRY method and a commit validator are such ~
functions."
                     (let ((node (write-during-commit-error-node c)))
                       (ecase (write-during-commit-error-operation c)
                         (:make (format nil "make the node ~A" node))
                         (:set (format nil "set ~A of ~A"
                                       (write-during-commit-error-slot c)
                                       node))
                         (:save (format nil "save ~A" node))
                         (:delete (format nil "delete ~A" node))
                         (:commit "commit another transaction to the same ~
store")))))))

(define-condition index-entry-error (error)
  ;; CHECK-INDEX-ENTRY, CHECK-ENTRY-ORDER: nothing was written (GH #10043).
  ;; PLACE is (KIND CLASS NAME); REASON is :NO-ORDER, :NOT-STORABLE or
  ;; :TOO-LARGE; DETAIL says more, or is NIL.
  ((key :initarg :key :reader index-entry-error-key)
   (place :initarg :place :reader index-entry-error-place)
   (reason :initarg :reason :reader index-entry-error-reason)
   (detail :initarg :detail :initform nil :reader index-entry-error-detail))
  (:report (lambda (c s)
             (destructuring-bind (kind class name) (index-entry-error-place c)
               (let* ((*print-length* 8) (*print-level* 3) (*print-pretty* nil)
                      (key (prin1-to-string (index-entry-error-key c))))
                 (format s "Nothing was changed: ~A~:[~;...~] cannot be a ~
key of the ~(~A~) ~S of ~S.  ~A~@[ (~A)~]"
                         (subseq key 0 (min 80 (length key)))
                         (> (length key) 80)
                         (substitute #\Space #\- (string kind)) name class
                         (ecase (index-entry-error-reason c)
                           (:no-order "It, or a part of it, has no order.")
                           (:not-storable "It, or its value, cannot be stored.")
                           (:too-large "It is too long for a B+ tree."))
                         (index-entry-error-detail c)))))))

(define-condition older-transaction-unsettled-error (error)
  ;; SETTLE-UNMARKED-FILES: nothing was written (GH #10029).
  ((file :initarg :file :reader older-transaction-file)
   (cause :initarg :cause :reader older-transaction-cause))
  (:report (lambda (c s)
             (format s "Nothing was changed: the log file ~A of an older ~
transaction can be neither marked nor deleted (~A), and an open would apply ~
it again over anything newer.  Free the file and try again."
                     (older-transaction-file c)
                     (older-transaction-cause c)))))

(define-condition store-registry-conflict (error)
  ;; A store's persisted type-ids and the image registry disagree, and no
  ;; open, write or handshake may paper over it: the losing id is already in
  ;; every node head of its type (GH #186, spec §10.1).
  ((location :initarg :location :initform nil
             :reader store-registry-conflict-location)
   ;; :NAME-AT-TWO-IDS, :ID-AT-TWO-NAMES or :STALE-ID -- see the report.
   (reason :initarg :reason :reader store-registry-conflict-reason)
   (type-name :initarg :type-name :initform nil
              :reader store-registry-conflict-type-name)
   (parent :initarg :parent :reader store-registry-conflict-parent)
   (store-id :initarg :store-id :reader store-registry-conflict-store-id)
   (registry-id :initarg :registry-id :initform nil
                :reader store-registry-conflict-registry-id)
   (holder :initarg :holder :initform nil
           :reader store-registry-conflict-holder))
  (:report
   (lambda (error stream)
     (with-slots (location reason type-name parent store-id registry-id
                  holder)
         error
       (format stream "The store~@[ at ~A~] disagrees with this system's ~
type registry.  " location)
       (ecase reason
         (:name-at-two-ids
          (format stream "~(~A~) type ~S: the store uses id ~D, the registry ~
says ~D."
                  parent type-name store-id registry-id))
         (:id-at-two-names
          (format stream "~(~A~) id ~D: the store uses it for ~S, the ~
registry gives it to ~S."
                  parent store-id type-name holder))
         (:stale-id
          (format stream "~(~A~) id ~D is held by orphaned metadata~@[ for ~
~S~] -- the store's own name lookup no longer returns it -- and it is above ~
every id the registry has assigned, so the registry would hand that id to ~
another type while nodes on disk still carry it."
                  parent store-id type-name)))
       (format stream "  Neither side may be changed here: the losing id is ~
already written into every node of its type.  Reconcile out of band -- ~
GRAPH-DB::REGISTRY-SEED-FROM-STORES to adopt a store's ids, then ~
GRAPH-DB::MIGRATE-GRAPH with :RENUMBER-P T for the stores it lists.  To ~
READ this store meanwhile, open it inside GRAPH-DB:WITH-SCHEMA-FROZEN ~
(GH #186).")))))

(define-condition frozen-graph-cannot-replicate (error)
  ;; A graph opened inside WITH-SCHEMA-FROZEN never had its persisted
  ;; type-ids checked against the registry, so it must not serve or stream
  ;; them: the peer type table describes the REGISTRY while node heads carry
  ;; the STORE's ids, and a contradicted store would corrupt a remote peer
  ;; (GH #186).
  ((graph-name :initarg :graph-name :initform nil
               :reader frozen-graph-cannot-replicate-graph-name)
   (location :initarg :location :initform nil
             :reader frozen-graph-cannot-replicate-location))
  (:report
   (lambda (error stream)
     (format stream "Graph ~S~@[ at ~A~] was opened inside ~
WITH-SCHEMA-FROZEN, so its type-ids were never reconciled with this system's ~
registry, and replication may not be started for it.  A frozen open is for ~
READING a store the registry contradicts; serving one would describe the ~
registry's ids on the wire while shipping the store's.  Reconcile it first ~
-- GRAPH-DB::REGISTRY-SEED-FROM-STORES, then GRAPH-DB::MIGRATE-GRAPH with ~
:RENUMBER-P T -- and open it normally (GH #186)."
             (frozen-graph-cannot-replicate-graph-name error)
             (frozen-graph-cannot-replicate-location error)))))

(define-condition stale-revision-error (error)
  ((instance :initarg :instance)
   (current-revision :initarg :current-revision)
   (stale-revision :initarg :stale-revision :initform nil)
   (current-epoch :initarg :current-epoch :initform nil)
   (stale-epoch :initarg :stale-epoch :initform nil))
  (:documentation "A write whose old node is not the live head: a copy of
an as-of result, a history entry, or a head held across a later commit
(GH #355); or of a node no longer there, as after a sync purged it, when
CURRENT-REVISION is NIL (GH #572).  Signalled at commit, before anything is
journaled; not retried.")
  (:report (lambda (error stream)
             (with-slots (instance current-revision stale-revision
                          current-epoch stale-epoch)
                 error
               (if current-revision
                   (format stream "Attempt to update ~A from stale ~
revision ~A (epoch ~A); the live head is revision ~A (epoch ~A).  Copy the ~
LIVE node and set its slots from what you read."
                           instance stale-revision stale-epoch
                           current-revision current-epoch)
                   (format stream "Attempt to update ~A from revision ~A ~
(epoch ~A), which is no longer in the graph: a sync purged it, or it was ~
removed."
                           instance stale-revision stale-epoch))))))

(define-condition duplicate-key-error (error)
  ((instance :initarg :instance)
   (key :initarg :key))
  (:report (lambda (error stream)
             (with-slots (instance key) error
               (format stream "Duplicate key ~S in ~S."
                       key instance)))))

(define-condition nonexistent-key-error (error)
  ((instance :initarg :instance)
   (key :initarg :key))
  (:report (lambda (error stream)
             (with-slots (instance key) error
               (format stream "Nonexistent key ~S in ~S."
                       key instance)))))

(define-condition node-already-deleted-error (error)
  ((node :initarg :node))
  (:report (lambda (error stream)
             (with-slots (node) error
               (format stream "Node ~A already deleted" node)))))

(define-condition vertex-already-deleted-error (node-already-deleted-error)
  ())

(define-condition edge-already-deleted-error (node-already-deleted-error)
  ())

(define-condition invalid-view-error (error)
  ((class-name :initarg :class-name)
   (view-name :initarg :view-name))
  (:report (lambda (error stream)
             (with-slots (class-name view-name) error
               (format stream
                       "No such graph view: ~A/~A"
                       class-name view-name)))))

;;; Spatial / GEOS conditions.  Defined in core (GEOS-free) so the refine seam
;;; and its callers can reference them whether or not the graph-db/geos add-on
;;; is loaded.

(define-condition geos-error (error)
  ((message :initarg :message :initform nil :reader geos-error-message))
  (:report (lambda (error stream)
             (format stream "GEOS error: ~A"
                     (or (geos-error-message error) "(no message)"))))
  (:documentation "Signalled when a GEOS operation fails or reports an error."))

(define-condition geos-required-for-operation (error)
  ((operation :initarg :operation :initform nil :reader geos-required-operation))
  (:report (lambda (error stream)
             (format stream
                     "Operation ~A requires the graph-db/geos add-on (libgeos_c), ~
which is not loaded/available."
                     (or (geos-required-operation error) "(unknown)"))))
  (:documentation "Signalled when an exact-topology operation has no
dependency-free fallback and GEOS is unavailable."))

(define-condition vector-segment-capacity-exhausted (error)
  ;; OWNER/SLOT identify the segment on the transaction path, which knows them;
  ;; PATH identifies it on the direct SEGMENT-PUT path (%SEG-GROW), which does
  ;; not.  Exactly one pair is populated, hence the initforms -- an unbound slot
  ;; here would make the report itself error, in the middle of an incident.
  ((owner :initarg :owner :initform nil :reader vsce-owner)
   (slot :initarg :slot :initform nil :reader vsce-slot)
   (path :initarg :path :initform nil :reader vsce-path)
   (required :initarg :required :reader vsce-required)
   (reserved :initarg :reserved :reader vsce-reserved)
   (needed-bytes :initarg :needed-bytes :reader vsce-needed-bytes)
   (reason :initarg :reason :initform nil :reader vsce-reason))
  (:report (lambda (c s)
             (format s "vector segment ~A: growing to hold ~D entries needs ~D bytes, ~
but its mmap reservation is ~D, and the mapping could not be re-reserved and ~
relocated into a larger window (~A). Normally a segment grows past its ~
reservation by relocating -- under its own write lock -- so this is not the ~
ordinary ceiling it used to be. If relocation is switched off, re-enable ~
GRAPH-DB:*SEGMENT-RELOCATE-ON-EXHAUSTION*; if it FAILED, the process is out of ~
address space (check RLIMIT_AS / `ulimit -v`, which counts reserved address ~
space even though it is PROT_NONE and MAP_NORESERVE). Reopening the graph also ~
recomputes the reservation from the file's current size, giving it the larger ~
of GRAPH-DB:*SEGMENT-MIN-RESERVATION* (16 GiB by default, and the floor that ~
actually applies to vector segment files) and ~
GRAPH-DB::*MMAP-RESERVATION-MULTIPLIER* times that size (8x by default). ~
GRAPH-DB::*MMAP-MIN-RESERVATION* is NOT consulted for segment files, so raising ~
it alone does nothing here."
                     (if (vsce-owner c)
                         (format nil "~A/~A" (vsce-owner c) (vsce-slot c))
                         (or (vsce-path c) "(unknown)"))
                     (vsce-required c)
                     (vsce-needed-bytes c) (vsce-reserved c)
                     (or (vsce-reason c) "no reason recorded"))))
  (:documentation "Signalled when a vector segment must grow past its mmap
reservation and cannot relocate to a larger one -- either because relocation is
switched off (*SEGMENT-RELOCATE-ON-EXHAUSTION*) or because it failed outright
 (address space exhausted / RLIMIT_AS).

WHERE IT IS SIGNALLED FROM, precisely -- the blanket \"pre-durability on the
transaction path\" this used to claim is not true of every case:

  * ENSURE-VECTOR-SEGMENT-CAPACITY (the normal transaction path) signals it
    PRE-DURABILITY, in the manager-locked region before
    FINALIZE-TX-PERSISTENCE, having changed nothing -- so the whole transaction,
    node write included, rolls back cleanly and no node is left without a
    segment entry.  That is the case this condition exists to make safe.
  * %SEG-GROW signals it directly for a NON-transactional writer -- a bare
    SEGMENT-PUT, REBUILD-VECTOR-SEGMENT-BATCHED -- where there is no transaction
    and \"pre-durability\" means nothing.  Such a signal carries PATH, not
    OWNER/SLOT.
  * It can also escape from INSIDE APPLY-TRANSACTION, i.e. POST-DURABILITY, in
    two residual cases the pre-flight cannot cover: a segment that does not
    exist yet (it is created inside apply, and one transaction inserting more
    vectors than the fresh reservation covers can exhaust it), and a segment
    whose capacity was consumed after the pre-flight by a concurrent lock-free
    mutator -- REBUILD-VECTOR-SEGMENT-BATCHED, which deliberately runs without
    the manager lock.  Both are narrow, both require relocation to be off or to
    fail, and both are documented at ENSURE-VECTOR-SEGMENT-CAPACITY.  Seeing
    this condition escape a commit rather than abort one means you are in one of
    them."))

;;; Store migration conditions (#636).
(define-condition store-migration-pending (error)
  ((location :initarg :location :reader store-migration-pending-location)
   (steps :initarg :steps :reader store-migration-pending-steps))
  (:report (lambda (c s)
             (format s "Store ~A has pending migrations: ~{~A~^, ~}"
                     (store-migration-pending-location c)
                     (store-migration-pending-steps c)))))

(define-condition store-migration-order-error (error)
  ((reason :initarg :reason :reader store-migration-order-error-reason)
   (step :initarg :step :initform nil
         :reader store-migration-order-error-step)
   (other :initarg :other :initform nil
          :reader store-migration-order-error-other))
  (:report (lambda (c s)
             (format s "Store migration order error (~S): step ~A~@[ / ~A~]"
                     (store-migration-order-error-reason c)
                     (store-migration-order-error-step c)
                     (store-migration-order-error-other c)))))

(define-condition store-migration-failed (error)
  ((step :initarg :step :reader store-migration-failed-step)
   (cause :initarg :cause :reader store-migration-failed-cause))
  (:report (lambda (c s)
             (format s "Store migration step ~A failed: ~A"
                     (store-migration-failed-step c)
                     (store-migration-failed-cause c)))))

(define-condition commit-log-damaged-error (error)
  ;; OPEN-COMMIT-LOG: a segment that is not the last (GH #10077).
  ((file :initarg :file :reader commit-log-damaged-file)
   (offset :initarg :offset :reader commit-log-damaged-offset)
   (detail :initarg :detail :initform nil
           :reader commit-log-damaged-detail))
  (:report (lambda (c s)
             (format s "The commit log's segment ~A is damaged at octet ~
~D~@[: ~A~].  It is not the last, so nothing was cut.  Restore the store ~
from a backup."
                     (commit-log-damaged-file c)
                     (commit-log-damaged-offset c)
                     (commit-log-damaged-detail c)))))

(define-condition commit-log-segment-gone-error (error)
  ;; MAP-COMMIT-LOG: a place in a segment that was retired, with a
  ;; record the reader has not had (GH #10080).
  ((segment :initarg :segment :reader commit-log-segment-gone-segment))
  (:report (lambda (c s)
             (format s "The commit log's segment ~D was retired before its ~
reader had all of it: the reader is to connect again."
                     (commit-log-segment-gone-segment c)))))

(define-condition log-behind-data-error (error)
  ;; OPEN-COMMIT-LOG: the note of a flush that failed is there (GH #10077).
  ((location :initarg :location :reader log-behind-data-location))
  (:report (lambda (c s)
             (format s "The commit log in ~A may be behind the store's ~
data: a flush of it failed, and what it had not flushed could not be ~
written again.  Restore the store from a backup; its slaves and devices ~
have to be synced whole."
                     (log-behind-data-location c)))))

(define-condition log-append-error (error)
  ;; COMMIT-LOG-APPEND: nothing was appended; the commit is refused (GH
  ;; #10077).
  ((cause :initarg :cause :reader log-append-cause))
  (:report (lambda (c s)
             (format s "Nothing was committed: the transaction's record ~
could not be appended to the commit log (~A)."
                     (log-append-cause c)))))

(define-condition commit-not-durable (error)
  ;; A flush of the commit log failed, or a record could not be cut off
  ;; again (GH #10077; spec, section 5).  The store has stopped.
  ((transaction-id :initarg :transaction-id :initform nil
                   :accessor commit-not-durable-transaction-id)
   (store :initarg :store :initform nil :accessor commit-not-durable-store)
   (cause :initarg :cause :reader commit-not-durable-cause))
  (:report (lambda (c s)
             (format s "Whether transaction ~:[~;~:*~D ~]~@[of ~A ~]stands ~
is not known until the store is open again: its commit log failed (~A).  ~
The store takes no more transactions; close it and open it."
                     (commit-not-durable-transaction-id c)
                     (commit-not-durable-store c)
                     (commit-not-durable-cause c)))))
