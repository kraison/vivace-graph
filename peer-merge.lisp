(in-package :graph-db)

;;; ===========================================================================
;;; Peer replication Branch B: the per-field conflict resolver (B2a).
;;;
;;; When a replica applies an AUTHORED update to a node it also holds, the field
;;; values may have diverged (the ETL laptop, the hub, and mobile peers all edit
;;; the same nodes).  This resolves that divergence field-by-field, dispatching on
;;; an app-declared BUCKET.  Domain semantics (which field is which bucket, what a
;;; SAFE value is) live in the downstream app's conflict policy; the engine
;;; supplies the mechanism -- the MERGE-POLICY
;;; seam, mirroring the DISCLOSABLE-P/EXPORT-PREDICATE seam.
;;;
;;; This file is the PURE core (no storage, no network): given the local node's
;;; data, the incoming op's new/old data, per-field Lamport stamps, and the
;;; policy, it produces the merged data + the stamps to persist + the conflicts to
;;; surface.  B2b/c/d wire in the stamp store, the policy slot, and the push
;;; transport that calls this.
;;;
;;; Buckets (design §11, as the app collapsed them in bucketing v1):
;;;   :create         new node by UUID -- never reaches the field resolver
;;;   :lww            (default) per-field last-writer-wins by (Lamport, origin)
;;;   :safety         BINARY safety class -- the app's SAFETY-MERGE decides the
;;;                   winner + whether to SURFACE (toward-danger auto-applies;
;;;                   only a release surfaces, keeping the dangerous local value)
;;;   :geometry       concurrent polygon/point edits SURFACE (never silent LWW)
;;;   :safety-surface edge-only in the app; no field case (folded to :geometry here)
;;; ===========================================================================

(defstruct (merge-policy (:constructor %make-merge-policy))
  "The app-supplied conflict contract the Branch B resolver dispatches through.
FIELD-BUCKET-FN is (NODE-TYPE SLOT) -> bucket keyword (default :lww).
SAFETY-MERGE-FN is (SLOT LOCAL INCOMING LOCAL-NEWER-P) -> (values WINNER SURFACE-P),
required once any field is bucketed :safety.
EDGE-BUCKET-FN is (EDGE-TYPE) -> bucket keyword (default :structural), consulted on an
authored EDGE DELETE at re-home; :safety-edge means a still-live safety-bearing edge's
removal SURFACES + is KEPT (B3-2)."
  (field-bucket-fn (lambda (type slot) (declare (ignore type slot)) :lww)
                   :type function)
  (safety-merge-fn nil)
  (edge-bucket-fn (lambda (edge-type) (declare (ignore edge-type)) :structural)
                  :type function))

(defun make-merge-policy (&key field-bucket safety-merge edge-bucket)
  "Build a MERGE-POLICY from the app's FIELD-BUCKET, SAFETY-MERGE and EDGE-BUCKET fns."
  (%make-merge-policy
   :field-bucket-fn (or field-bucket
                        (lambda (type slot) (declare (ignore type slot)) :lww))
   :safety-merge-fn safety-merge
   :edge-bucket-fn (or edge-bucket
                       (lambda (edge-type) (declare (ignore edge-type)) :structural))))

(defvar *field-merge* (make-merge-policy)
  "Every field goes by its later edit: the policy of a peer that sets none.")

(defun merge-policy-for (node graph)
  "The policy by which GRAPH merges an edit of NODE.  The application's is for
vertices: its FIELD-BUCKET may go by the slot's name alone (GH #566)."
  (or (and (vertex-p node) (merge-policy graph))
      *field-merge*))

(defun merge-policy-edge-bucket (policy edge-type)
  "The bucket the app assigns EDGE-TYPE (default :structural)."
  (funcall (merge-policy-edge-bucket-fn policy) edge-type))

(defstruct (peer-conflict (:constructor make-peer-conflict))
  "A surfaced field conflict retained for the app's review surface: on SLOT
(bucket BUCKET) of NODE-ID the merge KEPT KEPT-VALUE (authored by KEPT-ORIGIN) and
set aside LOSER-VALUE (authored by LOSER-ORIGIN at LOSER-LAMPORT).  OP-ID is the
incoming op that surfaced it (set by the apply/re-home caller; the idempotency key
with NODE-ID + SLOT).  RESOLVED-P is the app review-workflow flag (B3)."
  node-id slot bucket kept-value kept-origin loser-value loser-origin loser-lamport
  op-id (resolved-p nil))

(defun %alist-val (slot alist) (cdr (assoc slot alist)))

(defun peer-stamp-newer-p (a-lamport a-origin b-lamport b-origin)
  "Lexicographic (LAMPORT, ORIGIN): T iff stamp A is strictly later than B.  Origin
breaks a Lamport tie so every replica picks the same LWW winner (convergence).  A
NIL origin sorts lowest (an unstamped local field always loses a real op)."
  (cond ((> a-lamport b-lamport) t)
        ((< a-lamport b-lamport) nil)
        ((and a-origin b-origin)
         (let ((c (peer-compare-ids a-origin b-origin))) (> c 0)))
        (t (and a-origin (not b-origin)))))       ; stamped beats unstamped on a tie

(defun peer-compare-ids (a b)
  "Lexicographic byte compare of two 16-byte ids: -1 / 0 / 1."
  (dotimes (i 16 0)
    (let ((x (aref a i)) (y (aref b i)))
      (cond ((< x y) (return -1)) ((> x y) (return 1))))))

;;; ---------------------------------------------------------------------------
;;; B2b: the per-field (lamport . origin) stamp store.
;;;
;;; Behind this API: a map in memory, node-id -> alist (slot . (lamport .
;;; origin)).  On disk it is field-stamps.dat, the map printed whole at a close,
;;; and field-stamps.log, a record of each change since (GH #10041).  A commit's
;;; stamps are in its .txn file too, so a kill before they are logged loses
;;; none.  The node origins, below, are kept the same way.
;;; ---------------------------------------------------------------------------

(defparameter *peer-log-limit* (* 16 1024 1024)
  "The size in octets past which field-stamps.log or node-origins.log is
folded into its .dat file, once it is also the larger of the two.")

(declaim (notinline append-to-peer-log))
(defun append-to-peer-log (log octets)
  "Add OCTETS, a record, at the end of LOG, a PEER-LOG, which stays open.
=> its new size.  A record that is not written whole is taken out again:
what follows a part of one is never read."
  (when *tripwire-roots* (%tripwire-check (peer-log-file log)))
  (let* ((fd (or (peer-log-fd log)
                 (setf (peer-log-fd log)
                       (%posix-open (peer-log-file log)
                                    (logior +o-creat+ +o-wronly+)))))
         (end (%posix-lseek fd 0 2))
         (written nil))
    (unwind-protect
         (progn (%posix-write-octets fd octets)
                (setf written t))
      (unless written
        (ignore-errors (%posix-ftruncate fd end))))
    (+ end (length octets))))

(defun map-peer-log (fn file)
  "Call FN on each list in the log FILE, in order.  A part of a record at
its end, which a kill left, is cut off."
  (when (probe-file file)
    (let ((end 0) (size 0))
      (with-open-file (s file :element-type '(unsigned-byte 8))
        (setf size (file-length s))
        (loop
          (multiple-value-bind (list whole-p) (read-peer-record s)
            (unless whole-p (return))
            (funcall fn list)
            (setf end (file-position s)))))
      (when (< end size)
        (let ((fd (%posix-open file +o-wronly+)))
          (unwind-protect (%posix-ftruncate fd end)
            (%posix-close fd)))))))

(defun peer-file-size (file)
  (if (probe-file file)
      (with-open-file (s file :element-type '(unsigned-byte 8))
        (file-length s))
      0))

(defun log-peer-changes (graph record log file persist)
  "Add RECORD, of changes already in a table of GRAPH, to its LOG.
PERSIST writes the table whole to FILE, once LOG is long, or when a change
before could not be logged.  The caller holds the table's lock.  It never
signals: the op the changes are of is committed."
  (handler-case
      (if (peer-log-unlogged-p log)
          (funcall persist graph)
          (let ((size (append-to-peer-log log record)))
            (when (and (> size *peer-log-limit*)
                       (> size (peer-file-size file)))
              (funcall persist graph))))
    ;; The tests' tripwire is not a failed write: it goes on out
    ;; (store-gate.lisp, GH #10119).
    (gate-passed-error (c) (error c))
    (error (c)
      (setf (peer-log-unlogged-p log) t)
      (log:error "~A: ~A was not written (~A); a kill before the next ~
change or close loses it" (graph-name graph) (peer-log-file log) c))))

(defun forget-peer-log (log)
  "Close and delete LOG: the table it is of has been written whole."
  (close-peer-log log)
  (when (probe-file (peer-log-file log))
    (%delete-file (peer-log-file log)))
  (setf (peer-log-unlogged-p log) nil))

(defun ensure-field-stamps (graph)
  (or (field-stamps graph)
      (setf (field-stamps graph) (make-hash-table :test 'equalp))))

(defun node-field-stamps (graph node-id)
  "The alist slot -> (lamport . origin) of NODE-ID's stamps (a fresh copy; NIL if none)."
  (and (field-stamps graph)
       (with-recursive-lock-held ((field-stamps-lock graph))
         (copy-alist (gethash node-id (field-stamps graph))))))

(defun node-field-stamp (graph node-id slot)
  "(values LAMPORT ORIGIN) for SLOT of NODE-ID; (0 NIL) if unstamped."
  (let ((s (cdr (assoc slot (node-field-stamps graph node-id)))))
    (if s (values (car s) (cdr s)) (values 0 nil))))

(defun stamp-changes (stamps)
  "STAMPS, each (NODE-ID SLOT LAMPORT ORIGIN), or (NODE-ID) to drop a
node's, as APPLY-STAMP-CHANGES takes them."
  (let ((changes '()))
    (loop for (id slot lamport origin) in stamps
          for last = (first changes)
          do (cond ((null slot) (push (list id) changes))
                   ((and (rest last)
                         (equalp id (first last))
                         (eql lamport (second last))
                         (equalp origin (third last)))
                    (push slot (cdddr last)))
                   (t (push (list id lamport origin slot) changes))))
    (nreverse changes)))

(defun %put-stamp-change (table change)
  "Make CHANGE in TABLE.  => whether it was one."
  (destructuring-bind (id &optional lamport origin &rest slots) change
    (if (null slots)
        (remhash id table)
        (let ((alist (gethash id table)))
          (dolist (slot slots)
            (let ((pair (assoc slot alist)))
              (if pair
                  (setf (cdr pair) (cons lamport origin))
                  (setf alist (acons slot (cons lamport origin) alist)))))
          (setf (gethash id table) alist)
          t))))

;; Tests swap it, as APPEND-TO-PEER-LOG: see mmap.lisp for ECL.
(declaim (notinline apply-stamp-changes))
(defun apply-stamp-changes (graph changes &optional record)
  "Make CHANGES in GRAPH's field stamps and log them.  Each is (NODE-ID
LAMPORT ORIGIN . SLOTS): the slots were last written at (LAMPORT . ORIGIN)
on this replica; or (NODE-ID): the node's stamps go.  RECORD, when the
caller has it, is PEER-RECORD's of CHANGES."
  (when changes
    (with-recursive-lock-held ((field-stamps-lock graph))
      (let* ((table (ensure-field-stamps graph))
             (made (remove-if-not (lambda (change)
                                    (%put-stamp-change table change))
                                  changes)))
        (when made
          (log-peer-changes graph
                            (if (and record
                                     (= (length made) (length changes)))
                                record
                                (peer-record made))
                            (field-stamps-journal* graph)
                            (field-stamps-file graph)
                            #'persist-field-stamps))))))

(defun set-node-field-stamp (graph node-id slot lamport origin)
  "Record that SLOT of NODE-ID was last written at (LAMPORT . ORIGIN) on this replica."
  (apply-stamp-changes graph (list (list node-id lamport origin slot)))
  (values lamport origin))

(defun remove-node-field-stamps (graph node-id)
  "Drop all of NODE-ID's stamps (on purge/delete).  A plain graph has none."
  (when (field-stamps graph)
    (apply-stamp-changes graph (list (list node-id)))))

;;; Persistence (a printed snapshot at a close, and the log since; ids/origins
;;; as hex in the snapshot, so the form is portable + human-legible).

(defun replace-peer-file (file form &key flush)
  "Make FORM, printed, the contents of FILE.  A peer killed here has the
old contents or the new: a part cannot be read (GH #558).  The caller
holds the lock of what FILE keeps, and is past the store's gate.  With
FLUSH so has one that lost power: for a file that no checkpoint holds
(GH #10120)."
  (when *tripwire-roots* (%tripwire-check file))
  (let ((tmp (format nil "~A.tmp" (namestring file))))
    (with-open-file (s tmp :direction :output
                           :if-exists :supersede :if-does-not-exist :create)
      (with-standard-io-syntax
        (let ((*package* (find-package :graph-db)))
          (write form :stream s))))
    (when flush
      (%flush-written (%native-path (pathname tmp))))
    (%rename-file tmp file)
    (when flush
      (%posix-fsync-directory
       (%native-path (uiop:pathname-directory-pathname
                      (pathname file)))))))

(defgeneric field-stamps-file (graph)
  (:method (graph)
    (make-pathname :name "field-stamps" :type "dat" :defaults (location graph))))

(defun field-stamps-log (graph)
  (make-pathname :type "log" :defaults (field-stamps-file graph)))

(defun field-stamps-journal* (graph)
  "GRAPH's PEER-LOG of its field stamps."
  (or (field-stamps-journal graph)
      (setf (field-stamps-journal graph)
            (make-peer-log (field-stamps-log graph)))))

(defun persist-field-stamps (graph)
  "Write GRAPH's field stamps whole, which their log is then folded into.
At any time, and at a clean close."
  (when (field-stamps graph)
    (with-recursive-lock-held ((field-stamps-lock graph))
      (replace-peer-file
       (field-stamps-file graph)
       (loop for id being the hash-keys of (field-stamps graph)
               using (hash-value alist)
             collect (cons (peer-id->hex id)
                           (loop for (slot lamport . origin) in alist
                                 collect (list slot lamport
                                               (and origin
                                                    (peer-id->hex
                                                     origin)))))))
      (forget-peer-log (field-stamps-journal* graph))))
  graph)

(defun load-field-stamps (graph)
  (let ((tbl (make-hash-table :test 'equalp))
        (file (field-stamps-file graph)))
    (when (probe-file file)
      (with-open-file (s file :direction :input)
        (with-standard-io-syntax
          (let ((*package* (find-package :graph-db)) (*read-eval* nil))
            (dolist (entry (read s nil nil))
              (setf (gethash (peer-hex->id (car entry)) tbl)
                    (loop for (slot lamport origin-hex) in (cdr entry)
                          collect (cons slot (cons lamport
                                                   (and origin-hex (peer-hex->id origin-hex)))))))))))
    (map-peer-log (lambda (changes)
                    (dolist (change changes)
                      (%put-stamp-change tbl change)))
                  (field-stamps-log graph))
    (setf (field-stamps graph) tbl)))

;;; ---------------------------------------------------------------------------
;;; Node-origins side-store (#6, unique :ORIGIN scope): node-id -> the authoring
;;; origin captured at CREATE, fixed for the node's lifetime.  Same substrate and
;;; persistence shape as FIELD-STAMPS.
;;; ---------------------------------------------------------------------------

;; The NIL fallback for a plain graph (including a peer graph reopened without
;; :PEER-ROLE) is in graph-class.lisp -- it must load for core-only consumers.
;; %NODE-ORIGIN then falls back to the graph origin, i.e. :ORIGIN == :LOCAL.

(defun ensure-node-origins (graph)
  (or (node-origins graph)
      (setf (node-origins graph) (make-hash-table :test 'equalp))))

(defun get-node-origin (graph node-id)
  "The creation origin recorded for NODE-ID, or NIL if none (or not a peer graph)."
  (and (node-origins graph)
       (with-recursive-lock-held ((node-origins-lock graph))
         (gethash node-id (node-origins graph)))))

(defun %log-node-origin (graph change)
  "Log CHANGE, (NODE-ID ORIGIN), or (NODE-ID) for one that goes."
  (log-peer-changes graph (peer-record (list change))
                    (node-origins-journal* graph)
                    (node-origins-file graph) #'persist-node-origins))

(defun set-node-origin (graph node-id origin)
  "Record NODE-ID's creation ORIGIN once; a later call never overwrites it (the
partition is fixed at create).  No-op when ORIGIN is NIL."
  (when origin
    (with-recursive-lock-held ((node-origins-lock graph))
      (let ((tbl (ensure-node-origins graph)))
        (unless (gethash node-id tbl)
          (setf (gethash node-id tbl) origin)
          (%log-node-origin graph (list node-id origin))))))
  origin)

(defun remove-node-origin (graph node-id)
  "Drop NODE-ID's origin (on purge/hard-delete)."
  (when (node-origins graph)
    (with-recursive-lock-held ((node-origins-lock graph))
      (when (remhash node-id (node-origins graph))
        (%log-node-origin graph (list node-id))))))

(defun origin->printable (origin)
  "ORIGIN as hex; :GRAPH, a node's in a hub with no origin id, as it is."
  (if (keywordp origin) origin (peer-id->hex origin)))

(defun printable->origin (printable)
  (if (keywordp printable) printable (peer-hex->id printable)))

(defgeneric node-origins-file (graph)
  (:method (graph)
    (make-pathname :name "node-origins" :type "dat" :defaults (location graph))))

(defun node-origins-log (graph)
  (make-pathname :type "log" :defaults (node-origins-file graph)))

(defun node-origins-journal* (graph)
  "GRAPH's PEER-LOG of its node origins."
  (or (node-origins-journal graph)
      (setf (node-origins-journal graph)
            (make-peer-log (node-origins-log graph)))))

(defun persist-node-origins (graph)
  "PERSIST-FIELD-STAMPS of GRAPH's node origins."
  (when (node-origins graph)
    (with-recursive-lock-held ((node-origins-lock graph))
      (replace-peer-file
       (node-origins-file graph)
       (loop for id being the hash-keys of (node-origins graph)
               using (hash-value origin)
             collect (cons (peer-id->hex id) (origin->printable origin))))
      (forget-peer-log (node-origins-journal* graph))))
  graph)

(defun load-node-origins (graph)
  (let ((tbl (make-hash-table :test 'equalp))
        (file (node-origins-file graph)))
    (when (probe-file file)
      (with-open-file (s file :direction :input)
        (with-standard-io-syntax
          (let ((*package* (find-package :graph-db)) (*read-eval* nil))
            (dolist (entry (read s nil nil))
              (setf (gethash (peer-hex->id (car entry)) tbl)
                    (printable->origin (cdr entry))))))))
    (map-peer-log (lambda (changes)
                    (loop for (id origin) in changes
                          do (if origin
                                 (setf (gethash id tbl) origin)
                                 (remhash id tbl))))
                  (node-origins-log graph))
    (setf (node-origins graph) tbl)))

;;; The fields of a node are its data, and for an edge its weight as well,
;;; which is no slot of the type's.  Its key is no keyword, as those of DATA
;;; are.

(defun node-fields (node)
  "An alist of NODE's fields: field -> value."
  (if (typep node 'edge)
      (acons 'weight (weight node) (data node))
      (data node)))

(defun set-node-fields (node fields)
  "Make FIELDS, as NODE-FIELDS has them, those of NODE."
  (let ((weight (assoc 'weight fields)))
    (when weight
      (setf (weight node) (cdr weight)
            fields (remove weight fields :test #'eq)))
    (setf (data node) fields
          (bytes node) (serialize fields)))
  node)

(defun same-value-p (a b)
  "Are A and B one value, as a peer is sent it?  EQUALP takes \"a\" for \"A\",
and no timestamp for another of the same time (GH #566)."
  (cond ((eql a b) t)
        ((or (null a) (null b)) nil)
        ((and (stringp a) (stringp b)) (string= a b))
        ((typep a '(or symbol number character)) nil)
        (t (equalp (serialize a) (serialize b)))))

(defun changed-fields (new old)
  "The fields whose value differs between the alists NEW and OLD.  One that is
not there has the value NIL: SLOT-MAKUNBOUND takes it out, and a peer with an
older schema does not have it (GH #566)."
  (append (loop for (field . value) in new
                unless (same-value-p value (%alist-val field old))
                  collect field)
          (loop for (field . value) in old
                when (and value (not (assoc field new)))
                  collect field)))

(defun authored-changed-slots (write)
  "The fields an authored WRITE changed: all of a create's data, or what an
update's new version has different from its old.  Used to stamp locally-
authored edits.  Not a new edge's weight: an unstamped field loses to any
edit, and the stamps of every edge would be held in memory."
  (etypecase write
    (tx-delete '())                                     ; a delete stamps nothing
    (tx-create (mapcar #'car (data (node write))))
    (tx-update (changed-fields (node-fields (node write))
                               (node-fields (old-node write))))))

(defun merge-authored-fields (policy node-type node-id
                              local-data new-data old-data
                              incoming-lamport incoming-origin local-stamps)
  "Resolve one incoming authored update against local state, per field, by bucket.

LOCAL-DATA   the receiver's current data alist (slot . value).
NEW-DATA     the op's post-edit data; OLD-DATA its base (what the author saw).
             Only slots the author actually changed (new /= old) are resolved --
             an unchanged carried field never clobbers a concurrent local edit.
             One the author cleared is in OLD-DATA alone.
INCOMING-*   the op's Lamport stamp + 16-byte origin id (one per op).
LOCAL-STAMPS an alist slot -> (lamport . origin) for the receiver's fields.

Returns (values MERGED-DATA STAMP-UPDATES CONFLICTS LOST-P):
  MERGED-DATA   LOCAL-DATA with the fields the incoming op WON applied;
  STAMP-UPDATES alist slot -> (lamport . origin) to persist for fields that took a
                new value (so future LWW compares against the right stamp);
  CONFLICTS     list of PEER-CONFLICT to retain/surface;
  LOST-P        true when a field keeps its local value as the later edit, of
                which nothing is recorded."
  (let ((merged (copy-alist local-data))
        (stamp-updates '())
        (conflicts '())
        (lost-p nil))
    (labels ((setf-field (slot val)
               (let ((p (assoc slot merged)))
                 (if p (setf (cdr p) val) (push (cons slot val) merged))))
             (adopt (slot)
               (let ((pair (assoc slot new-data)))
                 (if pair
                     (setf-field slot (cdr pair))
                     (setf merged (remove slot merged :key #'car)))))
             (stamp (slot lam org) (push (cons slot (cons lam org)) stamp-updates))
             (surface (slot bucket kept kept-org loser loser-org loser-lam)
               (push (make-peer-conflict :node-id node-id :slot slot :bucket bucket
                                         :kept-value kept :kept-origin kept-org
                                         :loser-value loser :loser-origin loser-org
                                         :loser-lamport loser-lam)
                     conflicts)))
      (dolist (slot (changed-fields new-data old-data))
        (let* ((incoming (%alist-val slot new-data))
               (local (%alist-val slot local-data))
               (ls (cdr (assoc slot local-stamps)))
               (local-lamport (or (car ls) 0))
               (local-origin (cdr ls))
               (bucket (funcall (merge-policy-field-bucket-fn policy)
                                node-type slot)))
          (cond
            ;; Values agree -> fast-forward: adopt the value (equal, but NIL
            ;; may be there or not), advance the field clock if the incoming
            ;; stamp is later.  No conflict.
            ((same-value-p local incoming)
             (when (peer-stamp-newer-p incoming-lamport incoming-origin
                                       local-lamport local-origin)
               (adopt slot)
               (stamp slot incoming-lamport incoming-origin)))
            (t
             (ecase bucket
               (:lww
                (cond ((peer-stamp-newer-p incoming-lamport incoming-origin
                                           local-lamport local-origin)
                       (adopt slot)
                       (stamp slot incoming-lamport incoming-origin))
                      (t (setf lost-p t))))
               (:safety
                (multiple-value-bind (winner surface-p)
                    (funcall (merge-policy-safety-merge-fn policy)
                             slot local incoming
                             (peer-stamp-newer-p
                              local-lamport local-origin
                              incoming-lamport incoming-origin))
                  (let ((took-incoming (same-value-p winner incoming)))
                    (cond (took-incoming
                           (adopt slot)
                           (stamp slot incoming-lamport incoming-origin))
                          ((not (same-value-p winner local))
                           (setf-field slot winner)))
                    (when surface-p
                      (surface slot bucket
                               winner
                               (if took-incoming incoming-origin local-origin)
                               (if took-incoming local incoming)
                               (if took-incoming local-origin incoming-origin)
                               (if took-incoming
                                   local-lamport
                                   incoming-lamport))))))
               ((:geometry :safety-surface)
                ;; Concurrent divergent edit -> keep local live, surface the
                ;; loser.
                (surface slot bucket local local-origin
                         incoming incoming-origin incoming-lamport)))))))
      (values merged stamp-updates conflicts lost-p))))

;;; ===========================================================================
;;; B3: the durable conflict-record store + enumeration/resolution API.
;;;
;;; A surfaced conflict is retained for the app's REVIEW SURFACE -- the loser value +
;;; origin + Lamport, not just the kept current state (design §11.E: accountability is
;;; first-class, and this is what closes the B2 "loser doesn't converge via pull" gap
;;; -- resolution is human review, read from here, not silent auto-convergence).
;;;
;;; Retention is DURABLE (survives close/reopen) and IDEMPOTENT (a re-applied op that
;;; surfaces the same (node, slot, causing op-id) does not duplicate the record).  The
;;; substrate mirrors the field-stamp store: an in-memory list persisted as a printed
;;; snapshot; ids as hex, arbitrary field VALUES serialized to hex so any value type
;;; (string / number / keyword / geometry struct) round-trips.
;;; ===========================================================================

(defun peer-bytes->hex (bytes)
  "A byte vector as a lowercase hex string.  Without FORMAT, for a hub's
commit waits while its conflicts are written."
  (let ((digits "0123456789abcdef")
        (hex (make-string (* 2 (length bytes)))))
    (loop for b across bytes
          for i from 0 by 2
          do (setf (char hex i) (char digits (ash b -4))
                   (char hex (1+ i)) (char digits (logand b 15))))
    hex))

(defun peer-hex->bytes (hex)
  "Inverse of PEER-BYTES->HEX."
  (let ((v (make-byte-vector (floor (length hex) 2))))
    (dotimes (i (length v) v)
      (setf (aref v i)
            (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun peer-value->hex (value)
  "Serialize an arbitrary conflict field VALUE to a hex string (handles every node
value type, incl. geometry structs, via the engine serializer)."
  (peer-bytes->hex (serialize value)))

(defun peer-hex->value (hex)
  "Inverse of PEER-VALUE->HEX."
  (values (deserialize (peer-hex->bytes hex))))

(defun peer-conflict-same-p (a b)
  "The idempotency key: same node, slot, and causing op-id."
  (and (equalp (peer-conflict-node-id a) (peer-conflict-node-id b))
       (eql (peer-conflict-slot a) (peer-conflict-slot b))
       (equalp (peer-conflict-op-id a) (peer-conflict-op-id b))))

(defun record-peer-conflicts (graph conflicts)
  "Retain CONFLICTS for the app's review surface: durably, and once each,
so an op applied again adds none (the key is node, slot and op-id).  They
are in memory only once they are on disk: a failed write signals, and the
next call writes them (GH #558)."
  (when conflicts
    (with-recursive-lock-held ((peer-conflicts-lock graph))
      (let* ((held (peer-conflicts graph))
             (all held))
        (dolist (c conflicts)
          (pushnew c all :test #'peer-conflict-same-p))
        (unless (eq all held)
          (persist-peer-conflicts graph all)
          (setf (peer-conflicts graph) all))))))

(defun record-peer-conflict (graph conflict)
  "RECORD-PEER-CONFLICTS of one CONFLICT, which it returns."
  (record-peer-conflicts graph (list conflict))
  conflict)

(defun forget-peer-conflicts (graph node-ids)
  "Drop the conflicts of NODE-IDS, which are purged: they have the values."
  (with-recursive-lock-held ((peer-conflicts-lock graph))
    (when (peer-conflicts graph)
      (let ((gone (make-id-table)))
        (dolist (id node-ids)
          (setf (gethash id gone) t))
        (let ((kept (remove-if (lambda (c)
                                 (gethash (peer-conflict-node-id c) gone))
                               (peer-conflicts graph))))
          (when (< (length kept) (length (peer-conflicts graph)))
            (persist-peer-conflicts graph kept)
            (setf (peer-conflicts graph) kept)))))))

(defun get-peer-conflicts (graph &key node-id slot (include-resolved t))
  "A snapshot list of the retained conflicts (newest first), optionally filtered to
one NODE-ID and/or SLOT, and -- with INCLUDE-RESOLVED nil -- to the open ones only."
  (with-recursive-lock-held ((peer-conflicts-lock graph))
    (remove-if-not
     (lambda (c)
       (and (or (null node-id) (equalp node-id (peer-conflict-node-id c)))
            (or (null slot) (eql slot (peer-conflict-slot c)))
            (or include-resolved (not (peer-conflict-resolved-p c)))))
     (copy-list (peer-conflicts graph)))))

(defun count-peer-conflicts (graph &key (include-resolved nil))
  "How many conflicts are retained (open ones by default)."
  (length (get-peer-conflicts graph :include-resolved include-resolved)))

(defun resolve-peer-conflict (graph conflict)
  "Mark CONFLICT resolved (the app has adjudicated it) and persist.  Returns CONFLICT."
  ;; The gate, then the lock of what the file keeps (GH #10119).
  (with-store-gate (graph)
    (with-recursive-lock-held ((peer-conflicts-lock graph))
      (setf (peer-conflict-resolved-p conflict) t)
      (persist-peer-conflicts graph)))
  conflict)

(defun clear-resolved-peer-conflicts (graph)
  "Drop the resolved conflicts from the retained set and persist."
  (with-store-gate (graph)
    (with-recursive-lock-held ((peer-conflicts-lock graph))
      (setf (peer-conflicts graph)
            (remove-if #'peer-conflict-resolved-p (peer-conflicts graph)))
      (persist-peer-conflicts graph))))

;;; Persistence (a printed snapshot; ids as hex, values serialized to hex).

(defgeneric peer-conflicts-file (graph)
  (:method (graph)
    (make-pathname :name "conflicts" :type "dat" :defaults (location graph))))

(defun peer-conflict->printable (c)
  (list :node (peer-id->hex (peer-conflict-node-id c))
        :slot (peer-conflict-slot c)
        :bucket (peer-conflict-bucket c)
        :kept (peer-value->hex (peer-conflict-kept-value c))
        :kept-origin (and (peer-conflict-kept-origin c)
                          (peer-id->hex (peer-conflict-kept-origin c)))
        :loser (peer-value->hex (peer-conflict-loser-value c))
        :loser-origin (and (peer-conflict-loser-origin c)
                           (peer-id->hex (peer-conflict-loser-origin c)))
        :loser-lamport (peer-conflict-loser-lamport c)
        :op-id (and (peer-conflict-op-id c) (peer-id->hex (peer-conflict-op-id c)))
        :resolved (peer-conflict-resolved-p c)))

(defun printable->peer-conflict (pl)
  (make-peer-conflict
   :node-id (peer-hex->id (getf pl :node))
   :slot (getf pl :slot)
   :bucket (getf pl :bucket)
   :kept-value (peer-hex->value (getf pl :kept))
   :kept-origin (and (getf pl :kept-origin) (peer-hex->id (getf pl :kept-origin)))
   :loser-value (peer-hex->value (getf pl :loser))
   :loser-origin (and (getf pl :loser-origin) (peer-hex->id (getf pl :loser-origin)))
   :loser-lamport (getf pl :loser-lamport)
   :op-id (and (getf pl :op-id) (peer-hex->id (getf pl :op-id)))
   :resolved-p (getf pl :resolved)))

(defun persist-peer-conflicts (graph &optional (conflicts nil given-p))
  "Write CONFLICTS, or those GRAPH holds, which are read under the lock."
  (with-recursive-lock-held ((peer-conflicts-lock graph))
    (replace-peer-file (peer-conflicts-file graph)
                       (mapcar #'peer-conflict->printable
                               (if given-p
                                   conflicts
                                   (peer-conflicts graph)))
                       :flush t))
  graph)

(defun load-peer-conflicts (graph)
  (let ((file (peer-conflicts-file graph)))
    (setf (peer-conflicts graph)
          (when (probe-file file)
            (with-open-file (s file :direction :input)
              (with-standard-io-syntax
                (let ((*package* (find-package :graph-db)) (*read-eval* nil))
                  (mapcar #'printable->peer-conflict (read s nil nil)))))))))
