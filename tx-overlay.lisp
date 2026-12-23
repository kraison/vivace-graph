;;;; tx-overlay.lisp -- a transaction's own writes as the read paths see
;;;; them (GH #408).  Spec: docs/superpowers/specs/
;;;; 2026-10-29-read-your-own-writes-design.md, §4.3.
;;;;
;;;; The overlay is the write set keyed by id, later writes winning (the
;;;; MAKE-COMMIT-VIEW rule).  Every enumeration point skips a committed id
;;;; that has an effective write here and then appends the own live nodes
;;;; that match its shape.
;;;;
;;;; A transaction has one OWN-WRITES, kept as its writes arrive; a
;;;; TX-OVERLAY is one read's view of it.  Own nodes are filed by type, by
;;;; end, and by index and unique key, each on first use, so such a read
;;;; costs its answer and not the write set (GH #658, spec §6).

(in-package #:graph-db)

(defstruct (own-writes (:constructor %make-own-writes (tx)))
  "TX's writes as its reads need them (GH #658).
EFFECTIVE: an id table, id -> (WRITE . POSITION): the TX-WRITE that wins
for the id, and where in LOG the id first stands.
LOG: each id as it is written, and again when its node's data changes.
FILES: name -> OVERLAY-FILE.
ORDERED: OVERLAY-WRITES' list, NIL after a write."
  tx
  (effective (make-id-table))
  (log (make-array 64 :adjustable t :fill-pointer 0))
  (files (make-hash-table :test 'equal))
  (ordered nil))

(defstruct (tx-overlay (:constructor %make-tx-overlay (own limit)))
  "A read's view of OWN: an id first written at or past LIMIT, by the
read's own body say, is not yet its transaction's (GH #658)."
  own limit)

(defstruct (overlay-file (:constructor %make-overlay-file (key-fn entries)))
  "Own nodes under the key KEY-FN gives each, NIL for one left out.
ENTRIES: key -> a list of (ID . KEY).  FILED: an id table, id -> the
entry that stands; any other of that id is stale.  SEEN: how much of the
log is filed."
  key-fn entries (filed (make-id-table)) (seen 0))

(defun %own-writes-add (own write)
  "Record WRITE, which OWN's transaction has just made.  The write-set
wins over the create-set whichever came last, as the commit applies them."
  (let* ((id (id write))
         (log (own-writes-log own))
         (cell (gethash id (own-writes-effective own))))
    (cond ((null cell)
           (setf (gethash id (own-writes-effective own))
                 (cons write (fill-pointer log))))
          ((not (and (typep write 'tx-create)
                     (typep (car cell) 'tx-update)))
           (setf (car cell) write)))
    (vector-push-extend id log)
    (setf (own-writes-ordered own) nil)))

(defun %note-own-change (node)
  "NODE's data changed: when it is the open transaction's own write, the
files that have it read it again."
  (let* ((tx *transaction*)
         (own (and (typep tx 'tx) (%overlay-slot tx))))
    (when (and own (plusp (hash-table-count (own-writes-files own))))
      (let ((cell (gethash (id node) (own-writes-effective own))))
        (when (and cell (eq node (node (car cell))))
          (vector-push-extend (id node) (own-writes-log own)))))))

(defun %own-writes-of (tx)
  "TX's OWN-WRITES, made on first use; %NOTE-OWN-WRITE keeps it."
  (or (%overlay-slot tx)
      (let ((own (%make-own-writes tx)))
        (dolist (w (writes tx))
          (%own-writes-add own w))
        (setf (%overlay-slot tx) own))))

(defun overlay-of (tx)
  "TX's overlay as of now."
  (let ((own (%own-writes-of tx)))
    (%make-tx-overlay own (fill-pointer (own-writes-log own)))))

(defun overlay-effective-write (ov id)
  "The TX-WRITE that wins for ID, or NIL when ID was not yet written when
OV was made."
  (let ((cell (gethash id (own-writes-effective (tx-overlay-own ov)))))
    (and cell
         (< (the fixnum (cdr cell)) (the fixnum (tx-overlay-limit ov)))
         (car cell))))

(defun overlay-writes (ov)
  "Every TX-WRITE under OV in apply order, a create then a delete of
one id both present.  For a reader that must predict the apply pass
write for write -- the count index's counters -- where the id table's
one effective write per id would hide the create (GH #411)."
  (let ((own (tx-overlay-own ov)))
    (or (own-writes-ordered own)
        (setf (own-writes-ordered own) (writes (own-writes-tx own))))))

(defun own-write-p (tx id)
  "True when TX has written ID."
  (and (overlay-effective-write (overlay-of tx) id) t))

(defun current-overlay (graph)
  "The open read-write transaction's overlay when reads on GRAPH should
see its writes: *READ-OWN-WRITES* set, *TRANSACTION* a TX on GRAPH with
at least one write.  NIL otherwise, and every enumeration point then
reads committed state only (spec §4.6)."
  (let ((tx *transaction*))
    (and *read-own-writes*
         (typep tx 'tx)
         (eq (graph tx) graph)
         (plusp (write-count tx))
         (overlay-of tx))))

(defun overlay-live-nodes (ov)
  "The node of every effective write that is not deleted, newest first.
Trap: it walks the write set; a read with a key asks %OWN-FILED."
  (let ((out '()))
    (maphash (lambda (id cell)
               (declare (ignore id))
               (let ((n (node (car cell))))
                 (unless (deleted-p n) (push n out))))
             (own-writes-effective (tx-overlay-own ov)))
    out))

(defun %frozen-key (key)
  "KEY with its strings copied: a slot's own string may be changed in
place, and a hash table's key may not."
  (typecase key
    (string (copy-seq key))
    (cons (cons (%frozen-key (car key)) (%frozen-key (cdr key))))
    (t key)))

(defun %file-own-writes (own file)
  "Bring FILE up to the end of OWN's log."
  (let ((log (own-writes-log own))
        (filed (overlay-file-filed file))
        (entries (overlay-file-entries file)))
    (loop while (< (overlay-file-seen file) (fill-pointer log))
          do (let* ((id (aref log (overlay-file-seen file)))
                    (n (node (car (gethash id (own-writes-effective own)))))
                    (key (funcall (overlay-file-key-fn file) n))
                    (old (gethash id filed)))
               (cond ((null key) (remhash id filed))
                     ((and old (equal key (cdr old))))
                     (t (let* ((key (%frozen-key key))
                               (entry (cons id key)))
                          (push entry (gethash key entries))
                          (setf (gethash id filed) entry))))
               ;; Last: a KEY-FN that signals is asked again.
               (incf (overlay-file-seen file))))))

(defun %own-filed (ov name key make-entries key-fn)
  "The own nodes that file NAME holds under KEY, newest first.  NAME, an
EQUAL key, stands for KEY-FN, a function of a node; MAKE-ENTRIES makes a
table for its keys.  Deleted nodes are among them, the caller to drop.
Trap: a change that sets no persistent slot, surgery on a slot's value or
an edge's FROM or TO, goes unseen until the node is saved."
  (let* ((own (tx-overlay-own ov))
         (file (or (gethash name (own-writes-files own))
                   (setf (gethash name (own-writes-files own))
                         (%make-overlay-file key-fn
                                             (funcall make-entries)))))
         (filed (overlay-file-filed file)))
    (%file-own-writes own file)
    (flet ((stale-p (entry)
             (not (eq entry (gethash (car entry) filed)))))
      (let ((row (gethash key (overlay-file-entries file))))
        (when (some #'stale-p row)
          (setf row (remove-if #'stale-p row)
                (gethash key (overlay-file-entries file)) row))
        (loop for (id) in row
              collect (node (car (gethash
                                  id (own-writes-effective own)))))))))

(defun %own-edges (ov name key make-entries key-fn type-ids
                   include-deleted-p)
  "%OWN-FILED's edges of a type in TYPE-IDS."
  (remove-if-not (lambda (n)
                   (and (member (type-id n) type-ids)
                        (or include-deleted-p (not (deleted-p n)))))
                 (%own-filed ov name key make-entries
                             (lambda (n)
                               (and (typep n 'edge) (funcall key-fn n))))))

(defun overlay-nodes (ov kind type-ids &key include-deleted-p)
  "Own nodes of KIND (:VERTEX or :EDGE) whose TYPE-ID is in TYPE-IDS."
  (let ((class (ecase kind (:vertex 'vertex) (:edge 'edge))))
    (loop for tid in (remove-duplicates type-ids)
          nconc (delete-if-not
                 (lambda (n)
                   (and (typep n class)
                        (or include-deleted-p (not (deleted-p n)))))
                 (%own-filed ov :type tid #'make-hash-table #'type-id)))))

(defun overlay-edges-at (ov vertex-id direction type-ids
                         &key include-deleted-p)
  "Own edges of a type in TYPE-IDS hanging off VERTEX-ID: FROM it for
DIRECTION :OUT, TO it for :IN."
  (%own-edges ov direction vertex-id #'make-id-table
              (ecase direction (:out #'from) (:in #'to))
              type-ids include-deleted-p))

(defun %ends-key (from-id to-id)
  "An EQUAL key of two ids."
  (flet ((int (id)
           (let ((n 0))
             (loop for b across id do (setf n (logior (ash n 8) b)))
             n)))
    (cons (int from-id) (int to-id))))

(defun overlay-edges-between (ov from-id to-id type-ids
                              &key include-deleted-p)
  "Own edges of a type in TYPE-IDS from FROM-ID to TO-ID."
  (%own-edges ov :between (%ends-key from-id to-id)
              (lambda () (make-hash-table :test 'equal))
              (lambda (n) (%ends-key (from n) (to n)))
              type-ids include-deleted-p))
