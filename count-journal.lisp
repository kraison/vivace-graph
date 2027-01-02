;;;; count-journal.lisp -- the count journal (GH #521).
;;;;
;;;; A commit records the pair each count key will hold before it
;;;; changes the heap, and then sets those pairs; a replay sets them
;;;; again instead of rebuilding every count map by scan.  Design, and
;;;; the rulings C1 to C8 cited below:
;;;; docs/superpowers/specs/2026-12-03-count-replay-design.md.

(in-package :graph-db)

;;; --------------------------------------------------------------------
;;; The file: a header and one record (C2, C7, C8)
;;; --------------------------------------------------------------------

(defconstant +count-journal-bytes+ (* 1024 1024))
(defconstant +count-journal-format+ 1)

;; Header offsets.  Each one-byte field is written with one store, which
;; a killed process cannot tear.
(defconstant +cj-format+ 0)       ; +COUNT-JOURNAL-FORMAT+ once made
(defconstant +cj-owed+ 1)         ; 1 while a scan is owed (C8)
(defconstant +cj-state+ 2)        ; the record: see below
(defconstant +cj-boot-length+ 3)  ; bytes of boot identity, 0 for none
(defconstant +cj-id+ 8)           ; the record's transaction id, uint64
(defconstant +cj-length+ 16)      ; the record's payload bytes, uint64
(defconstant +cj-boot+ 32)        ; the boot identity, to 63 bytes
(defconstant +cj-payload+ 96)

;; +CJ-STATE+ values.
(defconstant +cj-none+ 0)         ; no record, or one half-written
(defconstant +cj-plan+ 1)         ; a plan is recorded
(defconstant +cj-too-large+ 2)    ; the plan did not fit (C2)

(defparameter *count-journal-capacity*
  (- +count-journal-bytes+ +cj-payload+)
  "The largest plan, in bytes, a record holds; a larger one is recorded
as too large (C2).  A test lowers it.")

(defun count-journal-file (graph)
  (make-pathname :name "count-journal" :type "dat"
                 :defaults (location graph)))

(defun %count-declared-p (graph)
  "True when GRAPH's name has a count declaration."
  (and (gethash (graph-name graph) *schema-count-metadata*) t))

(defun %count-journal-graph-p (graph)
  "True when GRAPH's commits record their count plan: an on-disk graph
with no peer role (C4)."
  (and (indexes graph)
       (not (typep graph 'memory-graph-mixin))
       (not (peer-graph-p graph))))

(defun %cj-write-boot-identity (journal)
  "Write this boot's identity to JOURNAL's header, or none."
  (let* ((identity (boot-identity))
         (bytes (and identity
                     (<= (length identity) 63)
                     (map 'vector #'char-code identity))))
    (set-byte journal +cj-boot-length+ 0)
    (when bytes
      (loop for b across bytes
            for offset from +cj-boot+
            do (set-byte journal offset (logand b #xff)))
      (set-byte journal +cj-boot-length+ (length bytes)))))

(defun %cj-boot-identity (journal)
  "The boot identity JOURNAL's header holds, or NIL for none."
  (let ((n (get-byte journal +cj-boot-length+)))
    (when (plusp n)
      (map 'string #'code-char
           (get-bytes journal +cj-boot+ n)))))

(defun %cj-same-boot-p (journal)
  "True when JOURNAL was last written under this boot of the machine.
No identity on either side is not a match (C7)."
  (let ((then (%cj-boot-identity journal))
        (now (boot-identity)))
    (and then now (string= then now))))

(defun %open-count-journal (graph &key create)
  "GRAPH's journal mapping, opening its file on first use.  With CREATE
a missing file is made, with this boot's identity; without, NIL."
  (or (count-journal graph)
      (let ((file (count-journal-file graph)))
        (cond ((probe-file file)
               ;; At full size, so a short file reads as unusable
               ;; and not as a fault.
               (setf (count-journal graph)
                     (mmap-file file :size +count-journal-bytes+)))
              (create
               (let ((journal (mmap-file
                               file :size +count-journal-bytes+)))
                 (setf (count-journal graph) journal)
                 (%cj-write-boot-identity journal)
                 (set-byte journal +cj-format+ +count-journal-format+)
                 journal))))))

(defun close-count-journal (graph)
  "Unmap GRAPH's journal, if it is open.  Returns NIL."
  (let ((journal (count-journal graph)))
    (when journal
      (setf (count-journal graph) nil)
      (munmap-file journal :save-p t)))
  nil)

(defun %cj-usable-p (journal)
  "True when JOURNAL is a file this engine wrote."
  (= (get-byte journal +cj-format+) +count-journal-format+))

(defun %count-scan-owed-p (graph)
  "True when GRAPH's journal says a scan is owed (C8)."
  (let ((journal (count-journal graph)))
    (and journal (= 1 (get-byte journal +cj-owed+)))))

(defun %count-owe-scan (graph)
  "Record that GRAPH's count maps must be rebuilt by scan, until
FINISH-COUNT-RECOVERY has done it (C8)."
  (set-byte (%open-count-journal graph :create t) +cj-owed+ 1))

;;; --------------------------------------------------------------------
;;; The plan (C1)
;;; --------------------------------------------------------------------

(defun %count-pass-point (point)
  "Tell *COUNT-PASS-HOOK*, when a test has set one, that the count
work of an apply has reached POINT."
  (when *count-pass-hook*
    (funcall *count-pass-hook* point)))

(defun %count-map-address (cix)
  (view-index-address (count-index-skip-list cix)))

(defun plan-count-writes (writes graph)
  "%COUNT-PLAN for a commit's plan; nothing where no counts are declared.
A predicate or a canonicalizer that reads a count has stale maps built
anew: then what was planned was for the old ones, and it is planned again."
  (when (%count-declared-p graph)
    (let ((stale (count-indexes-stale-p graph))
          (plan (%count-plan writes graph)))
      (if (and stale (not (count-indexes-stale-p graph)))
          (%count-plan writes graph)
          plan))))

(defun %count-plan (writes graph)
  "The plan for WRITES: a list of (CIX KEY ALL CURRENT OLD), one for
each key of GRAPH's built count maps the writes touch.
ALL and CURRENT are the pair KEY must hold afterwards (ALL of 0: no
key), OLD the pair it holds now, or NIL.  The deltas are the ones
APPLY-TX-WRITE-TO-COUNT-INDEXES makes, summed per key."
  (let ((*count-plan* (make-hash-table :test 'equal))
        (plan '()))
    (dolist (write writes)
      (apply-tx-write-to-count-indexes write graph))
    (maphash
     (lambda (k change)
       (destructuring-bind (key d-all . d-current) change
         (let* ((cix (car k))
                (node (find-in-skip-list (count-index-skip-list cix)
                                         key))
                (old (and node (%sn-value node)))
                (all (max 0 (+ (if old (car old) 0) d-all)))
                (current (and (count-index-current-p cix)
                              (+ (if old (or (cdr old) 0) 0)
                                 d-current))))
           (push (list cix key all current old) plan))))
     *count-plan*)
    plan))

(defun %count-plan-add (cix components d-all d-current)
  "Add a delta to *COUNT-PLAN*: %COUNT-ADJUST's work while a plan is
being made.  Labels equal in value are one key, as in the map (#577)."
  (let* ((key (cons (length components) (copy-list components)))
         (k (cons cix (key-hash-form key)))
         (change (gethash k *count-plan*)))
    (if change
        (progn (incf (second change) d-all)
               (incf (cddr change) d-current))
        (setf (gethash k *count-plan*)
              (list* key d-all d-current)))))

(defun %count-plan-payload (plan)
  "PLAN as the journal stores it: one (ADDRESS ALL CURRENT . KEY) for
each step, CURRENT -1 where the map keeps none."
  (serialize
   (loop for (cix key all current) in plan
         collect (list* (%count-map-address cix) all (or current -1)
                        key))))

(defun %cj-write-record (journal id plan)
  "Record PLAN for transaction ID in JOURNAL: valid byte cleared first
and set last, so a half-written record reads as none (C2)."
  (let* ((payload (%count-plan-payload plan))
         (fits (<= (length payload) *count-journal-capacity*)))
    (set-byte journal +cj-state+ +cj-none+)
    (%count-pass-point :journal-cleared)
    (serialize-uint64 journal id +cj-id+)
    (serialize-uint64 journal (if fits (length payload) 0) +cj-length+)
    (%count-pass-point :journal-half-written)
    (when fits
      (set-bytes journal payload +cj-payload+ (length payload)))
    (set-byte journal +cj-state+ (if fits +cj-plan+ +cj-too-large+))
    (%count-pass-point :journal-written)))

(defun %cj-read-plan (graph journal)
  "The plan JOURNAL records, as (CIX KEY ALL CURRENT) steps against
GRAPH's open maps.  A step whose map is not open is left out: the open
builds that map by scan after the replay."
  (let ((by-address (make-hash-table))
        (payload (get-bytes journal +cj-payload+
                            (deserialize-uint64 journal +cj-length+))))
    (when (count-indexes graph)
      (maphash (lambda (k cix)
                 (declare (ignore k))
                 (let ((sl (count-index-skip-list cix)))
                   (when (view-index-p sl)
                     (setf (gethash (view-index-address sl) by-address)
                           cix))))
               (count-indexes graph)))
    (loop for (address all current . key) in (deserialize payload)
          for cix = (gethash address by-address)
          when cix
            collect (list cix key all (and (>= current 0) current)))))

;;; --------------------------------------------------------------------
;;; The pass (C1, C3)
;;; --------------------------------------------------------------------

(defun %count-set (cix key all current old)
  "Set KEY of CIX to the pair (ALL . CURRENT), from OLD, the pair the
plan read: no key when ALL is 0 (R4)."
  (let ((sl (count-index-skip-list cix)))
    (cond ((zerop all)
           (when old (remove-from-skip-list sl key)))
          ((null old)
           (add-to-skip-list sl key (cons all current)))
          (t (update-in-skip-list sl key (cons all current) old)))))

;; A test swaps it with (SETF FDEFINITION).
(declaim (notinline %count-set-again))
(defun %count-set-again (cix key all current)
  "Set KEY of CIX to (ALL . CURRENT) whatever it holds: a replay's
step.  The pair there may be one the crash interrupted, so it is
replaced, never updated in place.  A key the crash left half-spliced
is unlinked by the skip list itself, the replay being its sole writer
(GH #527)."
  (let ((sl (count-index-skip-list cix)))
    (when (find-in-skip-list sl key)
      (remove-from-skip-list sl key))
    (when (plusp all)
      (add-to-skip-list sl key (cons all current)))))

(defun %count-pass-mode (transaction graph)
  "How an apply of TRANSACTION settles GRAPH's counts: NIL (none
declared), :SKIP, :SET-AGAIN or :PLAN on a replay's word (C3), :STALE
for any other re-apply (R8), :PLAN for a commit of a journalled graph
and for what a slave receives, else :DIRECT."
  (cond ((not (%count-declared-p graph)) nil)
        (*count-replay*)
        (*add-to-indexes-unless-present-p* :stale)
        ;; A slave's record is replayed from its log too (GH #10078):
        ;; its plan is recorded before its writes, as a commit's.
        ((and (typep transaction '(or tx replicated-transaction))
              (%count-journal-graph-p graph))
         :plan)
        (t :direct)))

(defun prepare-count-pass (transaction writes graph)
  "The first step of an apply, before a write reaches the heap: record
the counts (C1), as TRANSACTION's plan has them, or planned here for a
replay.  Returns what FINISH-COUNT-PASS takes."
  (let ((mode (%count-pass-mode transaction graph))
        (commit (write-plan-of transaction)))
    (case mode
      (:plan
       (%count-pass-point :before-journal)
       (let ((plan (if commit
                       (write-plan-counts commit)
                       (%count-plan writes graph))))
         ;; One that wrote nothing has no record in the log either,
         ;; and nothing replays it: it is not held at the gate, so it
         ;; writes no file but the mark (GH #10119).
         (when writes
           (%cj-write-record (%open-count-journal graph :create t)
                             (transaction-id transaction) plan))
         (cons :plan plan)))
      (:direct
       (if commit
           (cons :plan (write-plan-counts commit))
           :direct))
      (:set-again
       (cons :set-again
             (handler-case (%cj-read-plan graph (count-journal graph))
               (error (e)
                 (warn "the count journal could not be read (~A); ~
the count maps are rebuilt by scan" e)
                 :unreadable))))
      (t mode))))

(defun %count-fall-back-to-scan (graph)
  "A replay could not settle GRAPH's counts: owe a scan (C4, C8)."
  (%count-owe-scan graph)
  (setf (count-indexes-stale-p graph) t))

(defun finish-count-pass (pass writes graph)
  "The count pass of an apply, in its place after the ordered indexes:
set what PREPARE-COUNT-PASS planned, or do what it decided."
  (cond ((member pass '(nil :skip)))
        ((eq pass :direct)
         (dolist (write writes)
           (apply-tx-write-to-count-indexes write graph)))
        ((eq pass :stale)
         (if *count-replay*
             (%count-fall-back-to-scan graph)
             (setf (count-indexes-stale-p graph) t)))
        ((eq (car pass) :plan)
         (loop for (cix key all current old) in (cdr pass)
               for i from 0
               do (%count-set cix key all current old)
                  (%count-pass-point i))
         (%count-pass-point :after-sets))
        ((eq (cdr pass) :unreadable)
         (%count-fall-back-to-scan graph))
        (t
         (handler-case
             (loop for (cix key all current) in (cdr pass)
                   for i from 0
                   do (%count-set-again cix key all current)
                      (%count-pass-point i))
           (error (e)
             (warn "a recorded count could not be set again (~A); the ~
count maps are rebuilt by scan" e)
             (%count-fall-back-to-scan graph))))))

;;; --------------------------------------------------------------------
;;; Recovery at open (C3 to C8)
;;; --------------------------------------------------------------------

(defun count-replay-mode (graph id newest-p)
  "What RECOVER-TRANSACTIONS binds *COUNT-REPLAY* to for the logged
transaction ID, NEWEST-P when its file is the last (C3).  NIL where
the journal is not trusted: the replay then marks the maps stale, as
any re-apply (R8)."
  (when (count-journal-trusted-p graph)
    (let* ((journal (count-journal graph))
           (state (get-byte journal +cj-state+))
           (recorded (and (/= state +cj-none+)
                          (deserialize-uint64 journal +cj-id+))))
      (cond ((not newest-p) :skip)
            ((null recorded) :plan)
            ((< id recorded) :skip)
            ((> id recorded) :plan)
            ((= state +cj-plan+) :set-again)
            (t :stale)))))

(defun %count-maps-replayable-p (graph)
  "True when every count map of GRAPH is a skip list.  The B+ tree
backend rewrites whole pages, and a kill inside one leaves a map no
replay can set a key in; its maps are rebuilt by scan after a replay,
as before the journal."
  (let ((ok t))
    (when (count-indexes graph)
      (maphash (lambda (k cix)
                 (declare (ignore k))
                 (unless (skip-list-p (count-index-skip-list cix))
                   (setf ok nil)))
               (count-indexes graph)))
    ok))

(defun prepare-count-recovery (graph replay-p &key untrusted)
  "Before an open's replay: reopen GRAPH's count roots (C5), open its
journal and decide whether the replay may trust it (C4, C7).  REPLAY-P
when there is a log to replay.  Returns true when the count maps must
be rebuilt by scan afterwards; a scan owed over a replay is recorded
first (C8).  A scan an earlier open left owed is FINISH-COUNT-
RECOVERY's to find."
  (let* ((restored (restore-count-index-roots graph))
         (journal (and (indexes graph) (%open-count-journal graph)))
         ;; UNTRUSTED: the files are a checkpoint's, and none of the
         ;; records to replay is applied, whatever boot stamped the
         ;; journal (GH #10120).
         (trusted (and restored journal (not untrusted)
                       (%count-journal-graph-p graph)
                       (%cj-usable-p journal)
                       (%cj-same-boot-p journal)
                       (%count-maps-replayable-p graph)))
         (scan (or (not restored)
                   (and replay-p (not trusted)))))
    (setf (count-journal-trusted-p graph) (and replay-p trusted t))
    (when (and scan replay-p (indexes graph)
               (or journal (%count-declared-p graph)))
      (%count-owe-scan graph))
    scan))

(defun finish-count-recovery (graph scan-p)
  "After an open's replay: rebuild GRAPH's count maps by scan when
SCAN-P or when a scan is owed, build what is declared and has no map,
then clear the owed scan and write this boot's identity -- last, so
an open stopped part-way is not believed (C7, C8)."
  (when (or scan-p (%count-scan-owed-p graph))
    (rebuild-count-indexes graph))
  (install-count-indexes graph)
  ;; A replay that planned for a declaration with no map marked the
  ;; maps stale, as a commit does.  INSTALL-COUNT-INDEXES has just
  ;; built that map from the replayed nodes; every other map was set
  ;; from the journal or rebuilt above.
  (setf (count-indexes-stale-p graph) nil
        (count-journal-trusted-p graph) nil)
  (when (and (indexes graph) (%count-declared-p graph))
    (%open-count-journal graph :create t))
  (let ((journal (count-journal graph)))
    (when journal
      (unless (%cj-usable-p journal)
        (set-byte journal +cj-state+ +cj-none+)
        (set-byte journal +cj-format+ +count-journal-format+))
      (set-byte journal +cj-owed+ 0)
      (%cj-write-boot-identity journal))))
