(in-package :graph-db)

;;; ECL threading-primitive capability gate.
;;;
;;; The custom rw-lock (rw-lock.lisp) uses a `(sleep 0.001)` busy-poll on ECL
;;; instead of condition-variable blocking, a workaround for ECL 21.2.1 bugs
;;; (mp:wait-on-semaphore blocking indefinitely, condition-variable-broadcast
;;; missing waiters, condition-variable-timedwait unreliable before 23.09.09).
;;; Those are fixed in modern ECL, where the poll's ~1 ms/handoff floor is pure
;;; overhead.  Push :GRAPH-DB-ECL-MODERN-MP when running ECL >= 23.9.9 so the
;;; rw-lock can take the blocking path; older ECL keeps the safe poll fallback.
;;;
;;; eval-when so the feature is set before rw-lock.lisp is read/compiled (it
;;; loads after globals per graph-db.asd).  Default-to-safe: any parse failure or
;;; older version leaves the feature absent (poll path).  Validate on the target
;;; ECL: a wrong gate would reintroduce the 21.2.1 hangs.
#+ecl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((parts (mapcar (lambda (s) (or (parse-integer s :junk-allowed t) 0))
                       (uiop:split-string (lisp-implementation-version)
                                          :separator "."))))
    (destructuring-bind (&optional (major 0) (minor 0) (patch 0) &rest rest) parts
      (declare (ignore rest))
      (when (or (> major 23)
                (and (= major 23) (or (> minor 9)
                                      (and (= minor 9) (>= patch 9)))))
        (pushnew :graph-db-ecl-modern-mp *features*)))))

;;; ECL synchronized-hash-table capability gate (GH #101).
;;;
;;; SBCL and CCL mark every concurrently-accessed table :SYNCHRONIZED / :SHARED.
;;; ECL arms were written without an equivalent because ECL once had none -- see
;;; the note in skip-list.lisp, which found rehash races and SIGSEGVs and guarded
;;; that table with an explicit lock instead.  Modern ECL does support it:
;;; measured on 26.5.5, eight threads x 20k inserts over a deliberately
;;; undersized table complete losslessly with :SYNCHRONIZED T and LIVELOCK
;;; without it.
;;;
;;; PROBED, not version-gated: the version at which ECL gained this is not
;;; documented anywhere we can check, and the oldest supported ECL (21.2.1) is
;;; not installed on any host here, so a threshold would be a guess.  Constructing
;;; a table is the direct question.  Default-to-safe: if the keyword is rejected
;;; the feature stays absent and those tables are exactly as they are today.
;;;
;;; LIMITATION: this proves the keyword is ACCEPTED, not that it is HONOURED.  An
;;; ECL that accepted and ignored it would probe true and stay racy -- no worse
;;; than today, but not fixed either.  26.5.5 is verified honoured by the test
;;; above; re-run it when raising the floor to a version between 21.2.1 and 26.5.5.
#+ecl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (ignore-errors (hash-table-p (make-hash-table :test 'eql :synchronized t)))
    (pushnew :graph-db-ecl-sync-hash *features*)))

(defvar *cache-enabled* t)

(defvar *lhash-under-scan* nil
  "The table whose split lock this thread holds for reading, across a
whole-table scan (MAP-EDGES' untyped arm).  A point read of that same
table inside the scan takes the bucket lock only: a second acquire of
the split lock waits for ever once a split is queued (GH #632; the
same trap as LHASH-INSERT's note in linear-hash.lisp).")

(defvar *edge-liveness-only* nil
  "True while one of the engine's own passes reads edges: a snapshot, an
integrity check, a rebuild, an audit.  ACTIVE-EDGE-P's base method is the
engine's liveness: the edge and its ends are not deleted.  An add-on may
specialise it to say what a WALK should see (graph-db/spacetime hides a
link claim that does not hold), and such a method must add nothing while
this is true, or the pass would lose what a walk merely hides (GH #630).")

(defparameter *index-backend* :skip-list
  "DEFAULT ordered-map backend for a NEW graph's heap-backed indexes -- views,
:unique, and the spatial index: :SKIP-LIST (the original; default) or :BPLUS-TREE
(mmap B+ tree -- better cold-cache locality, faster reads AND writes, ~2x smaller;
see docs/bplus-tree-experiment.md).  Both speak the same ordered-map protocol over
the same (payload . node-id) composite keys, so an index behaves identically on
either.  This is only the DEFAULT: MAKE-GRAPH / OPEN-GRAPH take an :INDEX-BACKEND
keyword to choose PER GRAPH (captured in the graph's INDEX-BACKEND slot, which every
index-creation path consults).  The choice is persisted per index (views: the
view-alist :BACKEND key; unique + spatial: their root sidecar), so reopening a graph
uses each index's own written backend -- flipping this never disturbs an existing
graph (a missing tag => :skip-list).  Set this (or pass :INDEX-BACKEND) from your
application's own config; graph-db does not read an ini file itself.")

(alexandria:define-constant +db-version+ 1)

(defvar *graph* nil)

;; Specials read or bound by files that compile before the files that own
;; them (GH #439; the #92 trap: a LET of an undeclared special is lexical
;; and silently inert).  tests/check-build-warnings.sh fails the build on
;; the undefined-variable warning that announces the next one.
(defvar *transaction* nil
  "The transaction open on this thread, or NIL (transactions.lisp).")

(defvar *read-snapshots* nil
  "Graph -> read-only snapshot transaction, or NIL.  Read-only snapshots are
per graph and may compose; read-write transactions are not (GH #53).")

(defvar *snapshot-reads-p* t
  "When true, transactional LOOKUP-OBJECT resolves the version visible at the
transaction's start epoch (snapshot isolation).  Prototype toggle
(transactions.lisp).")

;; An insert covers its geometry with at most this many cells.  A SAFETY
;; NET, not a selectivity knob -- per-index precision is that knob.  Sized
;; so nothing that works today changes behaviour: a site-scale 0.05 degree
;; polygon is ~1,444 cells at p=7 and a city-scale 0.1 degree one ~5,476,
;; both well under.  Per index and PERSISTED (graph.lisp), never a mutable
;; global: SPATIAL-INDEX-REMOVE recomputes cells from the geometry, so a
;; cap that drifted between an insert and its matching remove would orphan
;; entries permanently (spatial-index.lisp).
(alexandria:define-constant +spatial-insert-max-cells+ 16384 :test '=)

(defvar *snapshot-keep* nil
  "How many complete snapshots SNAPSHOT leaves under txn-log/ once it has
written its own: NIL (the default) keeps every one, as before; an integer
N >= 1 deletes the complete snap- files beyond the N newest.  CLOSE-GRAPH
passes it to the snapshot it takes.  GH #441.")

(defvar *schema-node-metadata* (make-hash-table :test 'equal))

(defvar *system-directory* nil
  "Directory holding this SYSTEM's image-level state: the type-id registry
(GH #186), a sibling of the optional system clock's files (#182).  It has no
default and is MANDATORY -- MAKE-GRAPH and OPEN-GRAPH signal
SYSTEM-DIRECTORY-REQUIRED when it is NIL rather than fall back to per-graph
type-id counters, because two id regimes that diverge unnoticed is exactly
what #186 exists to prevent.  Set it from your application's own config.")

(defvar *type-registry* nil
  "The open TYPE-REGISTRY for this image, opened from *SYSTEM-DIRECTORY* on
first use by ENSURE-TYPE-REGISTRY and reopened whenever that changes.  Bind
*SYSTEM-DIRECTORY*, not this.")

(defvar *schema-update-suppressed* nil
  "When true, UPDATE-SCHEMA is a no-op -- including its
RECONCILE-SCHEMA-WITH-REGISTRY pass.  Bound by MIGRATE-GRAPH around the opens
whose schema it then installs by hand: minting registry type-ids for a schema
discarded on the next form leaves the registry holding ids no store uses
(GH #186), and adopting them would be the same mistake in the other
direction.

Bind it elsewhere only for a store deliberately held inconsistent with its
own registry -- a fixture, or a rescue open.  A store opened with the replay
skipped does not learn the types declared since it was closed, and its ids
are not checked against the registry.")

;; The type-id READ-PATH ceiling (schema.lisp's LOOKUP-NODE-TYPE-BY-ID
;; assert), not an allocation size -- TYPE-INDEX no longer preallocates by
;; this (#166; see +TYPE-INDEX-INITIAL-TYPES+ below).  Matches the type-id
;; field's full width: (UNSIGNED-BYTE 32), widened by #166's Task 1, so the
;; registry (ASSIGN-TYPE-ID, #186) can never issue an id the read path then
;; refuses.
(alexandria:define-constant +max-node-types+ (expt 2 32))

;; v2 (2026): MVCC node head grew 15 -> 31 bytes (commit-epoch + prev-pointer).
;; v3 (#166): type-id widened 16 -> 32 bits, head grew 31 -> 33 bytes, ve-key
;; 18 -> 20, vev-key 34 -> 36.  Old (v1/v2) graphs must be migrated via
;; MIGRATE-GRAPH (snapshot + replay); a v1 or v2 graph is refused at
;; OPEN-GRAPH, not silently misread.
(alexandria:define-constant +storage-version+     #x03)
;; A store whose commits are in a commit log (commit-log.lisp) says so in
;; its heap, so that an engine without the log refuses it: after a kill
;; that engine would apply part of the last commit.  The nodes are as in
;; +STORAGE-VERSION+ (GH #10077; spec, section 9).
(alexandria:define-constant +log-storage-version+ #x04)

(defvar *log-flush-interval* 0.005
  "Seconds within which the record of a :RELAXED commit is flushed: what
a power loss can take of such commits (GH #10077).")

(defvar *durability* nil
  "The level WITH-TRANSACTION asks for, for the transaction that
CALL-WITH-TRANSACTION is about to begin; NIL: the store's.")

(defvar *commits-to-files-p* nil
  "True while a test makes or opens a store as an engine before the
commit log did: a .txn file for each commit, and replication logs.  The
store stays so until it is closed.  Not for an application (GH #10078).")

(defvar *replay-segment-rebuilds* :none
  "A list, during an open's replay, of the vector segments, (OWNER .
SLOT), that a replayed vector did not fit: each is built again from the
nodes after the replay (GH #10120).  :NONE at any other time: then a
vector of another width than its segment's signals.")

(defvar *adopt-types-at-decode* nil
  "True while an open's replay decodes a record: a node of a type that
the store's schema lacks is then adopted from the registry, as its
first write adopted it (ADOPT-NODE-TYPE-BY-ID, GH #10120).")

(defvar *mapped-files* (make-hash-table :test 'eq)
  "Every file this process has mapped, as its mapping: MMAP-FILE puts
one in and MUNMAP-FILE takes it out.  Here, and not in mmap.lisp:
store-flush.lisp reads it and is compiled first (GH #10128).")

(defvar *mapped-files-lock* (bt:make-lock "mapped files")
  "Held to read or change *MAPPED-FILES*.")

(defvar *reconcile-absent-writes* nil
  "The device's graph whose log is being replayed, or NIL: a write to it
of a node that is not in the store is reconciled
(RECONCILE-ABSENT-WRITES, GH #10121).")

(defvar *replay-count-cell* nil
  "A cons whose car an open of a memory graph sets to the number of
log records it replayed, when it restored the files beside its image
(OPEN-MEMORY-GRAPH, GH #10120); NIL at any other time.")

(defvar *refuse-untrusted-files* nil
  "True when an open under :IF-NOT-CLOSED :RECOVER refuses a store whose
files may be torn and that has no checkpoint to restore from
(NO-WHOLE-CHECKPOINT-ERROR), where NIL it warns and goes on.  NIL until
a store takes checkpoints by itself (GH #10120, #10122).")

(defvar *log-in-doubt-name* "log-in-doubt"
  "The file in tx/ that says a flush of the commit log failed, and that
the log may be behind the store's data (GH #10077).")

(defvar *log-feed-name* "log-feeds"
  "The file in tx/ that says slaves or devices are sent from the store's
commit log: a role that does not feed retires none of its segments,
since it does not know the store's readers (GH #10078, #10080).")

(defvar *log-segment-size* (* 64 1024 1024)
  "A commit log's segment is not appended to once it holds this many
octets (GH #10077).")

(defvar *log-keep-size* (* 256 1024 1024)
  "The octets of its commit log that a hub keeps for devices that are
away, beyond what its readers have not had; NIL keeps every segment.
:LOG-KEEP-SIZE sets a store's own (GH #10080; the spec's section 17).")

(defvar *log-read-size* (* 1024 1024)
  "A commit log's segment is read in pieces of this many octets (GH
#10080).")

(defvar *log-room-first* (* 64 1024)
  "The octets a commit log's segment is given before its first record;
its room is a multiple of them.  A positive integer (GH #10090).")

(defvar *log-room-step* (* 1024 1024)
  "A commit log segment's room doubles up to steps of this many octets
(GH #10090).")

;; The memory-graph native image ("VGMI") carries its own format version,
;; independent of +STORAGE-VERSION+.  v8 (#187) widens type-id from 2 to 4
;; bytes; v5/v6/v7 stay readable, because a cleanly-closed memory graph's
;; image is its ONLY durable copy -- the journal is cleared on checkpoint.
;; 9 since #60 (see memory-graph.lisp's writer).  10 is 9's layout, and
;; 11 the cl-store image behind the same eight octets: an engine before
;; the commit log, which would open a store without the commits since its
;; last checkpoint, refuses both (GH #10080; the spec's section 17).
(alexandria:define-constant +native-image-version+ 10)
(alexandria:define-constant +store-image-version+ 11)
(alexandria:define-constant +image-type-id-bytes+  4)
(alexandria:define-constant +fixed-integer-64+    #x01)
(alexandria:define-constant +data-magic-byte+     #x17)
(alexandria:define-constant +lhash-magic-byte+    #x18)
(alexandria:define-constant +overflow-magic-byte+ #x19)
(alexandria:define-constant +config-magic-byte+   #x20)
(alexandria:define-constant +null-key+
  (make-array '(16) :element-type '(unsigned-byte 8) :initial-element 0)
   :test 'equalp)
(alexandria:define-constant +max-key+
  (make-array '(16) :element-type '(unsigned-byte 8) :initial-element 255)
   :test 'equalp)
(alexandria:define-constant +key-bytes+ 16)
(alexandria:define-constant +value-bytes+ 8)
(alexandria:define-constant +bucket-size+ 24)
(alexandria:define-constant +data-extent-size+ (* 1024 1024 100))

;; Initial sizes (in bytes) of the two memory-mapped allocator regions a graph
;; creates: HEAP (node/edge data) and INDEXES.  Both grow on demand via
;; extend-mapped-file, so these are just starting sizes; tune them per workload
;; via MAKE-GRAPH's :heap-size / :index-size, or by rebinding these defaults.
(defparameter *default-heap-size* (* 1024 1024 1000)
  "Initial size, in bytes, of a new graph's heap (node/edge data) region.")
(defparameter *default-index-size* (* 1024 1024 1000)
  "Initial size, in bytes, of a new graph's indexes region.")

;; Each memory-mapped file reserves a virtual-address window up front (PROT_NONE,
;; MAP_NORESERVE — address space only, no committed memory) and maps the file
;; into the head of it.  Growth re-maps more of the file into the reserved window
;; with MAP_FIXED, so the base pointer never moves and concurrent readers never
;; fault or need a lock.  A file may grow up to its reservation; exceeding it
;; signals an error.  The reservation is proportional to the file's initial size
;; (with a floor) rather than a flat huge value: a graph has ~15-20 mapped files,
;; so a flat multi-GB reservation each would reserve enormous VA per graph (which
;; can fail on macOS).  See mmap.lisp.
(defparameter *mmap-reservation-multiplier* 8
  "Growth headroom: a mapped file reserves this multiple of its initial size.")
(defparameter *mmap-min-reservation* (* 1024 1024 1024)
  "Floor, in bytes, for a mapped file's virtual-address reservation.")

;; Vector segments need their own, much larger floor.  The general 8x rule above
;; was sized for the files it was written for: heap and index files, whose size
;; is set by the schema and the workload and which a graph has ~15-20 of.  A
;; vector segment is the first mapped file whose size tracks the CORPUS, so it
;; reaches 8x of whatever it happened to be at open far sooner -- and when it
;; does, the grow fails from inside APPLY-TRANSACTION.  There is at most one
;; segment per (vertex-type, slot), not 15-20 of them.
;;
;; The floor costs nothing real to RAM, disk, or Linux commit charge: a
;; reservation is PROT_NONE + MAP_NORESERVE anonymous address space, and on
;; 64-bit the address space it consumes is irrelevant.  Exception: RLIMIT_AS /
;; `ulimit -v` counts reserved address space regardless of MAP_NORESERVE, so a
;; process capped by one (e.g. a systemd unit's LimitAS=) can fail
;; to open a graph outright even though nothing here is actually resident.
;;
;; At dimension 1024 (4,112 bytes per slot), capacity only ever advances by
;; doubling (%SEG-GROW) from CREATE-VECTOR-SEGMENT's 1024 default, so real
;; capacities are powers of two -- NOT the byte-exact 16 GiB / 4,112 =
;; 4,177,983.  The largest power-of-two capacity whose file still fits under a
;; 16 GiB floor is 2,097,152 (2^21, ~8.03 GiB of file): the next doubling,
;; 4,194,304 (2^22), needs 17,246,978,112 bytes, over the 17,179,869,184-byte
;; (16 GiB) floor.  A capacity-planning estimate must use the power-of-two
;; number, not the byte-exact one.
(defparameter *segment-min-reservation* (* 16 1024 1024 1024)
  "Floor, in bytes, for a VECTOR SEGMENT's virtual-address reservation.
Overrides *MMAP-MIN-RESERVATION* for segment files only; the multiplier still
applies, so a segment already larger than this floor divided by
*MMAP-RESERVATION-MULTIPLIER* still gets proportional headroom.")

;; The CHEAP way out of exhaustion, tried before relocation: claim the address
;; range immediately AFTER the segment's window (EXTEND-RESERVATION-IN-PLACE,
;; mmap.lisp) so the window simply grows.  M-POINTER never moves, nothing is
;; remapped, and no reader is disturbed.  When it cannot,
;; *SEGMENT-RELOCATE-ON-EXHAUSTION* below takes over.
;;
;; DO NOT EXPECT THIS TO FIRE OFTEN.  The design assumed a sparse 64-bit address
;; space means the adjacent range is usually free.  Measured, it usually is NOT:
;; Linux's default top-down mmap allocator places a mmap(NULL, ...) window flush
;; against the bottom of the existing mappings, so the range immediately ABOVE a
;; freshly created window is occupied by construction -- on both test hosts a
;; 16 GiB reservation ended exactly where libssl.so.3 begins, and claims of one
;; page through 8 GiB were all refused.  Darwin behaves the same way, and so does
;; Linux's legacy bottom-up layout.  It succeeds only where the window happens to
;; sit below a hole.  Keep it because a miss costs one mmap on an already-rare
;; path; do not plan capacity around it.  The lever that actually keeps a segment
;; from relocating is *SEGMENT-MIN-RESERVATION* above -- reserve more up front.
;;
;; Two reasons this is a knob rather than unconditional, exactly mirroring the
;; relocation switch below:
;;   1. an operator kill-switch, if claiming adjacent address space ever
;;      misbehaves on some platform: with this NIL the behaviour is precisely
;;      wave 2's -- straight to relocation;
;;   2. it is the only way left to exercise the RELOCATION path in a test.
;;      Once the adjacent claim usually succeeds, every pre-existing relocation
;;      test would quietly stop testing relocation and start testing this
;;      instead -- while still passing green.  The relocation tests therefore
;;      bind this to NIL, deliberately and visibly.
(defparameter *segment-extend-adjacent-on-exhaustion* t
  "When true (the default), a vector segment whose growth would exceed its
virtual-address reservation first tries to claim the range immediately after
its current window, growing the reservation IN PLACE without moving the
mapping.  When NIL, or when the range is not free, it falls back to
*SEGMENT-RELOCATE-ON-EXHAUSTION*.  Binding this to NIL by itself does not force
a hard abort on exhaustion -- *SEGMENT-RELOCATE-ON-EXHAUSTION* is still T by
default and will grow the segment by relocating it.  Both must be NIL to
disable growth past the reservation entirely.")

;; The floor above makes exhaustion rare; this makes it recoverable.  When a
;; segment's growth would pass its reservation, %SEG-GROW re-reserves a larger
;; window and RELOCATES the mapping into it (RELOCATE-VECTOR-SEGMENT-MAPPING,
;; mmap.lisp) instead of signalling.  That moves M-POINTER, which is only ever
;; safe for a subsystem that can exclude its own readers -- the segment can
;; (every public entry point takes its rw-lock), the heap and linear hash
;; cannot.  See docs/mmap-remap-race-plan.md Phase 3.
;;
;; Two reasons this is a knob rather than unconditional:
;;   1. an operator kill-switch: if relocation ever misbehaves on some platform,
;;      binding this to NIL used to restore the previous behaviour exactly --
;;      a clean PRE-DURABILITY abort with VECTOR-SEGMENT-CAPACITY-EXHAUSTED.
;;      Since wave 3 that is no longer true of THIS knob alone:
;;      *SEGMENT-EXTEND-ADJACENT-ON-EXHAUSTION* (above) runs FIRST, and left at
;;      its default T it can still grow the segment in place without ever
;;      reaching this knob.  Getting the strictly-safe abort back requires
;;      BOTH knobs bound to NIL;
;;   2. it is the only way left to exercise that abort path in a test.  With
;;      relocation enabled, exhaustion no longer happens, so the regression test
;;      that proves a capacity failure never leaves a persisted node without a
;;      segment entry would otherwise silently stop testing anything.
(defparameter *segment-relocate-on-exhaustion* t
  "When true (the default), a vector segment whose growth would exceed its
virtual-address reservation re-reserves a larger window and relocates its
mapping into it, under the segment's own write lock.  When NIL, such a grow
signals VECTOR-SEGMENT-CAPACITY-EXHAUSTED instead -- pre-durability on the
transaction path, so the transaction rolls back cleanly -- PROVIDED
*SEGMENT-EXTEND-ADJACENT-ON-EXHAUSTION* is ALSO NIL.  Left at its default T,
the adjacent claim it controls runs first and can still grow the segment in
place, bypassing this knob entirely; only binding BOTH to NIL restores the
strictly-safe pre-durability abort.")

;; Key namespaces
(defvar *vertex-namespace* (uuid:uuid-to-byte-array
                            (uuid:make-uuid-from-string "2140DCE1-3208-4354-8696-5DF3076D1CEB")))
(defvar *edge-namespace* (uuid:uuid-to-byte-array
                          (uuid:make-uuid-from-string "0392C7B5-A38B-466F-92E5-5A7493C2775A")))

;; Sentinel values for skip lists
(alexandria:define-constant +min-sentinel+ :gmin)
(alexandria:define-constant +max-sentinel+ :gmax)
;; A stored "this component has no value" marker for a multi-slot index key.
;; Distinct from +MIN-SENTINEL+ (which stays a pure range bound, so an exact
;; match on a null component stays expressible) and from NIL (which %INDEX-KEY
;; already uses to mean "not indexable").  (GH #107)
(alexandria:define-constant +null-component+ :gnull)
;; For views, aggregrate key symbol
(alexandria:define-constant +reduce-master-key+ :gagg)

;; index-lists
(alexandria:define-constant +index-list-bytes+ 17)

;; Type-index lock striping (GH #166).  One mutex per type-id cost 65,536 of
;; them per index per store; two types sharing a stripe now serialise, which
;; is a push or a remove on one index-list.
(alexandria:define-constant +type-index-lock-stripes+ 256)

;; Initial type-index capacity in TYPES, not the id ceiling.  The file grows
;; on demand; type-ids are assigned sequentially so the used range stays
;; dense.
(alexandria:define-constant +type-index-initial-types+ 4096)

;; ve-key / ve-index
(alexandria:define-constant +ve-key-bytes+ 20)
(alexandria:define-constant +null-ve-key+
    (make-array +ve-key-bytes+ :initial-element 0 :element-type '(unsigned-byte 8))
  :test 'equalp)
(alexandria:define-constant +max-ve-key+
    (make-array +ve-key-bytes+ :initial-element 255 :element-type '(unsigned-byte 8))
  :test 'equalp)

;; vev-key / vev-index
(alexandria:define-constant +vev-key-bytes+ 36)
(alexandria:define-constant +null-vev-key+
    (make-array +vev-key-bytes+ :initial-element 0 :element-type '(unsigned-byte 8))
  :test 'equalp)
(alexandria:define-constant +max-vev-key+
    (make-array +vev-key-bytes+ :initial-element 255 :element-type '(unsigned-byte 8))
   :test 'equalp)

;; Type bytes for serialization
(alexandria:define-constant +needs-lookup+ :needs-lookup)
(alexandria:define-constant +unknown+ 0)
(alexandria:define-constant +negative-integer+ 1)
(alexandria:define-constant +positive-integer+ 2)
(alexandria:define-constant +character+ 3)
(alexandria:define-constant +symbol+ 4)
(alexandria:define-constant +string+ 5)
(alexandria:define-constant +list+ 6)
(alexandria:define-constant +vector+ 7)
(alexandria:define-constant +single-float+ 8)
(alexandria:define-constant +double-float+ 9)
(alexandria:define-constant +ratio+ 10)
(alexandria:define-constant +t+ 11)
(alexandria:define-constant +null+ 12)
(alexandria:define-constant +blob+ 13) ;; Uninterpreted octets
(alexandria:define-constant +dotted-list+ 14)
(alexandria:define-constant +keyword+ 15)
(alexandria:define-constant +slot-key+ 16)
(alexandria:define-constant +id+ 17)
(alexandria:define-constant +vertex+ 18)
(alexandria:define-constant +edge+ 19)
(alexandria:define-constant +skip-list+ 20)
(alexandria:define-constant +ve-index+ 21)
(alexandria:define-constant +type-index+ 22)
(alexandria:define-constant +pcons+ 23)
(alexandria:define-constant +pqueue+ 24)
(alexandria:define-constant +mpointer+ 25)
(alexandria:define-constant +pcell+ 26)
(alexandria:define-constant +index-list+ 27)
(alexandria:define-constant +vev-index+ 28)
(alexandria:define-constant +bit-vector+ 29)
(alexandria:define-constant +bignum+ 30)
(alexandria:define-constant +float-vector+ 31)

;; Element type codes for a +float-vector+ payload's first byte.  The byte exists
;; so double-float and int8-quantised vectors can be added later without burning
;; another type tag.
(alexandria:define-constant +fv-single-float+ 1)
(alexandria:define-constant +fv-double-float+ 2)


;; --- Vector segment (Phase 2) on-disk layout ---------------------------------
;; A segment is a derived, mmap-backed index: one fixed-width single-float vector
;; per node, addressable by node id.  See docs/superpowers/specs/
;; 2026-07-20-vector-segments-design.md sec 5.
(alexandria:define-constant +segment-magic+ #x5647534547 ) ; "VGSEG" as bytes
(alexandria:define-constant +segment-format+ 1)
(alexandria:define-constant +segment-header-bytes+ 64)
(alexandria:define-constant +segment-id-array-offset+ 64)
;; A free slot's id-array cell holds this marker in its first 8 bytes; its second
;; 8 bytes hold the next free slot index.  Occupied cells hold a real 16-byte id,
;; whose first 8 bytes are never this value (ids are uuids; see note in
;; segment.lisp on why the marker is safe).
(alexandria:define-constant +free-slot-marker+ #xFFFFFFFFFFFFFFFF)
;; Sentinel "no slot" index -- terminates the free list and marks "id not found".
(alexandria:define-constant +no-slot+ #xFFFFFFFFFFFFFFFF)
;; The header's reserved uint64 (offset 56) doubles as a clean-shutdown flag:
;; +segment-clean+ means the file was closed cleanly and can be trusted as-is;
;; +segment-dirty+ means it is in use or was not closed (crash) and recovery
;; (later step) should rebuild from nodes.  Consulted only at open, never at
;; create.  No format-version bump: old segment files read this as 0 (dirty),
;; which correctly forces one rebuild.
(alexandria:define-constant +segment-clean-offset+ 56)
(alexandria:define-constant +segment-clean+ 1)
(alexandria:define-constant +segment-dirty+ 0)

;; User-defined type identifiers for serializing. Start at 100
(alexandria:define-constant +uuid+ 100)
(alexandria:define-constant +timestamp+ 101)
(alexandria:define-constant +geometry+ 102) ;; spatial extension (see geometry.lisp)

;; Marker byte for the INDEX key codec (index.lisp), not a general SERIALIZE
;; type -- it occupies the same byte position (right after a key's 16-byte
;; id) that a real type tag would, so the deserializer can tell an arity>=2
;; tuple from an arity-1 key whose lone value is itself a list (which
;; serializes starting with +LIST+, not this).  255 is chosen far outside
;; today's tag range (0-31, 100-102); it collides only if some future
;; SERIALIZE type ever claims byte 255, at which point this must move (GH
;; #107).
(alexandria:define-constant +index-tuple+ 255)

;; GEOS availability flags.  These are inert in core graph-db (no FFI, no libgeos
;; dependency).  The OPTIONAL `graph-db/geos' add-on system flips them at load
;; time when it successfully binds libgeos_c; the spatial refine seam
;; (geometry-ops.lisp) consults them to decide between exact GEOS topology and
;; the dependency-free fallbacks.  Core stays libgeos-free.
(defvar *geos-available-p* nil
  "True once the graph-db/geos add-on has loaded libgeos_c successfully.")
(defvar *geos-version* nil
  "GEOS C library version as a list (major minor patch), or NIL if unloaded.")
(defvar *geos-makevalid-available-p* nil
  "True when the loaded GEOS is new enough (>= 3.8) for GEOSMakeValid_r.")

(defparameter *initial-extents* 10)
(defparameter *max-locks* 10000)

(defvar *graph-hash* nil)

;; Prolog specials
(defparameter *occurs-check* t)
(defvar *trail* (make-array 200 :fill-pointer 0 :adjustable t))
(defvar *var-counter* 0 "Counter for generating variable names.")
(defvar *functor* nil "The Prolog functor currently being compiled.")
(defvar *clause-cut-flag* nil
  "While a clause body compiles into its own closure: the symbol of
that closure's CUT variable, set by a cut before it returns from the
clause block.  NIL at top level and under a barrier (clause indexing
design D3, GH #121).")
(defvar *clause-compile-count* 0
  "Clauses compiled into their own closure since the image started;
a test's evidence that an assert compiles one clause (GH #121).")
(defvar *clause-indexing* t
  "When true a call with a bound first argument tries only the clauses
whose first head argument can unify with it (design D4, GH #121).  NIL
tries every clause in order: for a PROLOG-EQUAL specialisation that
widens equality among symbols, strings, numbers or characters, and for
measuring the index in one image.")
(defvar *prolog-port-hook* nil
  "NIL, or a function of (PORT FUNCTOR ARGS DEPTH) called at :CALL,
:EXIT, :REDO and :FAIL of every goal call and at :CLAUSE when a
dispatcher tries a candidate (tracer design D1, GH #124).  Bind it;
TRACE-PROLOG sets it.")
(defvar *prolog-port-depth* 0
  "Goal calls open above the current one while the hook runs.")
(defvar *select-list* nil "Accumulator for prolog selects.")
(defvar *cont* nil "Continuation container for step-wise queries.")

;; Tabling (GH #122; docs/superpowers/specs/2026-11-10-tabling-design.md).
;; Bound fresh by SELECT and ?-, the two query roots (design D6).
(defvar *tables* nil
  "The current query's variant tables: an EQUAL hash from %VARIANT-KEY
to TBL, or NIL outside a query (design D2).")
(defvar *table-stack* nil
  "The tables whose evaluation is open, innermost first (design D3).")
(defvar *round* 0
  "The fixpoint round the open component is in (design D3).")
(defvar *answers-added* 0
  "Answers added to any table in the current round; a round that adds
none completes the component (design D3).")
(defvar *negation-floor* 0
  "The table-stack depth a read-as-closed construct was entered at; a
dependency on a table below it is unstratified (design D4).")
(defvar *table-serial* 0
  "The last CREATED-AT handed to a table of the current query (D2).")

;; The compiled query cache (GH #376;
;; docs/superpowers/specs/2026-11-10-compiled-query-cache-design.md).
(defvar *query-literals* #()
  "The literals lifted out of the running query's shape, a simple
vector %BIND-LITERALS reads by index (design D1).")
(defvar *query-run-limit* nil
  "The row cap of the running RUN-QUERY-GOALS call (design D2).")
(defvar *query-run-skip* nil
  "The rows the running RUN-QUERY-GOALS call skips first (design D2).")
(defvar *functor-generation* 0
  "Moves when a user functor's content changes; part of the compiled
query cache's key (design D3).")

#+sbcl
(defvar *prolog-global-functors* (make-hash-table :synchronized t))
#+sbcl
(defvar *user-functors* (make-hash-table :synchronized t :test 'eql))

#+lispworks
(defvar *prolog-global-functors* (make-hash-table :single-thread nil))
#+lispworks
(defvar *user-functors* (make-hash-table :single-thread nil :test 'eql))

#+ccl
(defvar *prolog-global-functors* (make-hash-table :shared t))
#+ccl
(defvar *user-functors* (make-hash-table :shared t :test 'eql))

#+ecl
(defvar *prolog-global-functors*
  (make-hash-table #+graph-db-ecl-sync-hash :synchronized
                   #+graph-db-ecl-sync-hash t))
#+ecl
(defvar *user-functors*
  (make-hash-table :test 'eql
                   #+graph-db-ecl-sync-hash :synchronized
                   #+graph-db-ecl-sync-hash t))

(defparameter *prolog-trace* nil)
(alexandria:define-constant +unbound+ :unbound)
(alexandria:define-constant +no-bindings+ '((t . t)) :test 'equalp)
(alexandria:define-constant +fail+ nil)

;;; Deterministic commit refusals (GH #151).  A CONSTRAINT-VIOLATION is a
;;; pure function of the write and the schema -- retrying the same write
;;; can never succeed -- which is what lets the peer push path reject an op
;;; instead of re-streaming it forever.  Every constraint family's condition
;;; inherits it: unique, value, cardinality, domain/range, vector dimension
;;; (core) and the spacetime disjointness conditions.

;; GH #92.  Lives HERE, not transactions.lisp: vertex.lisp/edge.lisp
;; compile first and bind it in MAP-VERTICES/MAP-EDGES -- a later defvar
;; would leave those bindings lexical and the opt-out silently inert.
(defvar *record-reads* t
  "When true (the default), a transactional read joins the read-set and
so participates in OCC backward validation.  MAP-VERTICES/MAP-EDGES bind
this NIL under :RECORD-READS NIL -- the explicit opt-out of
serializability against a whole scanned corpus (GH #92).")

;; GH #408.  Here for the same reason as *RECORD-READS*: vertex.lisp,
;; edge.lisp and index.lisp consult it and cardinality.lisp binds it.
(defvar *read-own-writes* t
  "When true (the default), a read inside a read-write transaction sees
the transaction's own creates, updates and deletes.  Bound NIL underneath
a commit view -- %COMMIT's validators, VALIDATE-WRITES and the evaluators
that add their own write-set delta -- so those read committed state
(spec 2026-10-29-read-your-own-writes-design.md, §4.6).")

(define-condition constraint-violation (error) ()
  (:documentation "Superclass of every DETERMINISTIC commit refusal: the same
write against the same schema is refused again, however often it is retried.
Transient failures (conflicts, I/O) are never subclasses (GH #151)."))

(defgeneric peer-refusal-text (condition)
  (:documentation "CONDITION's report as a string a peer device whose op
it refused may read: the rule, and what the op itself carried, never
another node's id or the hub's data (GH #584).  The default names the
condition's type only; specialize it for a refusal of your own.")
  (:method ((c constraint-violation))
    (format nil "~A refused the op." (type-of c))))

(define-condition vector-dimension-violation (constraint-violation)
  ((slot :initarg :slot :reader vdv-slot)
   (owner :initarg :owner :reader vdv-owner)
   (actual :initarg :actual :reader vdv-actual)
   (expected :initarg :expected :reader vdv-expected))
  (:report (lambda (c s)
             (format s "vector-index slot ~A on ~A: vector length ~D does ~
not match established segment dimension ~D"
                     (vdv-slot c) (vdv-owner c) (vdv-actual c)
                     (vdv-expected c)))))

(defmethod peer-refusal-text ((c vector-dimension-violation))
  (princ-to-string c))                  ; the op's own vector and slot

;;; A precondition the query layer checked deliberately and the CALLER
;;; failed (GH #286): an unindexed slot, an unscoped spatial class, a wrong
;;; index arity.  Distinct from SIMPLE-ERROR / TYPE-ERROR so a server can
;;; answer 400 for these and 500 for an engine defect; QUERY-PARAM-ERROR
;;; (query/dsl.lisp) is its DSL-level subclass.

;;; #60 spec §4.4: what an UNNAMED spatial query does on a class with several
;;; geometry slots.  :ERROR (default) signals QUERY-PRECONDITION-ERROR;
;;; :FIRST-DECLARED tests the first declared slot and warns once per class.
;;; A transition switch for consumers porting to :SLOT; removed in the next
;;; major release after they have.  Defined here so every file binds the
;;; same special (the GH #92 trap).
(defvar *spatial-unnamed-slot-policy* :error
  "How an unnamed spatial query resolves on a class with several geometry
slots: :ERROR (default) or :FIRST-DECLARED (first declared slot, one warning
per class).  Transitional (#60).")

;;; One running query's control (GH #519).  Here, not in prologc.lisp:
;;; %TICK reads the special and is inlined into every compiled clause
;;; (the GH #92 trap).
(defstruct (query-control (:constructor make-query-control ()))
  "A handle on the queries run while it is bound to *QUERY-CONTROL*.
STOP is NIL, or the reason another thread gave to REQUEST-QUERY-STOP;
INFERENCES counts the inferences made under it, budget or no budget.
Trap: a control stays stopped, so use one per request."
  (stop nil)
  (inferences 0 :type fixnum))

(defvar *query-control* nil
  "NIL, or the QUERY-CONTROL the queries of this dynamic extent count
into and are stopped through (GH #519).")

(defun request-query-stop (control &optional (reason t))
  "Ask every query running under CONTROL to end: each signals
PROLOG-RESOURCE-ERROR at its next inference.  Safe from any thread.
Returns CONTROL.  Trap: a query between inferences (blocked in a
foreign call, say) ends only when it next makes one."
  (setf (query-control-stop control) (or reason t))
  control)

(define-condition query-precondition-error (error)
  ((reason :initarg :reason :reader query-precondition-error-reason))
  (:report (lambda (c s)
             (format s "~A" (query-precondition-error-reason c)))))

;;; Store migration specials (#636).
(defvar *store-migrations* (make-hash-table :test 'equal)
  "Registry of declared store migration steps, name -> STORE-MIGRATION.")

(defvar *store-migration-preflight-checks* nil
  "List of (graph) -> ignored functions run before MIGRATE-STORE;
each signals to refuse.")

(defvar *folder-wait* 10
  "Seconds to wait for other programs, such as a virus scanner, to let go of
a closed store: on Windows, of all files in a directory being renamed; and
everywhere, of a .dirty that a close could not delete (GH #10009).")

(defvar *minimum-disk-room* (* 256 1024 1024)
  "The octets that must be free on a store's disk, beside room for the
transaction, for a commit to write to it; below, it signals
DISK-ROOM-LOW-ERROR.  NIL checks nothing.  Asked on Windows only, where a
full disk can stop a commit half applied (GH #10008).")
