# The store's one migration: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking. The coding tasks go to `local-agent` workers; tasks marked "session" stay in the session.

**Goal:** One call at start moves a store written by earlier code to
what today's code writes: link relations' vertex claims to link
claims, the rules layer's derivation records to edges, and the sweeps,
with every reader answering as before (#636).

**Architecture:** A step list in the core with a record per store
(`migrations.sexp`), checked by `open-graph`; the spacetime add-on
declares the claim move and the sweep, the rules add-on the derivation
move and its new writer. A moved claim carries its old vertex's id and
each version's commit epoch in two fields of the family's link class.

**Tech stack:** Common Lisp (SBCL), FiveAM, the engine's core,
spacetime and rules systems.

**Spec:** `docs/superpowers/specs/2026-12-17-store-migration-design.md`
(cited as "spec 4.3" and so on). Read section 1 first: Kevin's six
answers bind every task.

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments that point at
  the spec or #636 (`~/.claude/CLAUDE.md`).
- No host names in this public repo; issues and docs domain-neutral.
- Every special variable a file earlier in `graph-db.asd` binds is
  `defvar`ed in `globals.lisp` (CLAUDE.md, engine traps);
  `tests/check-build-warnings.sh` must stay clean.
- FiveAM names: grep the suite's directory before naming a test or a
  helper; prefix this unit's `sm-` (core), `mg-` (spacetime), `dm-`
  (rules).
- A test that compares nodes binds `graph-db::*cache-enabled*` to nil.
- A plain `open-graph` of a store with nothing to move writes no file
  (#543: an open leaves a store's files as they were).
- Names, exactly: `def-store-migration`, `migrate-store`,
  `store-migration-pending`, `*store-migration-preflight-checks*`,
  `:if-migration-pending` (`:error` `:migrate` `:open`),
  `:migration-backup`, `migrations.sexp`, `drop-stored-slots`,
  `resolve-moved-node`; in spacetime `moved-from`, `carried-epoch`,
  `moved-claim`, `unresolved-link-ends`, `migration-unresolved-ends`,
  `migration-refused-on-peer-store`, `:claim-elsewhere`; step names
  `"graph-db.spacetime/link-claims"`, `"graph-db.spacetime/endpoints"`,
  `"graph-db.rules/derivations"`.
- Run each task's verify as written; never the full CI set by hand.

## Review focus

1. Two nodes on one identity key, one retracted and one current
   (cl-llm re-records a belief that way): each moves to its own edge,
   and the derivation of the current one ends at the current node.
   Tests in Tasks 5 and 6.
2. A link claim whose ends are both claims that move in the same run
   (a claim about a claim, both of link relations): the citing edge
   ends at the moved edge, not a deleted vertex. Test in Task 5.
3. A run killed between a batch's create and its last version, then
   rerun with `:migrate`: every version present once, in order, with
   its carried epoch. Test in Task 5 (by signalling from a hook
   between transactions) and Task 2 (the `.dirty` path).
4. A store whose relation has only value objects under a link
   relation's name (#630 5.4): nothing moves, nothing is pending, the
   open writes nothing. Test in Task 5.
5. An as-of-epoch read at an epoch between two old versions of a
   moved claim answers the earlier version, as before the move. Test
   in Task 4.

---

### Task 0: caller audit (session, not delegated)

CLAUDE.md, "Audit the callers before changing what an API answers".
What changes an answer:

- `open-graph` signals `store-migration-pending` for a store with
  work, where today it opens.
- `premises-of` answers, for a derivation edge, the node it ends at;
  today it resolves the premise's key current over retracted. They
  differ only for a retracted record whose premise key was later
  re-recorded on a new node (spec 6.1; Task 6 keeps a current
  record's edge on the current node).
- `claim-commit-epoch` answers a moved claim's carried epoch.
- `make-graph` writes `migrations.sexp`; `delete-claims-by-producer`
  is refused on a premise a derivation edge cites (Kevin's answer 4).

- [ ] Search every Lisp repo checked out here (not the live checkouts),
  fresh clones of the private consumers, and GitHub code search for
  callers of `open-graph`, `premises-of`, `dependents-of`,
  `claim-commit-epoch`, `delete-claims-by-producer` over rule
  premises, and anything listing a graph directory's files.
- [ ] Post the findings on #636 before Task 1's code changes.

### Task 1: the step list, the record, `migrate-store` (core)

**Files:** create `store-migration.lisp`, placed in `graph-db/core`'s
components after `"spatial-registry"` with `:depends-on ("index")`;
modify `globals.lisp` (specials), `conditions.lisp` (conditions),
`package.lisp` (exports); create `tests/store-migration-tests.lisp`,
added last in `graph-db/test`'s components, suite
`store-migration-suite`.

**Interfaces (produces):**
- `(def-store-migration name &key phase after before fingerprint
  pending-p run)`, a macro over `(%declare-store-migration ...)`; NAME
  a string; PHASE `:before-serving` or `:after-serving`; AFTER/BEFORE
  lists of names; FINGERPRINT, PENDING-P, RUN function designators:
  `() -> printable`, `(graph) -> generalized boolean`,
  `(graph &key limit) -> done-p`. Redeclaring a name replaces it.
  Stored in `*store-migrations*` (an `equal` hash table, name to a
  `store-migration` struct).
- `(store-migration-order) -> list of structs`: topological by AFTER
  and BEFORE, ties by name; `:before-serving` before `:after-serving`;
  signals `store-migration-order-error` (`:reason` `:cycle`,
  `:missing-step` with the name, `:phase` for a before-serving step
  after an after-serving one).
- `(read-store-migration-record location) -> plist` with `:done`, a
  list of `(name :fingerprint F :finished UNIVERSAL-TIME :epoch N
  :counts PLIST)`, and `:in-progress`, nil or `(:step NAME :backup
  NAMESTRING)`; a missing file reads as `(:done () :in-progress nil)`.
  `(write-store-migration-record location record)`: temp file and
  rename, under `with-sidecar-output`.
- `(store-migration-candidates location) -> structs`: declared steps
  not in the record's `:done` at their current fingerprint.
- `(pending-store-migrations graph &key phase) -> structs`: candidates
  whose `pending-p` is true on GRAPH, in order; PHASE restricts.
- `(migrate-store graph &key phase limit) -> record`: spec 4.4. Before
  any step: runs every function in
  `*store-migration-preflight-checks*` (each `(graph)`, signals to
  refuse); signals if `*transaction*` is bound. For each candidate in
  order, filtered by PHASE: when `pending-p` is false, record it done
  with empty counts; else call RUN with `:limit` until it returns
  true, then record. A RUN's second value, a plist, is the counts.
  Signals `store-migration-failed` wrapping a step's error, naming the
  step, with the original as `:cause` (the record unchanged for that
  step). A memory graph: returns the empty record, runs nothing.
- Conditions: `store-migration-pending` (`:location`, `:steps` the
  names), `store-migration-order-error`, `store-migration-failed`; all
  `error`s.

- [ ] **Step 1: write the failing tests** (`sm-` steps declared in the
  test file; each test removes its steps in an `unwind-protect`):
  - `sm-order-by-after-and-before`: three steps with AFTER and BEFORE
    order as declared; ties by name.
  - `sm-order-refuses-a-cycle`, `-a-missing-step`, `-phase-order`:
    the condition and its reason.
  - `sm-record-round-trip`: write then read equal; a missing file
    reads empty; `*print-length*` bound to 2 around the write changes
    nothing.
  - `sm-candidates-by-fingerprint`: a done step is not a candidate; a
    changed fingerprint makes it one.
  - `sm-migrate-runs-in-order-and-records`: two steps that push their
    names; the record lists both with counts; a second call runs none.
  - `sm-step-with-no-work-is-recorded-not-run`.
  - `sm-run-called-until-done`: a RUN returning nil twice then t is
    called three times, each with the `:limit` given.
  - `sm-phase-before-serving-stops`: an after-serving step is left.
  - `sm-preflight-refuses`: a check that signals stops every step.
  - `sm-step-error-names-the-step`: the record lacks that step; the
    earlier step stays recorded.
  - `sm-inside-a-transaction-refused`, `sm-memory-graph-runs-nothing`.
- [ ] **Step 2:** run, see each fail for its reason.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-suite.sh store-migration-suite &&
  tests/check-build-warnings.sh` exit 0.
- [ ] **Step 5:** commit.

### Task 2: the open, the copy, the stamp (core)

**Files:** modify `graph.lisp` (`open-graph`, `make-graph`),
`backup.lisp` (`migrate-graph`), `txn-log.lisp` (`replay`),
`store-migration.lisp`; tests in `tests/store-migration-tests.lisp`.
`graph.lisp` loads before `store-migration.lisp`: reach it through
`declaim ftype` forward declarations, as `spatial-registry.lisp` is
reached.

**Interfaces:**
- Consumes Task 1's record, candidates, `pending-store-migrations`,
  `migrate-store`.
- `open-graph` gains `(if-migration-pending :error)` and
  `(migration-backup nil migration-backup-p)`. Spec 4.3 and 4.6 as
  amended (81f865e), in this order:
  1. `:slave-p` or `:shadow-p`: no check at all.
  2. Read the record. With `.dirty` present, an `:in-progress` entry
     and `:migrate`, open as `:if-not-closed :recover` would.
  3. Open (`%open-graph-1`). No candidate step: return the graph.
  4. Ask `pending-store-migrations graph :phase :before-serving`.
     None: return the graph, nothing written.
  5. `:error`: `close-graph`, signal `store-migration-pending`.
     `:open`: return the graph.
  6. `:migrate` with no `:in-progress` entry: refuse (an `error`,
     before closing) unless MIGRATION-BACKUP was given; a non-nil one
     must not exist or be empty. `close-graph`, copy the directory
     (`uiop` copy of every file, recursively; the store is closed
     cleanly, so no `.dirty`), open again, write the record with
     `:in-progress (:step FIRST :backup DIR)` (DIR nil when the
     caller passed nil).
  7. With an `:in-progress` entry already: no copy; a
     MIGRATION-BACKUP naming another directory is ignored with a
     `warn` naming the recorded one.
  8. `migrate-store graph :phase :before-serving`; then write the
     record without `:in-progress`; return the graph. On any error in
     7–8: `close-graph`, keep the entry, resignal.
- `make-graph` writes the record with every declared step done at its
  current fingerprint (`:counts nil`, `:epoch` the store's).
- `migrate-graph` copies the source's `migrations.sexp` over the new
  store's, or deletes the new store's when the source has none.
- `replay` into a graph deletes its `migrations.sexp` before the first
  write.

- [ ] **Step 1: write the failing tests**, with one `sm-` step whose
  PENDING-P reads a vertex type's count in the store:
  - `sm-open-with-no-work-writes-nothing`: file list and each file's
    size and write date equal before and after the open.
  - `sm-open-refuses-pending-by-default`: the condition names the step;
    the store is then closed cleanly (no `.dirty`).
  - `sm-open-migrate-copies-then-runs`: the backup holds the store's
    files as they were; the step ran; the record has no in-progress.
  - `sm-open-migrate-needs-a-backup-argument`, `-refuses-a-non-empty-
    backup`, `-with-backup-nil-copies-nothing`.
  - `sm-open-migrate-error-keeps-in-progress`: a RUN that signals; the
    rerun takes no second copy (the backup's write dates unchanged) and
    finishes.
  - `sm-open-migrate-after-a-crash`: write `.dirty` and an in-progress
    entry by hand over a closed store; `:migrate` recovers and
    finishes; the same without the entry is refused with
    `store-not-closed-cleanly-error`.
  - `sm-open-option-open`, `sm-slave-open-skips-the-check` (a
    `:slave-p` open of a store with a pending step opens).
  - `sm-make-graph-stamps-the-record`, `sm-migrate-graph-carries-the-
    record`, `sm-replay-drops-the-stamp`.
- [ ] **Step 2:** run, see each fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-suite.sh store-migration-suite &&
  tests/run-suite.sh backup-suite && tests/check-build-warnings.sh`
  exit 0.
- [ ] **Step 5:** commit.

### Task 3: dropping a stored slot, and an old id (core, REST, GUI)

**Files:** modify `interface.lisp` (`drop-stored-slots`),
`store-migration.lisp` (`resolve-moved-node`), `rest.lisp`,
`gui/api.lisp`, `package.lisp`; tests in
`tests/store-migration-tests.lisp` and `tests/gui/` (the GUI suite's
API tests file; grep for `api-graph-node` there).

**Interfaces (produces):**
- `(drop-stored-slots node slot-names &key (graph *graph*)) -> node`:
  inside a transaction (signals `no-transaction-in-progress`
  outside); copies NODE, removes the stored data entries of
  SLOT-NAMES (symbols or keywords) the node's class no longer
  declares, and writes the copy with `update-node`. A name the class
  still declares signals an `error` and writes nothing.
- `(defgeneric resolve-moved-node (graph id))`, default method NIL:
  the node a node of ID was moved to, for an id that no longer finds
  a live node. Spacetime adds the method (Task 4).
- REST `rest-get-vertex`: on a miss, `resolve-moved-node`; a node
  found answers 301 with `Location` its `/graph/NAME/edge/ID` (or
  `/vertex/ID`). GUI `api-graph-node`: on a miss, the same lookup;
  the node found is rendered as if asked for, with `"movedFrom"`
  the id asked.

- [ ] **Step 1: write the failing tests:**
  - `sm-drop-stored-slots`: a runtime vertex type with slots `a` and
    `b` (`create-vertex-type`), a node with both, the type redefined
    with `a` only; the stored data still holds `b`; after
    `drop-stored-slots` and a close and an open with the cache off it
    does not; `a` unchanged.
  - `sm-drop-stored-slots-refuses-a-declared-slot`,
    `-outside-a-transaction`.
  - `sm-resolve-moved-node-default-nil`.
  - In the GUI suite, with a method on `resolve-moved-node` specialised
    for the test: `api-node-resolves-a-moved-id`; and a REST test in
    the main suite's REST file: `rest-vertex-redirects-a-moved-id`
    (301, `Location`).
- [ ] **Step 2:** run, see each fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-suite.sh store-migration-suite &&
  tests/run-suite.sh rest-suite && tests/run-system-tests.sh
  graph-db/gui-test` exit 0 (grep `tests/` for the REST suite's real
  name first and use it).
- [ ] **Step 5:** commit.

### Task 4: the link class's two fields, the epoch readers, the rule's exceptions (spacetime)

**Files:** modify `spacetime/claim.lisp` (`def-claim-classes`' link
class), `spacetime/claim-query.lisp` (`claim-commit-epoch`,
`%claim-as-of-epoch`), `spacetime/claim-link.lisp`
(`%relation-held-as-vertices-p`, `%representation-violation`),
`spacetime/package.lisp`; create `spacetime/migrate.lisp` (empty
but for `moved-claim` and the `resolve-moved-node` method; Task 5
fills it), added after `"functors"` in `graph-db/spacetime`; create
`tests/spacetime/migrate-tests.lisp`, added last in
`graph-db/spacetime-test`, suite `migrate-suite` under the spacetime
suite.

**Interfaces (produces):**
- The link class `<FAMILY>-LINK` gains slots `moved-from` (initform
  nil; a 16-byte id or nil) and `carried-epoch` (initform nil; an
  integer or nil), accessors `claim-moved-from`,
  `claim-carried-epoch`, exported. Nil on every natively written link.
- `claim-commit-epoch`: a version's `carried-epoch` when it has one,
  else as today. `%claim-as-of-epoch`: each history entry's epoch is
  the version's `carried-epoch` when present, else the commit epoch.
- `*migrating-link-classes*` (a `defvar` in `spacetime/claim-link.lisp`,
  nil): while bound to a list, `%representation-violation` answers
  nil for `:relation-has-vertex-claims` on a create of a class in it.
- `%relation-held-as-vertices-p` counts a stored binary vertex claim
  only when both its ends resolve to a live node (`%link-end`'s
  resolution, without signalling): Kevin's answer 6.
- `(moved-claim graph old-id) -> link claim or nil`: the deleted
  vertex OLD-ID (looked up with deleted nodes included), its identity
  key, `claims-by-identity-key`, the one whose `claim-moved-from`
  equals OLD-ID. Nil when the vertex left no trace. No index on
  `moved-from` (the spec's section 9 said one): the old vertex is the
  index, and a lookup is rare; record this in the spec's "As built".
- `resolve-moved-node` method on `graph` calling `moved-claim`.

- [ ] **Step 1: write the failing tests** (fixture after
  `with-cl-graph` in `tests/spacetime/claim-link-tests.lisp`: a thing
  source, a family `mg-fact` with `:links t`, link relation `mg-knows`):
  - `mg-link-fields-nil-on-a-native-link`.
  - `mg-commit-epoch-prefers-carried`: a link written with
    `:carried-epoch 7` answers 7; one without answers its commit
    epoch.
  - `mg-as-of-epoch-reads-carried` (Review focus 5): a link created
    with carried 10, updated through `copy` + `update-node` with
    carried 20; `claims-touching ... :as-of-epoch 15` answers the
    first version, `:as-of-epoch 25` the second, `:as-of-epoch 5`
    none.
  - `mg-exemption-admits-the-first-edge`: a stored vertex claim of a
    relation then declared a link; the first edge refused; with
    `*migrating-link-classes*` bound to its class, admitted.
  - `mg-gone-end-does-not-block-the-first-edge`: the stored claim's
    object thing deleted; the first edge is admitted with no binding;
    a new vertex claim of the relation is still refused.
  - `mg-moved-claim-finds-the-edge`: by hand, delete a vertex claim
    and create its link with `:moved-from` its id; `moved-claim` and
    `resolve-moved-node` answer the link; an unknown id answers nil.
- [ ] **Step 2:** run, see each fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-system-tests.sh
  graph-db/spacetime-test && tests/check-build-warnings.sh` exit 0.
- [ ] **Step 5:** commit.

### Task 5: moving link claims, and the sweep (spacetime)

**Files:** `spacetime/migrate.lisp`, `spacetime/package.lisp`,
`tests/spacetime/migrate-tests.lisp`.

**Interfaces:**
- Consumes Tasks 1, 4; `%link-end`, `%make-link-claim`,
  `claims-by-relation`, `link-claim-endpoints`.
- `(unresolved-link-ends graph) -> list` of plists `(:family F
  :relation R :role :subject|:object :namespace NS :key K :reason
  :none|:ambiguous|:another-store :count N)`, for every claim the
  step would move (spec 5.1), excluding gone ends (spec 5.2, answer
  6): a thing end whose only node of that key is deleted, a `:claim`
  end whose key resolves to nothing.
- `migration-unresolved-ends` (`:ends` that list),
  `migration-refused-on-peer-store` (`:steps`): `error`s.
- `(move-link-claims graph &key (limit 500)) -> (values done-p
  counts)`, the RUN of `"graph-db.spacetime/link-claims"`
  (`:before-serving`; FINGERPRINT the sorted list of `(family .
  relation)` strings of every declared link, `derivation` excluded;
  PENDING-P: some link class and thing namespace for which
  `%relation-held-as-vertices-p` is true, or an unfinished move,
  below). Spec 5.1–5.6, and:
  - a `peer-graph` with work: signal `migration-refused-on-peer-store`
    before any write;
  - first call: `unresolved-link-ends`; non-empty: signal
    `migration-unresolved-ends`, nothing written;
  - unfinished moves first: a link claim with `moved-from` whose
    revision is below the old vertex's last revision gets its
    remaining versions (spec 5.6);
  - then up to LIMIT claims: one create transaction (delete the
    vertex and its `subject-of`, `object-of`, `producer-of` edges;
    create the link through `%make-link-claim` with the oldest
    retained version's slots, `:revision`, `:subject-node`,
    `:object-node`, `:moved-from`, `:carried-epoch`; re-home every
    link claim ending at the vertex, recursively, spec 5.4), with
    `*migrating-link-classes*` bound to the classes being moved and
    the ends re-resolved; then one transaction per version depth, each
    version written as `copy` + slot values + `carried-epoch` +
    `update-node` (never `save`, which restamps);
  - counts: `:moved`, `:rehomed`, `:versions`, `:stayed` (gone ends);
  - done-p when no claim is left to move and no move is unfinished.
- `"graph-db.spacetime/endpoints"`: `:after-serving`, `:after`
  `"graph-db.spacetime/link-claims"`; RUN loops
  `link-claim-endpoints graph :limit LIMIT` until it links 0;
  PENDING-P true (its check is the run).

- [ ] **Step 1: write the failing tests**, each writing the old form
  by declaring the relation a link only after the claims are stored
  (`create-claim-link` at run time, as `claim-link-tests` does for
  adoption), then `migrate-store`:
  - `mg-moves-current-retracted-and-history`: a current claim, a
    retracted one, one with three versions; after: three link claims,
    same identity keys, `claim-current-p` as before, each version's
    slots and version stamp in `edge-history` oldest first, no vertex
    claim of the relation left live, the readers (`claims-touching`
    by subject and by object, `claim/7` through
    `run-guarded-prolog`) answer as before the move.
  - `mg-two-nodes-on-one-key` (Review focus 1).
  - `mg-citation-is-rehomed` and `mg-citation-of-a-citation`
    (Review focus 2): a link claim with a `:claim` end at a moved
    claim ends at the new edge; one level further too.
  - `mg-own-edges-go`: no live `subject-of`, `object-of`,
    `producer-of` from the old vertex; the link has its
    `producer-of` (a producer namespace declared).
  - `mg-unresolved-ends-refuse-and-write-nothing`: no node, two
    nodes, another store's: listed, store unchanged; an application
    step declared `:before` the engine's that makes the missing node,
    then the move.
  - `mg-gone-ends-stay`: a deleted thing end and a `:claim` end that
    resolves to nothing stay vertex claims, counted `:stayed`.
  - `mg-value-objects-stay` (Review focus 4).
  - `mg-bounded-keep-revisions`: a family with `:keep-revisions 1`
    whose older versions were reaped; the link starts at the retained
    revision number, and an older as-of read answers a reaped claim
    as before.
  - `mg-interrupted-and-resumed` (Review focus 3): a `:run` wrapper
    that signals after the create transaction; rerun; every version
    once, in order.
  - `mg-peer-store-refused`, `mg-epochs-carried` (each version's
    `claim-commit-epoch` equals the old version's), `mg-old-id-
    resolves`, `mg-later-link-declaration-is-pending-again` (the
    fingerprint), `mg-sweep-step-links-endpoints`.
- [ ] **Step 2:** run, see each fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-system-tests.sh
  graph-db/spacetime-test && tests/check-build-warnings.sh` exit 0.
- [ ] **Step 5:** commit.

### Task 6: derivations as edges (rules)

**Files:** modify `rules/schema.lisp`, `rules/run.lisp`
(`%reconcile-provenance`, `premises-of`, `dependents-of`),
`rules/forward.lisp` (the preflight check), `rules/package.lisp`;
create `tests/rules/derivation-edge-tests.lisp`, added last in
`graph-db/rules-test`, prefix `dm-`.

**Interfaces:**
- `def-rules-schema`: `derivation` declared `:links t` (keeping
  `:producer-links nil`), and `derived-from` its link relation
  (`def-claim-link derivation derived-from GRAPH-NAME`, the class
  symbol in `graph-db.rules`).
- `%reconcile-provenance` writes a wanted pair: premise in this store
  (name nil): `make-claim 'derivation` with `:subject-node` the
  derived claim it holds and `:object-node`
  `(claim-by-identity-key graph premise-key)`; premise elsewhere:
  `make-derivation-binary` with `:object-namespace :claim-elsewhere`
  and `:method` the store name. A kept same-store pair whose edge
  ends at a node other than that current premise: retract it and
  write a new one (spec 6.1). A kept pair whose store changed form
  (same store to elsewhere or back): retract and write the other form.
- `premises-of`: under `(let ((graph-db:*edge-liveness-only* t)) ...)`,
  the far ends of the claim's outgoing `derived-from` edges, current
  and retracted, plus each `:claim-elsewhere` record's premise
  resolved as today by its `method`'s store in SCOPE.
- `dependents-of`: the near ends of the claim's incoming
  `derived-from` edges, plus `:claim-elsewhere` records naming the
  claim's key (by `claims-touching graph 'derivation :claim-elsewhere
  key :role :object`), with CURRENT as today.
- A check pushed on `graph-db:*store-migration-preflight-checks*`
  that signals when forward rules are enabled on the graph.

- [ ] **Step 1: write the failing tests:**
  - `dm-derivation-is-an-edge`: a rule run's derivation of a
    same-store premise is a `derived-from` edge from the derived
    claim to the premise, either of which a link claim.
  - `dm-premises-and-dependents-by-edge`: the answers equal the
    rule's premises; after a premise is retracted and the rule rerun,
    a retracted record's premise is still listed.
  - `dm-re-recorded-premise-moves-the-edge` (Review focus 1).
  - `dm-premise-elsewhere-is-a-value-record`: a two-store run;
    `premises-of` with and without the other store in scope.
  - `dm-cited-premise-not-deletable`: `delete-claims-by-producer` on
    it signals `endpoint-has-link-claims`; `retire-rule` works.
  - `dm-firing-derivations-are-edges`: a production's firing stays a
    vertex claim; its derivations are edges.
  - `dm-migration-refused-under-forward-rules`.
- [ ] **Step 2:** run, see each fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-system-tests.sh
  graph-db/rules-test && tests/check-build-warnings.sh` exit 0.
- [ ] **Step 5:** commit.

### Task 7: moving stored derivation records (rules)

**Files:** create `rules/migrate.lisp`, last in `graph-db/rules`;
tests in `tests/rules/derivation-edge-tests.lisp`.

**Interfaces:**
- `"graph-db.rules/derivations"`: `:before-serving`, `:after`
  `"graph-db.spacetime/link-claims"`; FINGERPRINT a constant;
  PENDING-P: a stored `derivation` vertex claim of relation
  `"derived-from"` with object namespace `:claim`, or an unfinished
  move. RUN, spec 6.4: method nil and both keys resolve: moved as Task
  5 moves a claim (reuse its internal mover; export nothing new);
  method a store name: one new version on the same node with object
  namespace `:claim-elsewhere`; a key resolving to nothing: stays,
  counted `:stayed`.
- The old form for tests: in one image `derivation` already has its
  link, so the commit refuses an old-form record. The tests write
  them with `make-derivation-binary` and `:object-namespace :claim`
  inside `(let ((graph-db.spacetime::*representation-checks-off* t))
  ...)`, a variable this task adds, nil by default, read first by
  `%validate-claim-representation`, documented as test-only. The
  cross-version test (Task 8) writes the real old form.

- [ ] **Step 1: write the failing tests:** `dm-stored-records-move`
  (premises-of and dependents-of answer as before, epochs carried),
  `dm-stored-record-elsewhere-renamespaced` (same id, one more
  version), `dm-stored-record-to-nothing-stays`, `dm-derivation-step-
  runs-after-the-claim-move` (a record whose premise is a moved link
  claim ends at the edge).
- [ ] **Step 2:** run, see each fail.
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-system-tests.sh
  graph-db/rules-test && tests/check-build-warnings.sh` exit 0.
- [ ] **Step 5:** commit.

### Task 8: the cross-version test (session, or a coder with the scripts)

**Files:** create `tests/spacetime/migrate-across-versions.sh`,
`tests/spacetime/migrate/write-old.lisp`,
`tests/spacetime/migrate/migrate-new.lisp`; modify
`.github/workflows/test.yml` (a step after the adoption step, with
`git fetch --depth 1 origin c2a61ca` first).

- Image one loads the engine at `c2a61ca` (this unit's base, from a
  `git worktree add --detach` under the script's scratch, its own
  `CL_SOURCE_REGISTRY`), under a system clock: a thing source, a
  family without links, a rules schema, a rule deriving from it run
  once, a claim updated twice, one retracted, one citation of a claim
  (`:claim` end), closed cleanly.
- Image two loads this checkout, declares the family `:links t` with
  the relation a link: the open signals `store-migration-pending`;
  `:migrate` with a backup migrates; every claim, version, retraction,
  `premises-of`, `dependents-of`, `claim-commit-epoch` and an
  as-of-epoch read before the move answer as image one recorded them
  (image one prints them to a file the second reads).

- [ ] Write the script and both images; see image two fail on this
  branch's Task 4 commit (no move yet) and pass at the head.
- [ ] Verify: `tests/spacetime/migrate-across-versions.sh` exit 0.
- [ ] Commit.

### Task 9: documents (session)

Spec section 13: the manual's claim chapter and upgrade section,
`docs/rules.md` (provenance as edges, the hold, a premise elsewhere),
`docs/porting-to-link-claims.md` section 8 (#635), the CHANGELOG with
an upgrade note, `docs/codebase-notes.md`, `docs/architecture.md`
(`migrations.sexp` in "On disk", the claim figure via the `diagrams`
skill), an "As built" section in the spec for every departure.

### Task 10: the measurement (session)

Spec section 11: a fresh copy of the consumer's benchmark template, in
that consumer's image pointed at this branch through a private ASDF
registry entry; a set of its thing-to-thing relations declared links;
`:migrate`; claims moved a second with and without history, the pause
per 100,000 claims, each sweep's time. Into `docs/perf-baselines.md`
(no host name) and on #636. If the image cannot be pointed at this
branch, say so on #636 and leave the acceptance line open.

### Task 11: the finish (session)

- [ ] `tests/coverage.sh` on the main, spacetime and rules systems,
  then `tests/coverage-report.py changed DIR c2a61ca`: each listed
  line gets a test or a reason.
- [ ] Each guard's test seen failing with the guard removed.
- [ ] A fresh whole-branch review; findings fixed with a test seen
  failing first.
- [ ] `tests/check-build-warnings.sh`; the main, spacetime, rules,
  query and GUI systems; the adoption and cross-version scripts.
- [ ] File cl-llm's steps as a cl-llm issue (spec 8).
- [ ] Hand over on #636 (`Ready for review:`), the branch unpushed.
