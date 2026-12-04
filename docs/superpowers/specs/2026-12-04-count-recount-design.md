# A count rebuild that reads each node once: design

**Issue:** kraison/vivace-graph#538. **Builds on:** #361 (the count
index), #521 (the count journal; its rulings C4, C7 and C8 say when a
recovery still rebuilds by scan). **Date:** 2026-12-04. **Status:**
approved by Kevin 2026-12-04, section 6's three calls as proposed.
Approach chosen by Kevin the same day: make the recount fast
(section 2); built the same day (section 8 says what the building
changed).

## 0. Problem

Where a recovering open cannot believe the count journal it rebuilds
every count map by scan: after the machine has booted, on a store
that never finished an open under an engine with the journal, after
a transaction too large for the journal's record, for a peer role or
a B+ tree map, and where a scan is owed. `rebuild-count-indexes` also
runs when a re-applied write marks the maps stale, when the index
backend is switched and when a memory graph opens.

On a store of 940,000 claims that rebuild takes 1,208 seconds (#521).
It is slow for two reasons, both in how it is written:

- it walks an owner class once for each declaration, so a node of a
  class with three declarations, whose subclass is an owner with
  three more, is read six times; reading one costs about 100
  microseconds;
- for every node and every prefix of its key it does a find and an
  update in the on-disk map: 9 million read-modify-writes for 1.88
  million distinct keys, each search about 80 microseconds, because
  every comparison deserializes a key.

## 1. Measured

SBCL 2.6.6, `linux-xen-1`, 2026-12-04, a copy of that store, throwaway
code. Each result was checked against the store's own maps: 1,876,439
entries in 24 maps, none differing.

| How the maps are built | Seconds |
|---|---|
| as now (#521) | 1,208 |
| one walk per owner, a tally in memory, each key added once | 361 + 205 |
| one walk per root owner, the same tally, each map written from sorted keys with no search | 221 + 12 + 79 = 312 |

Of 200,000 nodes of one class: the walk alone 11.6 s, with one slot
read 20.2 s (the first read deserializes the node's data), with the
tuples and the current-p predicate of both declarations 20.8 s, with
the tally 21.9 s. So the tally is nearly free and the 221 seconds are
the nodes being read. The tally held about 520 MB at its largest,
277 bytes a key.

## 2. Approaches

1. **Make the recount fast** (chosen). One implementation serves
   every case that scans, and it adds nothing to believe after a
   crash.
2. **Shrink the cases that scan.** A larger journal record would
   remove the large-transaction case. The boot case cannot go this
   way: after an operating system dies the store's pages are in no
   order (#522), so a scan is the honest answer there.
3. **Serve while it rebuilds.** The open returns and the maps are
   built behind it, with commits applied to the new maps as they
   land. Best for availability and the most intricate; worth
   returning to only if the time after 1 is still too long.

## 3. Rulings

| # | Ruling | Why |
|---|--------|-----|
| F1 | **One walk per root owner.** A root owner is an owner class of a declaration to build that is no subclass of another such owner. Each root is walked once, subclasses included, vertices with `map-vertices` and edges with `map-edges`, under no transaction and no snapshot as now. | Every node is read once whatever the number of declarations. |
| F2 | **A node feeds the declarations of its class.** For each node the declarations are `%applicable-count-index-specs` of its class, found once per class for the build. | This is the rule a commit counts by, so a rebuild and maintenance agree by construction. Today's typed scan reaches the same nodes: a declaration whose slot the class lacks counts nothing either way. |
| F3 | **The counts are tallied in memory.** For each map an `equal` hash table from the key the map stores, `(depth v1 ... vk)`, to its pair. `%count-tuple`, `%current-p` and the `ignore-errors` around one node and one map are unchanged. | A find and an update in the on-disk map per node is the larger cost today. `equal` is the map's own key test, and a standard hash-table test on every implementation. |
| F4 | **A skip-list map is written from sorted keys with no search.** The keys are sorted greatest first with `%index-value-lessp`; each node is written whole, with its forward pointers, and linked after the head. A new function in `skip-list.lisp` whose contract is: the list is fresh and unpublished, and the key sorts before every key in it. A B+ tree or a memory map is filled with `add-to-skip-list`, least key first. | The map is registered nowhere until it is complete, so no reader and no other writer can hold it: the stripe locks and the search have nothing to protect. 79 s against 205 s for these maps. |
| F5 | **Publication is as it is.** Each map is complete and marked built before the one store that puts it in the registry; the map it replaces retires to `close-graph`; the stale flag is cleared before the walk; the root file is saved after. The maps of one root are published when that root's walk and write are done. | A reader holding no lock must see the old whole map or the new one (the count design's section 2.3). |
| F6 | **The tally is bounded.** `*count-tally-limit*`, 2,000,000 keys by default, counts the keys of the root being walked. At the limit every table is flushed to its map and emptied: into an empty skip-list map by F4, into a map that already holds keys with `%count-adjust`, key by key, as a commit does. The tally is dropped after each root. | A recovery must not exhaust the heap on a store ten times this one. Past the limit the build is slower, never wrong. |
| F7 | **Every caller gets it.** `rebuild-count-indexes` builds all declarations as one batch; `install-count-indexes` builds those not yet built as one batch; `%ensure-count-index-built` is a batch of one. `%build-count-index-for-spec` is replaced by `%build-count-indexes graph specs`. | One code path to test. |
| F8 | **A kill inside a rebuild leaves what it leaves today.** Nothing on disk names a new map until the root file is saved, and C8's owed byte stands until `finish-count-recovery` clears it. | No new state to recover. |

What a count means, what is countable, and the lazy memory graph's
no-op are not touched.

## 4. What it does not do

- **Reading the nodes is then 70% of the rebuild.** Two ways to cut
  it, neither in this unit: walk the roots on separate threads; make
  an instance cheaper to create (the profile shows the slot writes of
  instance creation going through the metaobject protocol's `:around`
  method). The second helps every scan in the engine: #539.
- **`make-skip-node` writes a node one byte a call:** 42 microseconds
  a key in the write of F4. Its own change, for every skip-list
  insert.
- The spatial rebuild of a recovering open is unchanged: #521 skips
  it where no node can hold a geometry, and elsewhere it still walks
  every node.
- A flush into a map that holds keys does not merge; it adjusts.

## 5. Checks

- **Bench first.** `bench-count-rebuild` in `tests/perf`: two classes,
  each with a subclass that is an owner too, six declarations with a
  current-p. Its figure is recorded on `linux-xen-1` before the code
  changes and again after, with the measurement on the large store.
- **Tests,** in `tests/count-index-tests.lisp`:
  - the rebuilt maps equal, entry for entry, the maps commits
    maintained: an owner and a subclass owner, nulls, a current-p,
    deleted nodes, edges; on the skip list, the B+ tree and a memory
    graph;
  - the same with `*count-tally-limit*` bound to 3, so keys arrive
    after a flush;
  - a rebuild visits each live node of a root once, whatever the
    number of declarations;
  - the F4 writer: the keys read back in order, the length, each key
    found, and the same after the list is reopened by address.
- The suites that hold the rest: count index, count journal, open
  hygiene, `tests/count-journal-kill.sh`; then the main suite.
- Mutations after the commit, one per ruling.

## 6. Kevin's calls

- **Four tests probe functions that go.** Three count or stop calls of
  `%build-count-index-for-spec` (`%count-builds`,
  `an-interrupted-scan-is-still-owed`, the kill driver), and one
  watches `%count-node` during a rebuild. Their probes move to the new
  functions; no assertion changes. (The session's proposal.)
- **Which release.** The session proposes 5.2.0: built on a branch of
  `release/5.2`, with the main suite run again on SBCL, CCL and ECL at
  the new head as an addendum to the gate (#533). The other choice is
  `experiment` and the release after.
- **The limit's default,** 2,000,000 keys, about 550 MB on SBCL. (The
  session's number.)

## 7. Expected

On the store of section 1: about 310 seconds where it is 1,208, so a
recovery that scans takes about six minutes where it takes 25, and
the maps are the same entry for entry.

## 8. As built

- **Measured.** On the store of section 1 `rebuild-count-indexes`
  takes 301 seconds, and each of the 1,876,439 entries equals the one
  the store held. `bench-count-rebuild` at small scale: 5.7 to 5.8
  seconds before, 1.95 to 2.07 after (`docs/perf-baselines.md`).
- **The walk counts with the commit's own code.** While a build walks,
  `*count-tally*` is bound and `%count-adjust` adds to the tally
  instead of writing, as it adds to a plan while `*count-plan*` is
  bound. So `%count-node` is called as before, and the test that
  watches it during a rebuild is unchanged: three probes moved to
  `%begin-count-build`, not four.
- **F4's function** is `push-first-in-fresh-skip-list`.
- **Tests:** `tests/count-rebuild-tests.lisp`, 111 checks. Two were
  added to section 5's list: the stored pairs equal a commit's, and a
  skip-list rebuild adds to, updates and looks up no map.
