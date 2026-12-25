VivaceGraph
===============

VivaceGraph is an open source graph database written in pure Common Lisp.

VG takes design inspiration from CouchDB, neo4j and AllegroGraph.  It implements an ACID-compliant object graph model with user-defined indexes and map-reduce views.  As of the MVCC release it also keeps immutable, versioned nodes CouchDB-style — each update retains the prior version, with configurable retention and snapshot-isolation reads (see Chapter 12 of the manual), and a node-local as-of read of the graph at any retained epoch (`with-as-of`, `docs/time-travel.md`).  A geohash-backed spatial extension answers proximity and area queries over nodes that carry a geometry (Chapter 13).  An optional graph-algorithms add-on (`graph-db/algorithms`) brings shortest paths (Dijkstra/A*), ranking (PageRank, HITS), components, max-flow, random-graph generators, and GML/Pajek/Graphviz I/O, with the streaming algorithms also exposed as Prolog predicates (Chapter 14).  It also implements a master / slave replication scheme for redundancy and horizontal read scaling, and — for offline-first / mobile fleets — a bidirectional *peer* replication mode (hub-and-spoke) that syncs each device only the authorized subset of the graph it may see, with local authoring while disconnected (Chapter 16).  Besides the default on-disk engine, an optional *in-memory* backend (`make-memory-graph`) keeps the whole graph as live Lisp objects for lowest-latency reads when it fits in RAM, with a choice of eager or fault-on-access (lazy) open (Chapter 15).  Beyond map-reduce views, a slot may be indexed by value — ordered, unique, or as a dense embedding vector answering cosine k-nearest-neighbour search (Chapter 8).  Several graphs may be open in one image under a defined, enforced contract (Chapter 17).  Querying the graph is accomplished via a number of Lisp methods or via a Prolog-like query language.

VivaceGraph runs on SBCL (>= 1.045), ECL (>= 26.5.5), and Clozure CL (CCL, Linux x86_64). As of 3.0.0 the full test suite — seven suites, ~5,400 checks — passes with zero failures on SBCL 2.6.6 and ECL 26.5.5, on both macOS arm64 and Linux x86_64. One ECL-only test (the full-system mixed storm) can intermittently time out late in the concurrent-stress suite on many-core Linux hosts — cumulative GC/resource state slowing tests run later in the same image, not the test itself (issue #43). (Earlier ECL releases such as 21.2.1 are no longer supported — 26.5.5 is required.)

**CCL's writer starvation is fixed** ([#118](https://github.com/kraison/vivace-graph/issues/118), fixed in 4.1.0): CCL does not use this repo's `rw-lock.lisp`, and its native `ccl:make-read-write-lock` admits new readers while a writer waits, so a vector-segment writer starved against sustained scanners from 3.0.0 to 4.0.1 and the main suite did not terminate there. The shim in `utilities.lisp` now gates new readers while a writer is queued, which is `rw-lock.lisp`'s FIFO in effect. SBCL and ECL were never affected.

LispWorks support is currently **untested** for lack of access to a license; the free Personal Edition's heap limit is too small to compile VivaceGraph. The codebase still carries `#+lispworks` conditionalization, but its status is unknown until it can be exercised on a current LispWorks.

A note on CCL: it works on Linux x86_64, but **not on Apple-Silicon macOS** — the Clozure ARM64 port has been stalled for several years and macOS support for Intel (x86_64) binaries is nearly gone, so there is no usable CCL on M-series Macs. On Apple Silicon, use SBCL or ECL.

On Windows it runs with SBCL only, and that is new: [`docs/windows.md`](docs/windows.md) says what it needs and what differs.

To get started, please see [`examples/example.lisp`](examples/example.lisp) —
the end-to-end walkthrough (schema, views, ordered/unique/vector indexes,
transactions, Prolog and spatial queries). Two more walkthroughs live beside
it: [`examples/example-spacetime.lisp`](examples/example-spacetime.lisp)
(claims with temporal extents, Chapter 18's subsystem) and
[`examples/runtime-schema-example.lisp`](examples/runtime-schema-example.lisp)
(runtime-defined types; documentation, not loadable code).

### Documentation

A comprehensive developer's manual lives in [`docs/vivace-graph-v3-doc.org`](docs/vivace-graph-v3-doc.org), covering getting started, the storage engine and object model, transactions, the Prolog query language, views, the REST API, replication, backup/recovery, MVCC / versioned nodes, spatial queries, vector indexes and cosine kNN search, graph algorithms, the in-memory backend (eager vs. lazy), offline-first peer replication, and temporal extents, provenance-carrying claims and geometry registration (the optional `graph-db/spacetime` add-on), plus an API reference.

The architecture in six hand-placed figures, each citing the files it was drawn from, is [`docs/architecture.md`](docs/architecture.md): the layers, the process and its doors, the graph directory, the claim model, the threads and locks, and the commit path.

This manual was written by [Gwang-Jin Kim (@gwangjinkim)](https://github.com/gwangjinkim) — the project's first thorough documentation, and a great piece of work. Many thanks to him. It has been adopted here and is maintained alongside the code; newer chapters (such as Chapter 12 on MVCC) are maintainer additions written in his style.

### Announcement, 2026-12-11 — VivaceGraph 5.3.1 (an index declared on stored nodes)

A patch release, four fixes, and every store should have it. A
`:unique` slot, an `:index` slot or a geometry `:index` slot declared
on a type whose nodes were already stored was built only for nodes
written after it: lookups and spatial queries missed the stored nodes,
and a duplicate could commit under the new constraint (#599, #600,
#602). The next open now builds it from the stored nodes, on disk and
in memory. A one-slot `def-unique` can now be read by `unique-lookup`
(#598). No storage-format or peer-protocol change. A duplicate
accepted before upgrading stays: `regenerate-unique-indexes` names it
in the log. See [`CHANGELOG.md`](CHANGELOG.md).

### Announcement, 2026-12-10 — VivaceGraph 5.3.0 (replication that keeps what was written)

A minor release, 75 changes since 5.2.1, 57 of them fixes. Most are
writes that replication lost or let go stale, and answers that came
back wrong without an error. Every store that replicates should have
it.

- **Peer replication:**
  - a device killed during or just after a sync, and a commit made
    while a sync runs, are no longer lost;
  - a node that leaves a device's scope goes from the device;
  - merges keep the fields an edit did not touch;
  - a refused push no longer tells the device about nodes it may not
    see, and the device takes the hub's later edit of that field;
  - `compact-device` removes what a purge left in a device's files.
- **Master/slave:**
  - a slave connects again when its connection ends (#549), and now
    notices a master that vanished without closing it (#552);
  - a transaction a killed master recovers reaches its slaves;
  - a commit that cannot be logged is refused, not half-kept.
- **The store:**
  - `make-graph` over an existing store no longer overwrites it
    (#587);
  - views, indexes and counts order keys of mixed types, or equal in
    value, consistently (#571, #576, #577);
  - an index read through a subclass returns only that subclass's
    nodes (#585).
- **Queries:** `(= ?x ?x)` no longer compiles to a failure (#482).

**Upgrading:** no storage-format or peer-protocol change; both are as
in 5.2.1. Three things to do once:
- Rebuild any view or index that may hold keys of mixed types, or a
  map-reduce view with a NIL or T key: `regenerate-all-views`,
  `regenerate-secondary-indexes`, `regenerate-unique-indexes` and
  `rebuild-count-indexes`.
- Upgrade a hub before its devices, then run
  `(peer-sync graph :purge-unshipped t)` once on each device.
- On a device store copied with `migrate-graph` before this release,
  run `regenerate-unique-indexes` after its first open as a peer.

See [`CHANGELOG.md`](CHANGELOG.md).

### Announcement, 2026-12-06 — VivaceGraph 5.2.1 (a kill during a split lost committed nodes)

A patch release with one fix, and every store should have it. A
process killed while a linear hash was splitting a bucket, or
removing an entry from one, lost entries that had been committed
long before: nodes gone from the vertex table, with their
transaction files already deleted, so no replay brought them back,
and a scan could not see that they were missing (#543). It needed a
kill to land inside a split, and the split has worked this way since
the first import, in 2014. A split and a removal now journal the
bytes they change, and the next open puts them back. Inserts and reads cost what they did. No on-disk
format or peer-protocol change: a 5.2.0 store opens as it is, and
5.2.0 opens a store 5.2.1 has written. The release stops further
loss; it does not restore what an earlier kill lost. See
[`CHANGELOG.md`](CHANGELOG.md).

### Announcement, 2026-12-04 — VivaceGraph 5.2.0 (stability and recovery)

A minor release, 44 changes since 5.1.0, most of them about what
happens when a process is killed. `open-graph` takes `:if-not-closed
:recover`, so a program can come back by itself after a crash (#518).
The recovery it then runs is sound and quick: a replayed transaction
reaches every index (#520), a replayed delete no longer hangs the open
(#524), a skip-list splice or a B+ tree write the kill interrupted is
finished or rebuilt (#527, #528), and the counts of a replayed
transaction are set again from a count journal instead of a scan of
the store, 54 seconds where it took 25 minutes on a store of 940,000
claims (#521). Where a scan is still needed it takes about five
minutes there (#538). A transaction file now carries its id from the
moment it commits, so recovery checks every file it replays against
its name, and a commit is about a fifth faster than in 5.1.0 (#537).
A clean open no longer walks the heap (#510). New: rule text as Lisp
forms (#531), stopping a running query from another thread (#519),
rules that state the validity of what they conclude and run over
history (#509), `claim-valid-now/1`, the `claim-validity` index
(#499), `point-distance/3` and `point-within/3` (#506). Fixed: a slave
applied each transaction twice (#504); two query compiles that grew
exponentially (#505, #507); on ECL a deep recursion or a guarded
query could take the image down (#495, #498). No on-disk format or
peer-protocol change: a 5.1 store opens as it is, and its first open
builds the `claim-validity` index once, by a scan, if it holds claims.
cl-temporal-extent 0.5.0 or later is required. See
[`CHANGELOG.md`](CHANGELOG.md).

### Announcement, 2026-11-18 — VivaceGraph 5.1.0 (security fix, features and fixes)

A minor release, 13 changes since 5.0.0, carrying one fix every operator
of the REST API should take: a login spliced the request's password
into a shell command before comparing it, so anyone who knew one
username could run commands as the server (#461, reported and fixed by
bhwdev in PR #492); openssl and htpasswd now run from argument lists
with the password on stdin, hashes compare in constant time and are no
longer logged. `add-rest-user` needs htpasswd from httpd 2.4. New:
snapshot retention, `snapshot :keep` and `*snapshot-keep*` (#441);
`claims-by-relation` (#448); `reopen-claim` (#396). Fixed: a memory
graph re-grids a spatial index whose declared precision changed (#66);
`map-index-prefixes` checks its arguments on an empty index (#359);
typed time-travel refusals (#356); count maps installed at `make-graph`
(#363). The core no longer depends on cl-fad, trivial-shell (#461) or
cl-json (#462). No on-disk or peer-protocol change; a 5.0 store opens as
it is. On ECL an intermittent fault on the buffer-pool thread (#498),
present in 5.0.0 as well, can kill an image mid-suite; SBCL and CCL are
unaffected. See [`CHANGELOG.md`](CHANGELOG.md).

### Announcement, 2026-11-17 — VivaceGraph 5.0.0 (breaking)

A major release: 43 changes since 4.1.0. The spatial contract changes
(#60): a node is indexed under every declared geometry slot, a spatial
query names the slot it tests, and a geometry slot is one declared as
such; the spatial sidecar goes to format 6 and the memory image to v9,
re-derived once at the first open of a 4.x store, which is otherwise
read as it is. `*spatial-unnamed-slot-policy*` `:first-declared` keeps
an unnamed query working while a consumer ports (#449 removes it in
6.0). No peer-protocol bump. With it ships the Prolog Engine board:
first-argument clause indexing (#121), tabled predicates (#122),
`aggregate-all/3`, `reachable/3` and `k-hop/4` (#123), `explain-goals`,
`trace-prolog` and the four-port hook (#124), the compiled query cache
(#376) and the touched-at index, so a change-feed cursor costs what
changed (#392); rules gain forward evaluation at commit (#456) and
`retire-rule` (#477). SBCL and CCL run the whole matrix green; on ECL
two deep-recursion tests hang the image (#495), the rest is green.
Requires cl-temporal-extent >= 0.3.0. See [`CHANGELOG.md`](CHANGELOG.md).

### Announcement, 2026-10-31 — VivaceGraph 4.1.0 (features and fixes)

A minor release: 98 changes since 4.0.1, with no on-disk format change
and no peer-protocol bump, so 4.0.x stores open as they are. Two new
subsystems: `graph-db/rules` reads claims as Prolog facts and runs rules
as versioned producers, recursive ones included; `graph-db/query` is a
web-free guarded query runner with paging. Spacetime claims gain edges
and endpoint linking, runtime twins of the schema macros
(`register-source`, `ensure-index`, `ensure-unique`) and a counting
index (`def-count-index`); node-local time travel (`with-as-of`) lands;
`vector-search` takes a `:filter`. A transaction now sees its own writes
through every index-backed read, and a snapshot read never answers a
node from a later commit. ECL and CCL run the whole suite green
(fixnum-width id folds, CCL writer starvation #118, sparse shadow copies
#434). Requires cl-temporal-extent >= 0.3.0. See
[`CHANGELOG.md`](CHANGELOG.md).

### Announcement, 2026-09-02 — VivaceGraph 4.0.1 (bug fix)

Four concurrency fixes, one family: concurrent node creation could mint
**duplicate node ids** (`random` on a shared `random-state` is not
thread-safe; a colliding node silently swallowed its twin — the CI
"lost concurrent insert"), plus a type-index first-touch cache race, a
transaction-registry locking hole, and skip-list pointer-snapshot
hardening. Upgrade recommended for any concurrent-writer workload. See
[`CHANGELOG.md`](CHANGELOG.md).

### Announcement, 2026-09-02 — VivaceGraph 4.0.0 (breaking)

A major release. The on-disk storage format is bumped (node head v3):
type-ids widen from 16 to 32 bits and are now assigned **system-wide**
from a registry that lives in a mandatory *system directory*; the peer
wire protocol goes to generation 2 (a v1 device is refused at
handshake); and a `make-<type>` constructor's `:graph` default changed.
Existing v1/v2 graphs are carried forward by `migrate-graph` in one
pass. The temporal algebra now lives in its own library,
[`cl-temporal-extent`](https://github.com/kraison/cl-temporal-extent)
(>= 0.2.0), a new dependency.

**What's new, briefly:**

- **Namespaces & runtime schema** (the #110 epic). `ensure-namespace`
  creates a namespace with no files and no store; a node type can be
  defined at runtime, from data (`create-vertex-type` /
  `create-edge-type`), and survive a restart as a live class: a
  system-level schema manifest records every namespace and type, and
  `materialize-schema` rebuilds runtime-defined classes *before*
  dependent methods compile — the load-order answer that blocked this
  for years. `describe-schema` dumps the whole schema as text;
  `export-schema-source` turns a runtime type back into ordinary
  source for good. A store adopts a foreign class at first write, and
  new ids are UUIDv8, tagged with a 12-bit store field.
- **Store lifecycle.** Detach a store, bulk-load a shadow copy, and swap
  it in — in-process, with whole-system restore across the swap; an
  image-level system clock, epoch leases and a lifecycle journal
  underneath; cross-store read snapshots pin every participating store.
- **The spacetime layer.** Claims (unary and binary) with validity
  extents, retraction, canonical relations and producers, registration
  binding record geometry to registry regions, and *temporal claim
  families* — a state series (A → B → A) as several live claims whose
  extents must be pairwise disjoint, enforced at commit.
- **Ontology constraints.** Domain/range and cardinality on edges,
  disjointness over vertex types, write-once and named value
  constraints on slots, named schema declarations with retraction.
- **A web cockpit** (`graph-db/gui`): roster, stats, a neighborhood
  explorer, a schema-driven query workbench, and opt-in free-text
  Prolog; the structured query DSL is a shared core between REST and
  GUI.
- **`graph-db/algorithms`**: the graph-utils algorithm suite, ported.
- The general ordered index is now reachable from Prolog (3.0.0's #102),
  multi-slot indexes and constraints, and a long list of performance
  and correctness fixes — including the skip-list concurrency deadlock,
  the `BYTES`/`DATA` cache coherence hole, and a four-implementation
  portability batch from the release validation matrix.

Validated for release on SBCL and ECL (macOS arm64 + Linux) and CCL
(Linux) across all eight test suites (#299). Known and documented:
the peer type-table wire field stays 16-bit by contract (#199) —
type-ids above 65535 cannot cross the peer wire. CCL's main-suite
hang (#118) is fixed since 4.0.1 (see above).

See [`CHANGELOG.md`](CHANGELOG.md) for the full record and the
developer's manual for chapters on each subsystem.

### Announcement, 2026-08-09 — VivaceGraph 3.0.0 (breaking)

A major release. It adds vector similarity search, general ordered indexes, and a defined multi-graph contract; it reworks the spatial extension from a single graph-wide index into a registry of per-class indexes; and it is breaking on both the public API and the on-disk format. Existing graphs still open in place — what migrates does so automatically at first open — but stale call sites and old Prolog arities do not survive.

**What's new:**

- **Vector indexes and cosine kNN search.** A slot declared `:vector-index t` gets a dedicated mmap *vector segment*, maintained by the transaction apply path itself — no parallel write path and no cache to keep in sync. `vector-search` returns the top-k nodes of a class (and its subclasses) by cosine similarity. Segments grow past their initial address-space reservation by re-reserving and relocating under the segment's own write lock, so the reservation is no longer a ceiling. (Manual Chapter 8.)
- **General ordered indexes — index a slot by its value (`:index` / `def-index`).** The non-unique counterpart to `:unique`, on the same machinery: `(slot :index t)`, or `(def-index user email :social-app :canonicalize string-downcase)` away from the class, declarative and idempotent like `def-view`. Query with `index-lookup` (equality), `index-range` and `map-index` (ordered ranges). Durable — the root is persisted in a sidecar and reopened by address, not rebuilt by scanning every node at open. (Chapter 8.)
- **Multi-graph support is now a defined, enforced contract (#53).** Running several graphs in one image mostly worked before; it now has stated semantics and tests. A read-write transaction belongs to exactly one graph — touching a node whose home graph differs signals the new `cross-graph-transaction-error`, where a cross-graph read previously returned `NIL` for a node that exists. Nodes carry their home graph, so a node's heap resolves through *its own* graph rather than the ambient `*graph*` (it previously dereferenced its offset in the wrong memory-mapped file). Read-only snapshots are per graph and compose. Node class names must now be unique across all graph schemas. (Chapter 17, "Multiple Graphs in One Image".)
- **Per-`(owner-class . slot)` spatial indexes**, replacing the single graph-wide one, with per-index geohash precision declared by a `:spatial-precision` slot option, a bounded insert-side cell cover, and a self-healing query clamp.
- **`:ephemeral` slot option now works (#90)** — it had no effect at all previously; such slots were categorized persistent and stored like any other.
- **`:spatial-index-backend`** picks the ordered-map backend for spatial indexes independently of the rest of the graph — measurements favour the skip list for spatial workloads even where the B+ tree wins elsewhere (#91).

**What breaks (API):**

- **Every spatial query now takes a required scope as its first argument** — a node-class name, a list of names, or `:all`. `(find-nodes-within area)` becomes `(find-nodes-within 'my-class area)`; likewise `find-nodes-intersecting`, `find-nodes-near`, and `find-nearest-k`. The scope both selects which per-class indexes are scanned and type-filters the results. Stale call sites are a compile-time warning on SBCL and ECL.
- **The single graph-wide spatial-index accessor and the old singular whole-graph rebuild function are gone.** There is no longer one index to name or rebuild: use `spatial-indexes` / `spatial-index-for`, and `rebuild-spatial-indexes` (all) / `regenerate-spatial-index` (one).
- **The old unscoped Prolog arities are gone** — `find-within`/`find-intersects` at arity 2 and `find-near`/`find-nearest` at arity 4 — replaced by the scoped `find-within/3`, `find-intersects/3`, `find-near/5`, `find-nearest/5` (the scope rides in second position). A stale query fails at goal entry with an unknown-functor error.
- **`*TRANSACTION*` is `NIL` inside a read-only snapshot** (`with-read-snapshot`, and `select`/`do-query` with `:snapshot t`). Snapshots populate the new `*read-snapshots*` instead; call `read-transaction` to ask which transaction a read of a given graph actually resolves through. Code that tested `*transaction*` to detect "am I inside a query" sees `NIL` there.
- **Node class names are now globally unique across graph schemas**; a collision signals `duplicate-node-class-error` where the second definition previously replaced the first class's slots in silence.

**Performance.** A scoped spatial query now costs its results rather than the whole index's population (#104 — every index entry carries its node's type tag and the scope is applied *inside* the range scan, so a candidate outside the scope is never consed or materialized; previously a 206-result query on a shared 296,932-point index cost the same 120 ms as a 29,739-result one); a view's map/reduce source is compiled once instead of once per node (#89 — ~3.6x faster writes, ~85% less allocation); point-in-polygon stops boxing every coordinate (#86 — one workload from 300.6 MB to 33.1 MB); slot categorization is cached per class (#87); the B+ tree stops re-reading the leaf page its descent just read (#97).

**What migrates automatically:** the spatial sidecar goes to `spatial-indexes.dat`, format v5, and the memory-graph image to v7 (native) / v5 (cl-store). An existing graph **re-derives its spatial indexes from the live node geometries at first open** — index only, node data untouched, nothing re-fetched — so you open in place with no separate migration step. The snapshot text format also changed one-way compatibly: this version reads older snapshots, but older versions cannot read snapshots written by this one.

**Downgrade after migration is unsupported:** an older build reopens the stale `spatial-index.root` as a silently empty or out-of-date index. Snapshot first if you need a fallback.

**Known limitations ship documented rather than hidden** — see the "Known limitations" section of the changelog for the six carried into 3.0.0, most notably that the general ordered index is not yet reachable from Prolog (#102) and that a scan-then-write transaction serializes the graph (#92, deferred to 3.1).

See Chapters 8, 13 and 17 of the developer's manual and [`CHANGELOG.md`](CHANGELOG.md) for the full story.

### Announcement, 2026-07-06 — VivaceGraph 2.1.1 (bug fix)

A bug-fix release. Fixes an **ECL-only** bug where `edge-exists-p` (and a generated `make-<type>`'s type resolution) could fail when operating on a graph other than the current `*graph*`: a ve/vev index read deserialized its index-list against the wrong heap. No API or on-disk format change; upgrade in place. See [`CHANGELOG.md`](CHANGELOG.md).

### Announcement, 2026-07-05 — Repository renamed to `vivace-graph`

This repository was renamed from **`vivace-graph-v3`** to **`vivace-graph`**. The "v3" marked the third ground-up redesign over 20+ years of work; that history has served its purpose, and the plain name is clearer going forward.

**Nothing you depend on changes.** GitHub permanently redirects the old URLs — web, `git clone` / `fetch` / `push` over both HTTPS and SSH, and the API — so existing clones keep working untouched. The ASDF system is still `graph-db`, so `(ql:quickload :graph-db)` and `:depends-on (:graph-db)` are unaffected. To tidy an existing checkout, you can repoint the remote:

```
git remote set-url origin git@github.com:kraison/vivace-graph.git
```

### Announcement, 2026-07-05 — VivaceGraph 2.1.0

A large, **backward-compatible** feature release. Highlights:

- **Pluggable ordered-index backend.** Views, `:unique` constraints and the spatial index can now run on a page-oriented **B+ tree** instead of the skip list — selected per graph with `:index-backend :bplus-tree` on `make-graph` / `open-graph` (default stays `:skip-list`). On disk the B+ tree wins on every operation once warm. Each index remembers its own backend, and an existing graph is migrated in place with `regenerate-all-views` / `regenerate-unique-indexes` / `regenerate-spatial-indexes`. (Manual Chapter 3.)
- **`:unique` slot constraints (issue #6).** Declare `(slot … :unique t | equal | equalp | <canonicalizer>)`; enforced atomically at the commit boundary, NULL-exempt, backed by a durable per-graph index. (Chapter 8.)
- **Offline-first peer replication (Chapter 16).** A bidirectional hub-and-spoke *peer* mode for mobile/edge fleets: each device syncs only the authorized subset it may see, authors locally while disconnected, and reconciles on reconnect.
- **In-memory backend — `make-memory-graph` (issue #50, Chapter 15).** The whole graph as live Lisp objects for lowest-latency reads, with the same API; eager or lazy open.
- **Modernized Prolog engine + safe web query surface (issues #44/#45).** First-class control flow (`\+`, `->`/`;`, `once`, `forall`, `call/N`), `findall`/`bagof`/`setof`, ISO `catch`/`throw`, per-query resource bounds and effect policies, and read-only JSON/`def-query` HTTP endpoints.
- **Correctness.** A codebase-wide sweep fixed a class of "wrong-graph" bugs (operations resolving against the dynamic `*graph*` instead of the graph in hand).

**No migration required** — existing on-disk v2 graphs open unchanged. See [`CHANGELOG.md`](CHANGELOG.md) for the full list.

### Announcement, 2026-06-06 — MVCC and storage format v2 (breaking)

The MVCC release adds immutable, versioned nodes (issue #19): each update now retains the previous version of a node in a heap-backed chain, reclaimed by a lazy, epoch-gated reaper according to a configurable `:keep-revisions` policy. This brings configurable history, snapshot-isolation reads for transactional lookups, and — as a bonus — finally dissolves the long-standing node-data read-after-free race at its source.

**This bumps the on-disk storage format to v2 (the node head grew from 15 to 31 bytes).** A v2 build will refuse to open a pre-MVCC (v1) graph and direct you to migrate. To migrate an existing graph, use the new `migrate-graph` function (a logical snapshot + replay that leaves the original untouched):

```lisp
;; load your schema (def-vertex / def-edge) first, then:
(migrate-graph :my-app "/path/to/old-v1-graph/" "/path/to/new-v2-graph/" :package :my-app)
```

See Chapter 12 of the developer's manual for the full story (versioning, retention, snapshot reads, and migration).

### Announcement, 2024-10-15

The author is still volunteering in Ukraine, and is looking for help maintaining this codebase while he is away (and after he returns).  Please let kevin@chatsubolabs.com know if you are interested in helping out — there is now a comprehensive developer's manual (see above) and a growing automated test suite, but plenty of open issues remain.

### Announcement, 2016-12-12

Folks, I recently checked in a few breaking changes to the VG3 repo that
you should be aware of.  In particular, the hashing scheme used for
vertices and edges was not distributing keys very well and graphs would
slow down terribly as they grew very large (1,000,000+ nodes).  I have
updated the UUID generation code as well as the hash functions for
vertices, edges, ve indices and vev indices.  My performance tests show
an improvement in loading a 10,000,000 node snapshot from 2.5 days to
about 2 hours.  Hash key distribution is largely responsible for this
change, but so is an optimization made to the hashing function.  As of
commit 58f87d60e767d868cf30b8e6f1ec0bfc9d6d0b1e , existing graphs will
not work.  I suggest that you take a snapshot of your graph(s) and
reload them using the REPLAY function.  Please let me know if you have
any questions or concerns.

License
-------

MIT, with an X11-style clause: the copyright holder's name may not be
used to promote the software without written permission.  Copyright (c)
2026 Kevin Thomas Raison.  The full text is in `LICENSE`.
