# VivaceGraph architecture

Drawn from experiment at 4d09242, 2026-11-28, and checked against
9f93563, 2026-12-01 (#503: the disk caption, and three vestigial
constants gone; #510: the heap is swept only at an open that recovers,
or on request; #509: the rule record's `:stated` extent policy and its
two slots, in the claim model; #509's unit 3 changes no figure, and
the lines cited in `rules/` follow it), and against the #521 branch,
2026-12-03 (#521: `count-journal.dat` on disk, the count plan in the
commit path and `count-journal` in the core's row 8; #524: the heap
is swept after the replay), and against d296c58, 2026-12-03 (#504: a
slave applies a transaction once; #528: an open rebuilds an index
whose B+ tree a kill interrupted; #527, #495, #498, #518, #519, #520
and #531 change no figure; every cited line is as of d296c58), and
against the #537 branch, 2026-12-04 (#537: a commit writes its id into
the journal file's header under the lock, before the rename, and
keeps the file's descriptor from the prepare to the end of the commit;
#538 changes no figure; every cited line is as of that branch), and
against 5.2.1 (8e4d143), 2026-12-06 (#543: a table's `config.dat`
holds the journal of the split or removal under way, in the disk
table; no figure changed; the lines cited in `linear-hash.lisp` are
as of that tag), and against the #549 branch, 2026-12-07 (#549: a slave
that loses its master connects again, in the thread figure; #547 and
#550 change no figure; the lines cited in `graph.lisp` are as of that
branch), and against the #614 branch,
2026-12-12 (#614: `start-rest` and `start-gui` bind in the caller, so
the HTTP thread is Hunchentoot's own listener, in the thread figure,
and `http-listener.lisp` joins `rest.lisp` in the layers figure; the
lines cited in `rest.lisp`, `gui/server.lisp` and `http-listener.lisp`
are as of that branch), and against bc12d06, 2026-12-15 (#604's Prolog
functor unit changes no figure; the lines cited in `prologc.lisp` are
as of that commit), and against 50ca2fe, 2026-12-15 (#637: a close
frees what a skip list's removals deferred, in the disk figure's
`indexes.dat` and its table; the lines cited in `graph.lisp` and
`count-index.lisp` are as of that commit), and against the #630
branch, 2026-12-15 (#630: the link claim in the claim model; #631, a
declaration's build under a mix-in owner, changes no figure), and
against the #632 branch, 2026-12-16 (#632: an edge may end at an
edge, and a link claim at a claim, in the claim model's link box), and
against the #646 branch, 2026-12-16 (#646: a claim's `producer-of`
edge to its rule's or production's record, in the claim model), and
against fdc0d58, 2026-12-18 (#636: a derivation is a `derived-from`
link claim between claims and a moved claim's two fields, in the claim
model; `migrations.sexp` in the disk figure and its table), and against
the #649 branch, 2026-12-23 (#649: a rule's run may make the node its
conclusion is about, in the claim model's text; no figure changes), and
against the #10042 branch, 2026-12-24 (#10029: a commit settles an older
log file first, holds time limits off while it writes, marks its log file
under the lock and signals its warnings last, in the commit figure; the
lines cited in `transactions.lisp` are older, and `docs/commit-steps.md`
names each step's function), and against the #10043 branch, 2026-12-24 (a
commit calls the application's code and works out every index entry before
the rename, and then only stores them, in the commit figure), and against
the #10011 branch, 2026-12-25 (replication on Windows; a device's writer asks
for disk room; no figure changes; the lines cited in
`transaction-streaming.lisp` and `peer-streaming.lisp` are as of that
branch), and against the #10012 branch, 2026-12-25 (REST and the GUI on
Windows, where the listener has a stream and an acceptor of its own; no
figure changes; the lines cited in `rest.lisp`, `gui/server.lisp`,
`http-listener.lisp`, `algorithms/io.lisp` and `transaction-streaming.lisp`
are as of that branch), and against
the #10077 branch, 2026-12-25 (#10077: a plain store's commit appends its
record to one commit log, where it takes effect, and waits after the lock
for the log's flush: the commit figure is redrawn for it, with the roles
that keep a file for each commit in a side note; the caller's steps, the
log's own thread and its lock in the threads figure; `tx/` in the disk
figure and its table; `commit-log` in the core's row 6. #10056 and #10063,
the manager lock that is tried before a sleep, changed no figure), and
against the #10078 branch, 2026-12-27 (#10078: a master, a slave, a hub
and a device keep the commit log, and what leaves a store is read from
it up to its flushed id: the slave session, the slave's thread and the
hub's session in the threads figure, with the flush that wakes a
session in place of the transaction a commit handed it; the edge from
the engine to the replication listener and the slave's apply in the
system figure; `tx/` in the disk figure and its table; the commit
figure's side note, which is now about what leaves and about a memory
graph), and against the #10079 branch, 2026-12-29 (#10079: a memory
graph commits to the log too, opens from its image and the records
above the image's position, and retires segments at a checkpoint: `tx/`
and the memory-graph note in the disk figure and its table, and the
commit figure's side note; the lines cited in `memory-graph.lisp` are
as of that branch), and against the #10080 branch, 2026-12-30 (#10080:
a log that feeds lets go of what its readers have had, and the log's
own thread does the retiring: that thread in the threads figure, and
`tx/` in the disk table), and against the #10118 branch, 2026-12-31
(#10118: the marker holds its boot and is written first, and a close
flushes every file of the store: `.dirty` in the disk table; no figure
changes), and against the #10119 branch, 2027-01-01 (#10119: a store
has a gate that its writers enter before any other lock and that a
checkpoint closes, and `checkpoint-graph` copies the store's files to
`checkpoints/<id>/`: the gate in the lock column and the checkpoint
among the caller's steps in the threads figure; the gate as the last
step off the lock, the fallback's note and the memory graph's note in
the commit figure; `checkpoints/` in the disk figure and its table),
and against the #10120 branch, 2027-01-01 (#10120: an open restores a
store from its checkpoint, and a store counts its changes without a
log record: `unlogged.dat` in the disk figure, `tx/unlogged`,
`checkpoints/restoring` and the four files a checkpoint no longer
holds in its table; a memory graph's checkpoint copies the files
beside its image before it writes the image, in the commit figure's
note), and against the #10121 branch, 2027-01-02 (a device's store is
restored too: the row of its two marks in the disk figure's table; no
figure changed).
Each figure names the files it rests on. The figures are SVG files drawn by
`docs/architecture/figures.py`, with every box placed by hand, using the
shared helpers in `svgfig.py` (vendored from the diagrams skill). When a
change alters what a figure shows, edit that figure's function, run
`python3 docs/architecture/figures.py`, look at the result, and update
this page's date and commit.

VivaceGraph is a graph database in Common Lisp: an object model over
memory-mapped files, ACID transactions with multi-version storage, a
Prolog engine, and optional replication, REST, GUI, temporal-claim and
rules systems, all loaded into one Lisp image. The prose manual is
`docs/vivace-graph-v3-doc.org`; this page is the set of pictures it
lacks, and it points into the manual rather than repeating it.

- [The layers](#the-layers)
- [The process and what it talks to](#the-process-and-what-it-talks-to)
- [On disk](#on-disk)
- [The claim model](#the-claim-model)
- [Inside the process](#inside-the-process)
- [A commit](#a-commit)

## The layers

`graph-db.asd` defines a dozen systems. `graph-db/core` is the engine:
seventy-eight files in one dependency chain, drawn here as eight rows in
load order, the storage primitives at the bottom. Everything above the
core is an add-on that loads only when asked for. The full `graph-db`
system is the core plus the network transport, the guarded-query
layer and the REST server; it is what the manual's examples load.

![the layers of graph-db/core in load order and the systems built on
it, with what each takes from the core](architecture/layers.svg)

Teal: a system of this repository. Each arrow says what the upper side
takes from the lower; the two-headed one is a call in each direction,
because the core calls `replicate-transaction` on every master commit
and the only method lives in the transport. Not drawn: the test
systems, the profiler, and the forward declarations by which lower core
files call upper ones (`graph.lisp:3-22`, `transactions.lisp:3-11`),
which is why the rows are a load order and not a strict dependency
order. The add-ons write into the `graph-db` package and plug into the
core through hooks: commit validators (`spacetime/membership.lisp:214`,
`spacetime/temporal.lisp:129`) and after-commit hooks
(`rules/forward.lisp:322`).

*Drawn from:* `graph-db.asd:13-174` (core), `:185-201`, `:206-221`,
`:241-256`, `:286-312`, `:321-347`, `:520-535`, `:579-588`,
`:615-642`; `geos/geos-ffi.lisp:50-95`; the manual, Part II.

## The process and what it talks to

Everything runs inside one Lisp image. The engine opens stores and runs
commits on whatever thread calls it; the four doors at the right are
the places the image listens or connects. The replication listener
binds every interface and has no default port; REST and the GUI bind
loopback unless told otherwise, and the GUI has no authentication at
all, so a non-loopback bind exposes its API.

![a graph-db image, the processes that connect to it, the files it keeps
and the subprocesses it runs](architecture/system.svg)

An arrowhead marks the side that listens; two heads, calls each way. A
dashed box is a subprocess: each REST login runs `openssl passwd` (or
`htpasswd` to manage users) with the password on standard input, and
`visualize :render` runs Graphviz. The system directory is the one place
two images meet: both append to the type and store registries under
`flock`, but the system clock's lock has a single owner. Not drawn: the
embedded mode in which `make-gui-app` mounts the cockpit under a host
application's own listener, and the shared libraries loaded in-process
(libc through CFFI, `libgeos_c` for the GEOS add-on).

*Drawn from:* `rest.lisp:3, 117-176, 190-303, 783-842`;
`gui/server.lisp:10, 319-385`; `gui/static/js/api.js:22`;
`transaction-streaming.lisp:19-23, 101-135, 416-444, 571-600, 643-749`;
`peer-streaming.lisp:18-44, 1076-1079, 2092-2222, 2231-2272`;
`algorithms/io.lisp:288-317`; `system-clock.lisp:36-43, 69-84`;
`store-registry.lisp:31-35, 117-134`; `type-registry.lisp:81-82,
311-325`; the manual, Chapters 8 (REST) and 9 (replication).

## On disk

A graph is a directory. Two files are allocator regions that everything
else points into: `heap.dat` holds node data, the archived versions a
read at an epoch walks, and the cells of every adjacency chain;
`indexes.dat` holds every ordered map. The node tables and the three
adjacency indexes are linear-hash directories whose values are small
fixed heads; the sidecars at the right hold roots and metadata, not
contents. The manual's Chapter 3 describes the engine; its directory
tree there is older than this figure (see the drift issue below).

![the files of one graph directory, what each holds and which point into
heap.dat and indexes.dat; the files outside it at the right](architecture/disk.svg)

Heavy black: a file the engine maps or appends to. A dotted box is
optional or per variant: the peer sidecars exist only for a peer role,
the memory-graph backend keeps none of the mapped files and writes a
`graph.img` instead, and shadow generations live beside the directory,
not in it. Not drawn: the legacy `spatial-index.root`, read only as a
migration signal.

| file | holds | written by |
|---|---|---|
| `heap.dat` | node data, archived heads, index-list cells | every commit; `gc-heap` at an open that recovers, after its replay, or on request (#510, #524) |
| `indexes.dat` | views, unique, secondary, count and spatial maps | commits; an index rebuilt at open after a kill (#521, #528); `close-graph` frees the nodes a skip list's removals deferred (#637); no gc sweep |
| `vertex/`, `edge/` | linear hash: id to 33- or 73-byte head; in `config.dat`, the journal of the split or removal under way (#543) | commits; an open after a kill puts a journaled bucket back |
| `ve-index-in/`, `ve-index-out/`, `vev-index/` | linear hash: adjacency heads | commits |
| `vertex-index.dat`, `edge-index.dat` | index-list heads by type id | commits; grows on demand |
| `schema.dat` | the cl-store'd schema | `def-vertex`, `def-edge`, runtime schema |
| `views.dat` | per view: code, root, backend | view creation and deletion |
| `spatial-indexes.dat` | per spatial index: owner, slot, root, precision; whether a clean close wrote it | make-graph, open, close, rebuilds |
| `unique-`, `secondary-`, `count-indexes.dat` | root addresses | whenever a root is built, rebuilt or reclaimed, and at close-graph; via `.tmp` and rename (#520); a plain graph in a peer's store removes `unique-indexes.dat` instead (#583) |
| `count-journal.dat` | the boot identity, the owed-scan byte, and the count pairs the last commit set | every commit of a graph with a count declaration; the header at open (#521) |
| `vseg-<owner>-<slot>.dat` | a vector segment per `:vector-index` slot | the first conforming write |
| `tx/` | a store on disk: `log-<number>.vgl`, the commit log's segments (the one that is appended to is longer than its records, by zeros, until a roll or a close cuts it: #10090), `log-in-doubt` while a flush of it has failed, and `log-feeds` once a master, a hub or a device has opened it; `replication-*.log` and `<id>.txn` where an older engine left them | a commit appends its record and flushes the log before it returns; a slave appends each record its master sends; an open applies the records above `transaction-id.dat`'s id, after the `.txn` files of an older engine (#10077). A master's session, a hub's pull and a device's push read the log up to its flushed id, after an older engine's replication logs (#10078). The log's thread, an open and a close delete the segments below the mark but the last; a master and a hub keep what a reader they serve has not had and a size for those away (a master: every segment unless told), a device what its hub has not acknowledged, and a store that has fed keeps all in a role that does not feed. An older engine's replication logs go first (#10080). A memory graph's open applies the records above its image's position, and its checkpoint deletes the segments the image holds, by the same rules, and an older engine's `.txn` files (#10079). Its image begins with eight octets that an engine before the log refuses (#10080) |
| `txn-log/` | `snap-<time>-<uuid>` under `in-progress/` until complete | `snapshot`; `close-graph` by default |
| `transaction-id.dat` | the highest id applied whole: the mark a store's replay goes by | commits, and a slave's applies, as the last write of each |
| `.dirty` | the open marker; refuses a second opener. Two lines: the time and the machine's boot identity, by which an open tells a killed process from a machine that went down (`store-stop-kind`, #10118) | a make and an open, before their first other write, flushed with the directory; removed by `close-graph` as the last thing it does, after every file here outside `tx/`, `txn-log/` and `checkpoints/` is flushed (`store-flush.lisp`), unless some of the store could not be saved (#10021) |
| `policy.dat` | the recovery policy; in no checkpoint, and no restore puts it back (#10120) | only with `:recovery-policy`; replaced by a rename of a flushed `.tmp` (#10119) |
| `unlogged.dat` | eight octets: how many changes without a log record the files hold (`reset-vector-segment`, `delete-view`, a dump's `replay` into an open store). A checkpoint copies it | raised past the gate after such a change (`call-with-unlogged-change`, `store-gate.lisp`, #10120); an open after a kill, and a restore, set it to `tx/unlogged`'s |
| `checkpoints/<id>/` | a whole copy of every file here but `tx/`, `txn-log/`, `checkpoints/`, `disclosed/` and `.dirty`, with a `transaction-id.dat` of its own that holds `<id>`, the mark at the copy in 16 hex digits; `<id>.tmp/` while it is made. One is kept, the newest. A memory graph's holds the files beside its image, copied before the image is written, and `<id>` is the image's position. An open under `:if-not-closed :recover` restores the store from it after a power loss (`store-restore.lisp`, #10120); `checkpoints/restoring` is the note of a restore under way, with the id, and `checkpoints/restored` that of restored files on which no open has completed yet. The copy does not hold `conflicts.dat`, `rejections.dat`, `policy.dat` or `migrations.sexp`. The log is kept above it | `checkpoint-graph`, with the store's gate closed (`checkpoint.lisp`, #10119); a memory graph's checkpoint and its close; the three changes without a log record, each of which ends with one in a store that has one; an open deletes what a cut one left, and writes and removes the restore's note |
| `migrations.sexp` | the store migration steps the store has had, each at its fingerprint, and a run under way with the copy that is its way back (#636); in no checkpoint (#10120) | `make-graph` (every declared step done); `open-graph :if-migration-pending :migrate` and `migrate-store`, via a flushed `.tmp` and rename, after a flush of the commit log; a plain open never writes it |
| peer sidecars, `applied-ops/`, `disclosed/` | Lamport counters, stamps and origins (each with a log of its changes until a clean close, #10041), conflicts, rejections; on a hub, what each device was sent (#569) | the peer roles |
| `pull-pending.dat`, `resync-needed.dat` | on a device, a pull not yet safe, and a pull lost: in memory by a kill, anywhere by a restore from a checkpoint, whose open puts both down (#10121); an open that finds the first repairs the device (#573), and the second makes the next sync a full one | a device's pull and open |
| `replacement.dat` | the store a replacement is of, and how far it got; also in `<dir>.replacement/` and `<dir>.replaced/` beside the directory, while `compact-device` replaces it | `compact-device`; an open or `make-graph` finishes or undoes a replacement a crash cut short (#570) |

Outside the directory, `*system-directory*` holds `type-registry.log`,
`store-registry.log` and its `.lock`, `edge-occupancy.dat` and
`schema-manifest.dat`; the clock directory holds `system-clock.lock`,
`system-clock.dat`, `system-journal.log` and the restore manifests.

*Drawn from:* `checkpoint.lisp` (`%checkpoint-root`,
`%copy-held-files`, `%sweep-checkpoints`) and `store-flush.lisp`
(`*unheld-names*`) at the #10119 branch; `commit-log.lisp` (its head,
`open-commit-log`,
`%retire-one`) and `transactions.lisp` (`open-store-log`,
`close-store-log`, `log-retire-floor`, `retire-log`) at the #10080
branch;
`graph.lisp:537-709, 974-1281, 1442-1584`;
`allocator.lisp:3-8, 211-224`; `linear-hash.lisp:61-64, 280-317, 658-779`;
`ve-index.lisp:8-11, 144-159`; `vev-index.lisp:12-14, 174-189`;
`type-index.lisp:59-82`; `primitive-node.lisp:3-14, 64-79`;
`edge.lisp:3-8, 75-85`; `schema.lisp:110-120`; `views.lisp:190-244`;
`index.lisp:708-728`; `count-index.lisp:642-666`;
`unique-constraint.lisp` (`save-unique-index-roots`);
`spatial-registry.lisp:117-125`;
`transactions.lisp:1202-1226, 1688-1695, 2596-2635, 2678-2787,
3342-3384, 3850-3856, 4058-4104`; `txn-log.lisp:7-86, 170-189`;
`store-migration.lisp` (`write-store-migration-record`,
`stamp-store-migration-record`) at fdc0d58;
`backup.lisp:215-247, 331-367`; `memory-graph.lisp`
(`%write-dirty-marker`, `open-store-log`, `replay-floor`,
`memory-image-file`, `write-memory-image`, `%write-memory-checkpoint`,
`%open-memory-graph-1`, the close's `:before` method) at the #10079
branch; `shadow-store.lisp:85-120, 305-307,
514`; `system-restore.lisp:606-609`; `peer-merge.lisp:155-158,
224-227, 508-511`; `peer-streaming.lisp:2326-2328`;
`peer-disclosure.lisp:3-63`;
`globals.lisp:99-117, 147-154, 312-334, 344-375, 389-422`;
`type-occupancy.lisp:30-36`; `runtime-schema.lisp:21-27`.

## The claim model

The spacetime add-on stores claims as ordinary nodes: a claim family
is a parent class with a unary and a binary subclass, declared by
`def-claim-classes`, and nothing in `spacetime/` or `rules/` writes a
file of its own. What makes the model worth a picture is how its
records point at one another: almost never by an edge, almost always by
a value that names a record, joined in code. The one exception is a
**link claim** (#630): in a family declared with `:links t`, a relation
declared by `def-claim-link` is an edge class named by the relation,
and a claim of it is the edge from its subject's node to its object's,
with the claim's slots on the edge. Since #632 an edge may end at an
edge, so a link claim's end may itself be a claim, named by namespace
`:claim` and its identity key. Since #636 a derivation is such a
link claim, `derived-from`, the edge from the derived claim to its
premise; a premise in another store stays a key record, and a firing
still names its premises by key, as the figure shows. A claim the
store's migration moved keeps the id it had (`moved-from`) and each
version's old epoch (`carried-epoch`). Since #649 a rule's run makes
the node of a thing its head spells with `thing-key`, when the store has
none, through the function the application registered for the namespace
(`rules/things.lisp`); a rule makes no other node but its claims. Since
#646 a claim whose producer names a
stored record (`rule/NAME`, `production/NAME`, or a prefix an
application declares) also has a `producer-of` edge to it. The manual's spacetime chapters and
`docs/rules.md` give the semantics.

![the spacetime claim model: a claim family's slots and keys, its
endpoints, the rules schema, the derivations that are edges between
claims and the firings that name them by key](architecture/claims.svg)

A solid arrow is an edge node the store can follow: the `subject-of`,
`object-of` and `producer-of` edges, which are an optional cache made
only when the endpoint or the producer's record is unambiguous and in
the same store, and a link claim, which
is itself the edge between its two ends. With `:links` the parent and
`<parent>-object` are mix-ins, neither vertex nor edge, so each index
and the binary identity cover a claim whichever way it is stored; a
walk along a link edge sees it only while its claim holds
(`active-edge-p`), and a node that is an end of a link claim cannot be
deleted. A dashed arrow is a
value: an endpoint is named by namespace and key and found through its
class's key-slot index; a derivation whose premise sits in another
store names it by identity key in `:claim-elsewhere`, the store in
`method`; a
derived claim names its rule through the string `rule/NAME` and
its `rule-version`, and since #646 also by a `producer-of` edge to
the stored record, derived from that string as `subject-of` is from
the subject's key (a derivation record opts out, so it names its rule
by the string alone); a firing names its production by relation and
by a `producer-of` edge. Not
drawn: the registration claims `register-node` writes (binary claims
with standing `:inferred`), the retraction and reopen steps, which are
a copy and a save that close or reopen the transaction extent, and the
versions a read at an epoch walks, which are the engine's archived
heads, not an entity of the model.

*Drawn from:* `spacetime/claim.lisp:14-48, 111-134, 160-262, 373-420,
468-585, 628-630` as they were at 9f93563, and for the link claim
`spacetime/claim.lisp` (`def-claim-classes`, the `:links` arm) and
`spacetime/claim-link.lisp` at the #630 branch, with `%link-end` and
`%thing-namespace-p` at the #632 branch, and `edge.lisp`
(`%active-endpoint-status`, `lookup-edge-end`, `node-rank`) there;
for the producer edge, `spacetime/claim.lisp` (`producer-of`,
`def-producer-namespace`), `spacetime/link.lisp` (`%link-producer`,
`%missing-endpoints`) and `rules/schema.lisp` (`def-rules-schema`) at
the #646 branch; for derivations as edges and a moved claim,
`rules/schema.lisp` (`def-rules-schema`), `rules/run.lisp`
(`%reconcile-provenance`, `premises-of`, `dependents-of`) and
`spacetime/claim.lisp` (the link class's `moved-from` and
`carried-epoch`) at fdc0d58;
`spacetime/claim-query.lisp:29-131, 162-244,
396-462, 520-581, 643-690`; `spacetime/source.lisp:16-45, 199-279`;
`spacetime/resolve.lisp:9-72`; `spacetime/link.lisp:41-143, 285-300`;
`spacetime/register.lisp:297-313, 374-398`;
`spacetime/membership.lisp:44-50, 91-110`; `rules/schema.lisp:6-60`;
`rules/compile.lisp:12-45, 278-309, 358-381`; `rules/run.lisp:102-141,
514-573, 599-718, 728-827, 2247-2492`; `rules/facts.lisp:17-33, 65-73,
1164-1187`; `rules/forward.lisp:15-50, 260-272`;
`rules/productions.lisp:7-13`; `query/compiled-cache.lisp:115-132,
187`; `docs/rules.md:1157-1184`.

## Inside the process

The engine starts very few threads. A commit, its journal write, the
apply, the reaper, view and index upkeep, spatial indexing and forward
derivation all run on the thread that called `with-transaction`. The
threads that do exist come with a role: a plain disk graph starts only
the process-wide buffer-pool thread; a master adds a listener and a
session per slave; a slave, one receiving thread; a peer hub or
device, its own; a graph with forward rules gets a timer thread the
first time a threshold is scheduled; HTTP threads exist only after
`start-rest` or `start-gui`.

![what runs on the caller's thread, the threads the engine starts and
when, and the lock domains](architecture/threads.svg)

Teal: a thread of this process. The lock column is the order the
commit path takes them, outermost first. The gate comes before every
other lock of a store: a writer of the store's files enters it, a
commit that has a record among them, and a checkpoint closes it, waits
for the writers that are past it and copies the files; a reader never
takes it, and a writer that waited passes before it closes again
(`store-gate.lisp`, #10119). The transaction-manager lock
is a recursive mutex, one per store, and the retry fallback holds it
for a whole body. On SBCL a thread tries for it before it sleeps on it,
and a sleeper that was passed too often is handed it (`tried-lock.lisp`,
#10056, #10063). Nothing may wait for the manager's lock with a view's
held: a view walk lets go of it before it calls its function, and a
rebuild of a view takes the manager's first (#568). A commit calls a
view's functions with no view's lock held (#10043). It then takes one
view group's lock at a time, and waits in its queue: meanwhile no new
reader gets in. It used to try without waiting and sleep, and readers
could keep it out (#575). The per-class
read-write locks the schema creates are taken by nothing. Not drawn:
CCL's short-lived "Timed Process" threads under every
`receive-message` poll, log4cl's watcher thread (started only by an
application's appender), and the per-implementation differences in what
is recursive (`utilities.lisp:602-612`,
`rw-lock.lisp:257-264`, `linear-hash.lisp:337-340`).

*Drawn from:* `store-gate.lisp` (`%call-with-gate`,
`close-store-gate`, `open-store-gate`) and `checkpoint.lisp`
(`%take-checkpoint`) at the #10119 branch; `commit-log.lisp` (`%flusher-loop`,
`commit-log-flush-soon`, `commit-log-retire-soon`, `%end-flusher`,
`commit-log-wait-flushed`, the struct's `lock`) and `transactions.lisp`
(`retire-log`, `call-as-log-reader`) at the #10080 branch; `transaction-streaming.lisp`
(`make-slave-session-handler`, `stream-log-records`, `await-feed`,
`follow-master`, `receive-record`, `apply-received-record`) and
`peer-streaming.lisp` (`flush-feed`, `serve-pull`, `peer-receive-push`,
`peer-push-phase`) at the #10078 branch; older:
`buffer-pool.lisp:22-24, 57-138, 324-336, 471-482`;
`transaction-streaming.lisp:224-240, 269-444, 478-512, 603-749`;
`peer-streaming.lisp:980, 1052, 1076-1079, 1476, 1592, 1850-1972,
2092-2221, 2231-2272`; `rules/thresholds.lisp:217-312`;
`rules/forward.lisp:38-52, 167-212, 247-258, 291-366`;
`rest.lisp:838-842`; `gui/server.lisp:369-385`;
`http-listener.lisp:164-199`;
`gui/api.lisp:210-282`;
`transactions.lisp:908-949, 1029-1047, 1246, 2063-2099, 2810-2815,
3277-3280, 3393, 3458-3460, 3576, 3624-3627, 3656, 3910-3974,
4054-4056, 4113-4118, 4157-4171`; `graph-class.lisp:108, 220, 306-325,
464-471, 539-546`; `graph.lisp:707, 1228-1229, 1290-1291`;
`gc.lisp:152-173`; `schema.lisp:61-69, 104-107`; `views.lisp:14,
98-120, 220, 254, 542-545, 612-631, 687-729`;
`linear-hash.lisp:252-255, 337-340, 449-469`; `type-index.lisp:13-57,
97-161`; `rw-lock.lisp:200-208, 265-272`; `utilities.lisp:602-612,
645-708`; `mailbox.lisp:13-44`; `spatial-query.lisp:464, 554`;
`spacetime/link.lisp:285-298, 336`; `query/compiled-cache.lisp:193-221`;
`globals.lisp:78-88`.

## A commit

Every write passes through one path, and the manual's Chapter 5 tells
it in prose; this is the same path with its lock boundary drawn. Off
the lock, a transaction registers, runs its body against the versions
visible at its start epoch, and serializes its writes. A commit that
has a record then enters its store's gate, where it waits while a
checkpoint copies the store's files; one that only read does not
(#10119). Under the
transaction-manager lock it is validated against every transaction
committed since it started, and planned: the application's functions
are called and every index entry is worked out, and an error there
refuses the commit (#10043). Then it is given its epoch, and its record
is appended to the store's commit log: the commit takes effect there
(#10077). It is applied, and the last write of the apply is the mark,
the highest id applied. From the append to the mark no time limit,
interrupt or end of the thread cuts it (#10029; on ECL they still can,
#10047). After the lock it waits until the log is flushed past its
record, by a flush that the commits waiting then share; a `:strict`
commit has flushed under the lock, before its apply, and a `:relaxed`
one leaves the flush to the store's thread. Then come the after-commit
hooks, which is where forward rules run, and the warnings the commit
kept.

Every store on disk commits this way, a master, a hub and a device
too (#10078). A peer's record is of a kind of its own, with the op's
identity and its field stamps after the writes. What leaves a store is
read from the log: a master's session sends the records up to the
flushed id and waits for the next flush; a hub flushes before it
answers a pull or acknowledges a push, and a device before it pushes.
The commits that take a push's ops in wait for that flush alone, not
each for its own, unless the hub is `:strict` (#10098).
A slave appends each record it is sent to its own log, applies it and
sets its mark. A memory graph commits the same way (#10079). It has
no heap for a mark to describe, so its open reads its image and
applies the records above the image's position, and its checkpoint
flushes the log, writes the image, and only then deletes the segments
the image holds.
`docs/commit-steps.md` lists the steps with their functions, what a
failure of each does, and the locks the apply takes.

![the commit path of with-transaction in order, banded by whether the
transaction-manager lock is held, with the retry loop and the side
effects](architecture/commit.svg)

The teal band is held under the lock. A conflict retries the body; at
`*maximum-transaction-attempts*` (8) the body runs once more under the
lock with no handler, so nothing can conflict and nothing else can
start. A read at an epoch is the read-only specialisation of the same
machinery: it registers a transaction one epoch above the one asked
for, pins the reaper floor, and resolves each read along the archived
heads; `docs/time-travel.md` gives the semantics and the refusals. Not
drawn: `tx-overlay`, the `:committing` count that keeps the lagging
version a concurrent committer may still need, and the Lamport,
conflict and field-stamp steps a peer adds to the journal write.

*Drawn from:* for the gate, at the #10119 branch: `transactions.lisp`
(`%call-with-commit-lock`, `%commit-has-record-p`) and
`memory-graph.lisp` (`%write-memory-checkpoint`); for a commit on the
log, at the #10077 and #10078
branches: `transactions.lisp` (`with-transaction`,
`call-with-transaction`, `%commit`, `transaction-log`, `commit-peer-op`,
`append-log-record`, `record-committed-op`, `tx-level`,
`await-durable`, `apply-transaction`, `persist-highest-transaction-id`,
`reap-old-versions`, `replay-commit-log`, `%replay-record`,
`stop-store`) and
`commit-log.lisp` (`commit-log-append`, `%undo-append`,
`commit-log-await`, `%flush-once`, `%flush-turn`,
`commit-log-flush-soon`, `open-commit-log`); `memory-graph.lisp`
(`replay-floor`, `%write-memory-checkpoint`); `docs/commit-steps.md`.
The rest, older: `transactions.lisp:19-48, 148-152, 266-285, 335-412,
440-477, 487-523, 610-620, 689-788, 890-949, 986-1047, 1096-1147,
2061-2099, 2543-2550, 2626-2635, 2933-3033, 3076-3082, 3213-3248, 3277-3280,
3432-3480, 3510-3545, 3560-3578, 3639-3685, 3704-3846, 3850-4002,
4054-4104`; `globals.lisp:78-88, 541-549`; `graph-class.lisp:506-516`;
`vertex.lisp:124-131, 238-248, 263, 278-336`; `edge.lisp:158-165,
424-426, 612-615`; `prologc.lisp:1791-1801`;
`transaction-streaming.lisp:234-240`; `docs/time-travel.md:27-63`.

Where the other docs disagreed with the code these figures were drawn
from: #503, fixed at fc37a4e.
