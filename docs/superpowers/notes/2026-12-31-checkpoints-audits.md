# Checkpoints: the audits before the plan (2026-12-31)

GH #10082. Three reviewers read the code at 8b4e72f1 (`experiment` at
a59b7a54 plus the design) for unit 0 of the design
(`../specs/2026-12-31-checkpoints-design.md`, section 15). Their
reports are kept whole below: the plans of units 2 to 5 work from
these tables. Nothing was run; each row rests on the lines it cites,
and the reports say where they do not. What the audits change in the
design is in the design's section 16. The callers' audit (choice 3) is
a comment on #10082.

- Part 1: what writes a running store's files (for the gate, and for
  section 8's kinds).
- Part 2: what the open, the close and the whole-directory operations
  write, the flush primitives, and the system directory.
- Part 3: a device's replay after its files lose what it pulled
  (choice 2).

## Part 1: writers of a running store's files

### Audit: every writer of a running store's files (checkpoints design #10082, sections 5 and 8)

Root: the checkout's root (all `file:line` below are relative to it, at 8b4e72f1). Read-only: nothing edited, nothing run. Every row rests on lines I read, except where marked "not traced".

**ML** = the transaction manager's lock (`with-transaction-manager-lock`, transactions.lisp:3540). The same lock under other names: `with-commit-lock` (transactions.lisp:4158), `with-commits-held-off` (graph-class.lisp:353-366), `with-pull-lock` (peer-streaming.lisp:1271), `with-view-group-rebuild` (views.lisp:395).

#### Findings that change the design's sorting

1. **A commit writes store files before its log append.** A gate placed "before its append" (section 5) must sit before `plan-writes` (transactions.lisp:4265), not at 4294. Rows A1-A3.
2. **Four peer files have no log record and no redo at open:** `lamport.dat`, `conflicts.dat`, `rejections.dat`, `disclosed/<origin>.dat`. The last fails open: a hub restored to a checkpoint forgets what it shipped since, and never purges it. Rows A3, A9, C1.
3. **`schema.dat` is not always redone by the open.** A type adopted lazily from another store's declaration (#167) is not re-instantiated by `update-schema`, and a replayed node of that type then fails to decode. Row E2.
4. **Two read paths write mapped store files, and a hub's serving of a pull writes `disclosed/`.** List 3.
5. **`replay` / `recreate-graph` on an open graph applies with no lock at all and no log record.** Row K1.
6. **The rename rule of section 5 is not enough for the root sidecars.** `views.dat` and `unique-`/`secondary-`/`count-`/`spatial-indexes.dat` hold addresses into `indexes.dat`. One renamed in during the copy can name a root that the copied `indexes.dat` lacks. They need the gate too.
7. **The tripwire cannot sit on `set-byte`/`set-word`/`set-bytes` alone.** These mapped writes bypass them:
   - `serialize-uint64` on a mapped file, through inline `%set-byte` (mmap.lisp:513-518);
   - `%bpt-write-page`, a memcpy (bplus-tree.lisp:214-220);
   - `%journal-copy`, a memcpy (linear-hash.lisp:663-670);
   - growth: `extend-mapped-file` (mmap.lisp:266-284) and `mmap-file`'s create (mmap.lisp:163).

#### Choke points

| Choke point | Who comes through it | Lock held |
|---|---|---|
| `apply-transaction` (transactions.lisp:2131-2186) | commit (`%commit`, 4315); slave (`apply-received-record` → `apply-replicated-transaction`, transaction-streaming.lisp:701/693); hub's apply of a pushed op (`rehome-authored-op` → `with-transaction` → `%commit`, peer-streaming.lisp:1570); log replay at open (`%replay-record`, 4730); `.txn` replay at open (`%recover-transaction-file`, 4825); `recreate-graph` (transaction-restore.lisp:177) | ML for commit (4219) and slave (transaction-streaming.lisp:726). None for the two replays and `recreate-graph`: `call-with-transaction-lock` on a `recovery-transaction` is a no-op (4792-4794), and `restore-transaction` inherits it (4898) |
| `with-pull-lock` (peer-streaming.lisp:1271-1281) → `apply-pulled-writes` (1283) + `apply-pulled-writes-to-indexes` (1328); → `apply-peer-purge` (1748) | a device's pull, on its `-peer-writer` thread | ML |
| `apply-tx-write` (transactions.lisp:1161, 1190), under `apply-tx-writes` (1314) | every heap and node-table write of both rows above | the caller's |
| `persist-highest-transaction-id` (1248) → `%write-highest-transaction-id` (1227) | the mark, last write of every apply (2178) | `watermark-lock` (1266), plus the caller's |

Growth of mapped files happens inside those paths and in the index builds, with one exception (row I1):
- `grow-memory` (allocator.lisp:94) from `allocate-from-memory` (304-308): `heap.dat`, `indexes.dat`;
- `split-lhash` (linear-hash.lisp:814-827): `table.dat`; `acquire-overflow-bucket` (490-498): `overflow.dat`; `%journal-begin` (701-716): `config.dat`;
- `%seg-grow` (segment.lisp:497-545): vector segments;
- `%ti-ensure-capacity` (type-index.lisp:84-108): the type index files. This one is reached from reads too.

#### The table

Columns: function | files | how | when and who | exclusion | log record | redone at open.

##### A. The commit path

| # | Function (file:line) | Files | How | When, who | Exclusion | Log record | Redone at open |
|---|---|---|---|---|---|---|---|
| A1 | `plan-writes` (write-plan.lisp:38; called transactions.lisp:4265) → `%slot-index-for-write` (index.lisp:647-655), `%unique-index-for-write` (unique-constraint.lisp:305-310), `%spatial-index-for` (spatial-registry.lisp:136-159) | `indexes.dat` (a new map's head: index.lisp:643, unique-constraint.lisp:291, spatial-registry.lisp:153); `secondary-indexes.dat`, `unique-indexes.dat` | mapped in place; sidecars by `.tmp` + rename (`%atomic-cl-store`, graph.lisp:46-55) | first write of a type whose declared index has no map; **before the append** (4294); the commit may still be refused after it | ML | no | yes: `install-secondary-indexes`, `install-unique-slot-constraints`, `install-unique-tuple-constraints` (graph.lisp:1270-1274); spatial by `rebuild-spatial-indexes` at a recovering open (graph.lisp:1352-1356) |
| A1b | `save-unique-index-roots` (unique-constraint.lisp:1169-1180), from A1 and every other caller | `unique-indexes.dat` | **deleted**, for a plain graph opened on a peer's store (1177-1179) | as A1, G4-G6 | the caller's | no | yes: the next peer open rebuilds (#583, 1182-1187) |
| A2 | `ensure-vector-segment-capacity` (transactions.lisp:1835-1995; called 4276) → `%seg-ensure-reservation` (segment.lisp:404), `%seg-grow` (497) | `vseg-<owner>-<slot>.dat` | file extended, header capacity rewritten, mapped in place | a commit that adds vectors past capacity; **before the append** | ML + the segment's write lock (1960) | no | yes: a segment not closed cleanly is rebuilt (graph.lisp:291-310) |
| A3 | `commit-peer-op` (transactions.lisp:4415-4425; called 4292-4293) → `peer-next-lamport` (2862-2869); → `record-peer-conflicts` (peer-merge.lisp:599-612) | `lamport.dat`; `conflicts.dat` | 8 octets overwritten in place (2737-2740); `.tmp` + rename (`replace-peer-file`, peer-merge.lisp:252-262) | every commit of a hub or device (own, re-homed, device local write); **before the append** | ML + `lamport-lock` / `peer-conflicts-lock` | lamport: its value is in the record's tail, but **no replay puts it back**: `%replay-record` (4703-4730) never calls `peer-observe-lamport`, and the open reads the file alone (graph.lisp:1234). Conflicts: **no**, the tail is identity + stamps only (4432-4433) | lamport: no. Conflicts: no (a replayed re-homed op does not merge again) |
| A4 | `with-id-file` → `call-with-id-file` (transactions.lisp:1290-1307; wraps the append at 4284) | `transaction-id.dat` | made with the cached id if missing (1298-1304) | each commit, slave apply, pull, replay | ML | n/a | n/a |
| A5 | `record-committed-op` (transactions.lisp:3008-3013; called 4303, after the append) → `apply-stamp-changes` (peer-merge.lisp:218-237) → `log-peer-changes` (148-163); → `record-applied-op` (graph.lisp:1892-1906) | `field-stamps.log`; or `field-stamps.dat` whole with the `.log` deleted; `applied-ops/` | append on a kept descriptor (`append-to-peer-log`, 108-123); `.tmp` + rename and delete when the log passes 16 MiB or a write failed (`persist-field-stamps` 277-293, `forget-peer-log` 165-170); linear hash mapped in place | peer commit | ML + `field-stamps-lock` | yes (replayed 4726-4729) | yes |
| A6 | `apply-transaction` (transactions.lisp:2131-2186), disk graph. Its writes: | | | commit, slave, replay, `recreate-graph` | ML (commit, slave); none (replay, `recreate-graph`) | yes for commit, slave, replay; **no for `recreate-graph`** | |
| A6a | `prepare-count-pass` (count-journal.lisp:268-294) → `%cj-write-record` (190-203) | `count-journal.dat` | mapped in place; the file is made at first use (`%open-count-journal`, 81-97) | a disk, non-peer graph with a count declaration (47-52) | as A6 | yes | yes: journal trusted only for the same boot, else a scan (366-386) |
| A6b | `apply-tx-writes` (1314) → `apply-tx-write` (1161, 1190) | `heap.dat` (`allocate` 712/753, `set-bytes` 728, archived head 745-757); `vertex/`, `edge/` (`lhash-insert`/`-update` 1183-1207; flags by `finalize-node`, primitive-node.lisp:203-206); `vertex-index.dat`, `edge-index.dat` (`type-index-push`, type-index.lisp:143-156; cells in `heap.dat`, index-list.lisp:108-165); `ve-index-in/`, `ve-index-out/`, `vev-index/` (edge.lisp:183-232) | mapped in place, with growth | as A6 | + bucket, stripe and bin locks | yes | yes |
| A6c | `store-view-plans` (view-plan.lisp:301-315) / `apply-tx-writes-to-views` (1322) | `indexes.dat` | mapped in place | as A6 | + the view group's write lock (view-plan.lisp:309) | yes | yes |
| A6d | `%store-spatial-entry`, `%drop-spatial-entry` (1631, 1667); `%spatial-index-for` creates here on the unplanned paths (slave, replay, pull) | `indexes.dat`; no sidecar (spatial-registry.lisp:140-150) | mapped in place | as A6 | as A6 | yes | yes: rebuilt when the sidecar is not settled (graph.lisp:1352) |
| A6e | `apply-tx-writes-to-vector-segments` (2033) → `%ensure-segment` (1757-1786), `segment-put` (segment.lisp:581), `segment-remove` (1039) | `vseg-*.dat` | file **created** at the first conforming write (`create-vector-segment`, segment.lisp:82); an unregistered file is adopted, which writes its dirty flag and msyncs (segment.lisp:156-168); else mapped in place; can still grow here (docstring 1919-1928) | as A6 | + segment write lock | yes | yes (rebuilt if dirty) |
| A6f | `store-planned-steps` / `apply-tx-writes-to-unique-indexes` (unique-constraint.lisp:794), `apply-tx-writes-to-secondary-indexes` (index.lisp:699); planned `set-node-origin` (unique-constraint.lisp:733-744 → peer-merge.lisp:339-348) | `indexes.dat`; `node-origins.log` (or `node-origins.dat` whole, as A5) | mapped in place; append | as A6; origins only on a peer with an `:origin`-scoped unique | + `node-origins-lock` | yes (replay binds `*peer-rehome-op*`, 4717) | yes |
| A6g | `finish-count-pass` (count-journal.lisp:301-329) | `indexes.dat` (count maps) | mapped in place | as A6 | as A6 | yes | yes |
| A6h | `persist-highest-transaction-id` (1248-1273) | `transaction-id.dat` | pwrite at 0 on the descriptor `with-id-file` holds (1238); else stream `:overwrite` (1239-1244) | last write of each apply (2178) | `watermark-lock` | it is the mark | n/a |
| A6i | `reap-old-versions` (1089-1108) → `reap-node-chain` (1046), `%free-version-chain` (1025), `%sever-prev-pointer` (1011) | `heap.dat` (frees; prev-pointer zeroed), `vertex/`, `edge/` | mapped in place | after the mark, in the apply (2182); also a pull (peer-streaming.lisp:1298). There is no reaper thread | as A6 | implied | yes, lazily: the next change of the node, or `gc-heap` |
| A7 | Memory graph's apply: `apply-tx-write` (memory-graph.lisp:1499, 1527) writes no file | still `transaction-id.dat` (2178), `vseg-*.dat` (2170), the peer sidecars (A3, A5) | as those rows | commit | ML | yes | yes; replay goes by the image's position (memory-graph.lisp:408) |
| A8 | `apply-received-record` (transaction-streaming.lisp:701-751) | `tx/` append, then all of A6 | | the slave thread, per record | ML (726) + `with-id-file` (733) | yes, in its own log | yes |
| A9 | Hub's apply of a pushed op, outside its commit: `rehome-authored-op` → `peer-observe-lamport` (peer-streaming.lisp:1587); `%rehome-or-reject` (1597-1626) → `record-peer-rejection` (2450-2460), `peer-observe-lamport` (1621) | `lamport.dat`; `rejections.dat` | overwritten in place; `.tmp` + rename | a device session thread | **`lamport-lock` only; `peer-rejections-lock` only** | no | no |

##### B. A device's pull and sync

| # | Function (file:line) | Files | How | When, who | Exclusion | Log record | Redone at open |
|---|---|---|---|---|---|---|---|
| B1 | `apply-peer-create-writes` (peer-streaming.lisp:1339-1382): `note-peer-pull-pending` (transactions.lisp:2811-2818); `apply-pulled-writes` (1283-1298); `apply-stamp-changes` (1377); mark (1380); `apply-pulled-writes-to-indexes` (1328-1337) | `pull-pending.dat` (made); `node-origins.log` (1292); all of A6b; `field-stamps.log`; `transaction-id.dat`; `indexes.dat`; `vseg-*.dat`, including a whole rebuild by `rebuild-vector-segment` (1324): `.rebuilding` then rename | marker by stream `:supersede` (2805-2809); the rest as A6 | `-peer-writer` thread, per shipped node | ML (1362) | **no** (1439-1441) | from the hub. Today an open that finds `pull-pending.dat` runs `repair-cut-pull` (2295-2320); the design's section 10 marks a full resync |
| B2 | `apply-peer-authored-op` (1384-1434) | `conflicts.dat` (1422); as B1; `field-stamps.log` (1428); `pull-cursor.dat` (1429 → transactions.lisp:2767-2775); `applied-ops/` (1430); `lamport.dat` (1433) | cursor and lamport: 8 octets in place | writer thread, per authored op | ML (1407) | no | from the hub (resync); conflicts: no |
| B3 | `apply-peer-purge` (1748-1773) → `peer-purge-node` (1702-1743) | `purge-pending.dat` (written 1761, deleted 1772); `indexes.dat`; `vseg-*.dat`; `ve-index-*/`, `vev-index/`, type index files; `vertex/`, `edge/` (`lhash-remove` 1736, 1740); `heap.dat` (index-list frees); `node-origins.log`, `field-stamps.log`; `conflicts.dat` (`forget-peer-conflicts` 1773) | in place; marker by stream | writer thread: a purge op, or the barrier's purge of the rest (2029) | ML (1754) | no | `finish-cut-purge` finishes one that was cut (1775-1784); else from the hub |
| B4 | `peer-writer-loop` (1946-2054): `:state-create` → `peer-observe-lamport` (1989); `:barrier` → `persist-peer-pull-cursor` (2022) | `lamport.dat`; `pull-cursor.dat` | 8 octets in place | writer thread | **`lamport-lock` only; none for the cursor** | no | cursor: the hub sends again what it has not passed |
| B5 | `peer-push-phase` (2127-2157) | `rejections.dat` (2150); `push-ack.dat` (2156 → transactions.lisp:2842-2850) | `.tmp` + rename; 8 octets in place | the thread that called `peer-sync` | **`peer-rejections-lock` only; none for the ack** | no | ack: the hub dedups a second push by op id (transactions.lisp:2833-2835) |
| B6 | `peer-sync` (2251-2293) | `resync-needed.dat` | deleted (2292) | after a full resync, caller's thread | **none** | no | n/a |
| B7 | `repair-cut-pull` (2295-2320), from `start-replication` (2350) | views, every index, segments; `resync-needed.dat` (2316, memory device) | | open only; listed for completeness | open | no | it is the redo |

##### C, D. A hub's serving, and the peer review API

| # | Function (file:line) | Files | How | When, who | Exclusion | Log record | Redone at open |
|---|---|---|---|---|---|---|---|
| C1 | `serve-pull` (peer-streaming.lisp:1047-1116) → `disclose-nodes` (peer-disclosure.lisp:89-108), `retract-nodes` (118-133) → `write-disclosure` (43-53); also `register-peer-device` with a manifest (peer-streaming.lisp:740-756) | `disclosed/<origin>.dat` | `.tmp` + rename, not flushed | a device session thread, before the first node goes out (1080) and at the ack (1101); the app's registration call | **`disclosures-lock` only**; the pull itself reads under a snapshot (1058) | no | **no** |
| C2 | The device registry: manifest, push-ack, pull-cursor per device | none: it is in memory (`ensure-device-registry`, 730-733; struct 717) | | | | | |
| D1 | `resolve-peer-conflict` (peer-merge.lisp:648-653), `clear-resolved-peer-conflicts` (655-660), `clear-peer-rejections` (peer-streaming.lisp:2472-2476), `record-peer-rejection` (2450) | `conflicts.dat`, `rejections.dat` | `.tmp` + rename | explicit API | **own lock only** | no | no |

##### E. Schema

| # | Function (file:line) | Files | How | When, who | Exclusion | Log record | Redone at open |
|---|---|---|---|---|---|---|---|
| E1 | `save-schema` (schema.lisp:110-119) ← `update-node-type` (282-294) ← `instantiate-node-type` (1038-1115) ← `%install-node-type` (742-770). Entry points: `def-vertex`/`def-edge` on an open graph (810); `create-vertex-type`/`create-edge-type` (runtime-schema.lisp:370-440, at 397); `materialize-schema` (588) | `schema.dat` | `.tmp` + rename | explicit, any thread | **`schema-lock` only** (112) and the global `*sidecar-write-lock*` | no | yes, if the program declares the type before the open: `update-schema` re-instantiates each meta registered under the graph's name (schema.lisp:1141-1146), before the replay (graph.lisp:1116 vs 1298), and the id comes back by name from the registry (1111-1114). A run-time type needs `materialize-schema` first; its manifest is in the system directory |
| E2 | `%ensure-type-in-store` (schema.lisp:381-394), from the `make-<type>` closures (483-502) and spacetime/claim-link.lisp:204 | `schema.dat` | `.tmp` + rename | **lazily, in a transaction's body before its commit**, on the first node of a type declared for another store (#167) | **`schema-lock` only** | no | **no**: the meta is registered under the other store's name (601-616), which `update-schema` does not walk. A replayed node of that type then meets `(node-type-name nil)` in `deserialize-vertex-head` (vertex.lisp:72-76) or `deserialize-edge-head` (edge.lisp:94-97). Read, not run |
| E3 | Outside the store's directory, from the same calls: `assign-type-id` (schema.lisp:157) → `type-registry.log`; `%append-schema-manifest-record` (runtime-schema.lisp:57-67); `%note-edge-occupancy` (type-occupancy.lisp:80-98) | `*system-directory*` | append | as E1, E2 | their own locks | n/a | section 9's |

##### F. Views

| # | Function (file:line) | Files | How | When, who | Exclusion | Log record | Redone at open |
|---|---|---|---|---|---|---|---|
| F1 | `install-view` (views.lisp:724-760), from `def-view` on an open graph (775-817): first `get-view-table-for-class` (215-222), then the rebuild | `views.dat` (221, 759); `indexes.dat` | `.tmp` + rename; mapped | explicit | the first `save-views` (221) holds **`views-lock` only**, before the ML; the rest ML + the group's write lock (736) | no | yes: `install-views` (graph.lisp:1123) from the registered specs |
| F2 | `regenerate-view` (409-444), `regenerate-all-views` (446) | `indexes.dat` (old index freed 421, new one 425, filled 431-441); `views.dat` (430) | mapped; `.tmp` + rename | explicit; `replay` (txn-log.lisp:183); `repair-cut-pull` | ML + group write lock (395-407) | no | derived: after a restore the old root is back and the replay maintains it |
| F3 | `delete-view` (201-213) | `indexes.dat` (frees, 210); `views.dat` (213) | mapped; `.tmp` + rename | explicit | **no ML**: the group's write lock for the frees, which a commit takes only for that class's views; then `views-lock` only | no | partly: a restore brings the view back, maintained by the replay; the drop is not redone |
| F4 | `save-views` (168-199), exported | `views.dat` | `.tmp` + rename | any caller | `views-lock` only | no | n/a |

##### G. Unique, secondary, count, spatial indexes and vector segments

| # | Function (file:line) | Files | How | When, who | Exclusion | Log record | Redone at open |
|---|---|---|---|---|---|---|---|
| G1 | `ensure-index` / `def-index` (index.lisp:1006-1022, 988) → `%ensure-index-built` (955-962) → `%build-index-for-spec` (931) | `indexes.dat`; `secondary-indexes.dat` (962) | mapped; `.tmp` + rename | explicit, graph open | ML (1019) | no | yes (graph.lisp:1270) |
| G2 | `regenerate-secondary-indexes` (899-923) | `indexes.dat` (frees 913, rebuild); `secondary-indexes.dat` (918); `count-indexes.dat` (922) | as G1 | explicit; `repair-cut-pull` | ML (908) | no | content yes; a backend switch is not redone |
| G3 | `rebuild-secondary-indexes` (719-735), exported, called directly | `indexes.dat`; no sidecar | mapped | explicit | **none of its own** | no | yes |
| G4 | `ensure-unique` / `def-unique` (unique-constraint.lisp:692-711) → `%ensure-unique-tuple-built` (583-592) | `indexes.dat`; `unique-indexes.dat` | as G1 | explicit | ML (708) | no | yes (graph.lisp:1273-1274) |
| G5 | `regenerate-unique-indexes` (1076-1092) | as G4 | | explicit; `repair-cut-pull` | ML (1085) | no | as G2 |
| G6 | `rebuild-unique-indexes` (1024-1060), `drop-unique-indexes` (1062-1074), called directly | `indexes.dat` | mapped | explicit | **none of their own** | no | yes |
| G7 | `def-count-index` (count-index.lisp:84-116) → `%ensure-count-index-built` (579-588) | `indexes.dat`; `count-indexes.dat` (587) | as G1 | explicit | ML (113) | no | yes: `install-count-indexes` (590-600) |
| G8 | `rebuild-count-indexes` (602-637) | `indexes.dat` (new maps; the old are freed at close, 384-403); `count-indexes.dat` (636) | as G1 | explicit; G2; `repair-cut-pull`; **a read, row R2** | ML (618) | no | yes (`finish-count-recovery`, count-journal.lisp:388-395) |
| G9 | `rebuild-spatial-indexes` (spatial-query.lisp:445-508), `regenerate-spatial-index` (510-581), `regenerate-spatial-indexes` (583) | `indexes.dat`; `spatial-indexes.dat` twice, `:complete nil` then complete (490/507, 540/579) | as G1 | explicit; `repair-cut-pull` | ML + `txn-lock` (440-443) | no | yes (graph.lisp:1139-1160, 1352) |
| G10 | `regenerate-vector-segments` (segment.lisp:779-793) → `rebuild-vector-segment` (631-768) | `vseg-*.dat` | built at `<file>.rebuilding`, renamed in (764); or deleted when no node has a vector (741) | explicit; `repair-cut-pull`; a pull (B1) | ML (782); `rebuild-vector-segment` called directly holds **none** | no | yes |
| G11 | `reset-vector-segment` (808-845) | `vseg-*.dat` | **deleted** (843) | explicit | ML (829) | no | partly: a restore brings the file back, dirty, and the open rebuilds it at its old width (graph.lisp:307) |
| G12 | `rebuild-vector-segment-batched` (847-966), exported | `vseg-*.dat`; may create it (953) and grow it | mapped in place | explicit, a migration that runs for minutes | **no ML by design** (transactions.lisp:1865-1873, 1894-1907); the segment's write lock for each put | no | yes: a dirty segment is rebuilt whole |
| G13 | `presize-vector-segment` (547-562), exported | `vseg-*.dat` | extended | explicit; the shadow loader (shadow-store.lisp:439) | **segment write lock only** | no | yes |
| G14 | `undef-index`, `undef-unique`, `undef-count-index` | none until the next open (index.lisp:1035-1038) | | | | | |

##### H-P. Heap, type index, restore, migration, policy, memory graphs, dumps, the log

| # | Function (file:line) | Files | How | When, who | Exclusion | Log record | Redone at open |
|---|---|---|---|---|---|---|---|
| H1 | `gc-heap` (gc.lisp:152-173) | `heap.dat` (`free`, 171) | mapped in place | explicit; a recovering open (graph.lisp:1310) | **none** | no | yes, at a recovering open or `:gc-heap-p` |
| H2 | `compact-vertices` (vertex.lisp:365-370) | `vertex-index.dat`; `heap.dat` (cells freed, index-list.lisp:176) | mapped in place | explicit | **no ML**; type-index stripe lock | no | no; harmless: a restore brings back the uncompacted state, and scans filter deleted nodes |
| H3 | `compact-edges` (edge.lisp:782-830) | `edge-index.dat`, `ve-index-*/`, `vev-index/`, `heap.dat`; plus `delete-edge` commits | mapped in place | explicit ("quiescent graph only", 793-794) | **no ML** for the index removals (828-830) | only the `delete-edge` commits | as H2 |
| I1 | `%ti-ensure-capacity` (type-index.lisp:84-108) | `vertex-index.dat`, `edge-index.dat` | **file extended** (`extend-mapped-file` 107; `%posix-extend-file-backing`, posix.lisp:280-288) | from `%ti-list` (110): writes, and **reads, row R1** | **`type-index-grow-lock` only** | no | n/a: zeros are an empty slot (type-index.lisp:65-71) |
| J1 | `%write-highest-transaction-id` called directly (transactions.lisp:1227-1246) | `transaction-id.dat` | raw overwrite, no lock | "for crash-fabricating tests" (1228-1233) | none | | |
| K1 | `replay` (txn-log.lisp:170-188) → `recreate-graph` (transaction-restore.lisp:125-181) | `migrations.sexp` **deleted** (174-175); all of A6 for each batch of ten (177); `transaction-id.dat` (179); then every view regenerated (179-184) | as A6 | explicit, on an open graph: "a store put back from a dump" | **none for the applies**; ML only for the view rebuild | **no** | no |
| L1 | `migrate-store` (store-migration.lisp:189-229), `%record-step-done` (165-176), `%set-`/`%clear-store-migration-in-progress` (246-259) → `write-store-migration-record` (123-136) | `migrations.sexp` | `migrations.sexp.tmp` + rename | explicit on an open graph, or `:if-migration-pending :migrate` (graph.lisp:1609-1626); the steps' data changes are commits (spacetime/migrate.lisp:226, 308; rules/migrate.lisp:69) | **none** | the data yes; the record no | yes: each step's `pending-p` reads the data (203-206) |
| M1 | `set-store-recovery-policy` (shadow-store.lisp:153-165), exported | `policy.dat` | stream `:supersede` in place, no rename | explicit, takes a location | **none** | no | no |
| N1 | `checkpoint-memory-graph` (memory-graph.lisp:1235-1249) → `%write-memory-checkpoint` (1204-1233) | `graph.img` (`graph.img.tmp`, fsync, rename, directory fsync: 1003-1020); `pull-pending.dat` deleted (1230); `tx/` | | explicit, or the close; no thread or timer starts one | ML (1213) | n/a | n/a |
| N2 | A running memory graph's other files | `transaction-id.dat` (A6h); `schema.dat` (E); `views.dat` (F; `save-views` has no memory method); `vseg-*.dat` (A6e, G10-G13); for a memory peer every sidecar of A3, A5, A9, B, C, D. Not written: `count-journal.dat` (count-journal.lisp:47-52) and the four root sidecars (index.lisp:752; unique-constraint.lisp:1176; count-index.lisp:655; graph.lisp:105) | as those rows | | | | |
| O1 | `snapshot` (txn-log.lisp:26-96) | **`txn-log/` alone**: `txn-log/in-progress/<name>` (69-76), renamed to `txn-log/snap-<time>-<uuid>` (79); older `snap-*` pruned (8-24, 85-87). `backup` writes only the path it is given (backup.lisp:244-246). A memory graph's method is a no-op (memory-graph.lisp:1555) | | explicit; the close | `txn-lock` (37) | n/a | n/a |
| P1 | The log's own thread: `%flusher-loop` (commit-log.lisp:613-632), `retire-log` (transactions.lisp:4593-4607), `retire-older-logs` | `tx/` alone | | | commit-log lock, `log-readers-lock` | | |

#### Every thread a store starts

| Thread | Started at | Files it writes |
|---|---|---|
| "commit log flush" | commit-log.lisp:641, lazily by `commit-log-flush-soon` / `-retire-soon` | `tx/` only. It reads `push-ack.dat` on a device (transactions.lisp:4574) |
| master's listener, and a session thread for each slave | transaction-streaming.lisp:878, 544 | none: they read the log and write sockets |
| slave thread | transaction-streaming.lisp:896 | row A8 |
| `<name>-peer-hub`, and a session thread for each device | peer-streaming.lisp:2345; `accept-connections` | C1 (`disclosed/`); A9 (`rejections.dat`, `lamport.dat`); commits through re-home; `tx/` flush (1689) |
| `<name>-peer-writer` | peer-streaming.lisp:2356 | B1-B4, and the device's local writes, which are commits (2044-2052) |
| the thread that calls `peer-sync` | the application's | B5, B6 |
| "buffer-pool-thread" | buffer-pool.lisp:325, one per image | none (pools in memory) |
| "forward timer" of the rules add-on | rules/thresholds.lisp:294 | not traced. `rules/` and `spacetime/` have no file primitive (grep), so any store write it makes is a commit |
| REST and GUI server threads | hunchentoot / http-listener | commits only; no file primitive writes under a store (grep of rest.lisp, gui/, query/) |

There is no reaper thread, no memory-checkpoint thread, and no thread that saves sidecars.

#### 1. Writers that run outside any transaction commit

Each needs the gate by hand.

- Device pull under the ML: B1, B2, B3.
- Device and hub sidecars with no ML: A9, B4, B5, B6, C1, D1.
- Slave apply: A8. It appends and applies in `apply-received-record`, not `%commit`.
- Schema: E1, E2.
- Views: F1 to F4.
- Index lifecycle: G1 to G9. G8 is also reached from a read.
- Vector segments: G10 to G13.
- Heap and compaction: H1, H2, H3.
- Type index growth: I1.
- `replay` / `recreate-graph`: K1.
- `migrations.sexp`: L1. `policy.dat`: M1.
- A memory graph's checkpoint: N1. The design keeps it under the ML.
- Inside a commit but before its append, so the gate must be closed before them: A1, A2, A3, A4.

#### 2. Writers that hold no manager lock

These can race a checkpoint copy today; each holds a per-structure lock at most.

| Writer | What it holds |
|---|---|
| `gc-heap` (H1) | nothing |
| `recreate-graph`'s applies (K1) | nothing |
| `compact-vertices`, `compact-edges` index removals (H2, H3) | stripe and bucket locks |
| `rebuild-vector-segment-batched`, `presize-vector-segment`, `rebuild-vector-segment` called directly (G12, G13, G10) | the segment's lock |
| `rebuild-secondary-indexes`, `rebuild-unique-indexes`, `drop-unique-indexes` called directly (G3, G6) | skip-list locks |
| `delete-view`; the first `save-views` of `install-view`; `save-views` called directly (F3, F1, F4) | group lock or `views-lock` |
| `save-schema` from `def-vertex`/`def-edge`, `create-*-type`, `%ensure-type-in-store` (E1, E2) | `schema-lock` |
| `%ti-ensure-capacity` (I1) | grow lock |
| `write-store-migration-record` (L1); `set-store-recovery-policy` (M1) | nothing |
| `persist-peer-pull-cursor` at the barrier (peer-streaming.lisp:2022); `persist-peer-push-ack` (2156); deletion of `resync-needed.dat` (2292) | nothing |
| `peer-observe-lamport` at peer-streaming.lisp:1587, 1621, 1989 | `lamport-lock` |
| `record-peer-rejection` at 1618, 2150; D1 | own lock |
| `write-disclosure` (C1) | `disclosures-lock` |

Transient names that a copy can meet half-written, all in the store's directory: `<sidecar>.tmp` (graph.lisp:52; peer-merge.lisp:256; peer-disclosure.lisp:46), `migrations.sexp.tmp`, `graph.img.tmp`, `vseg-*.dat.rebuilding` (segment.lisp:665).

#### 3. Reads that write

- **R1.** `get-type-index-list` (type-index.lisp:169) → `%ti-list` → `%ti-ensure-capacity` (84-108) extends `vertex-index.dat` / `edge-index.dat` when asked for a type id at or past the table's capacity. The table starts at 4,096 slots (globals.lisp:389) and ids are the registry's, sparse. Read callers: `map-vertices` (vertex.lisp:288), `map-edges` (edge.lisp:678), gui/api.lisp:326, gui/find.lisp:177, graph.lisp:244, spatial-registry.lisp:467, gc.lisp:83. Lock: the grow lock only.
- **R2.** `count-index-lookup` (count-index.lisp:871, at 883) and `map-count-index` (909, at 923) → `%count-refresh` (757-774) → `rebuild-count-indexes` when a re-apply or a pull left the maps stale: writes `indexes.dat` and `count-indexes.dat`, under the ML.
- **R3.** A hub's serving of a pull writes `disclosed/<origin>.dat` (C1).
- **R4.** Not a read, but before any commit: constructing a node of a type new to the store writes `schema.dat` (E2).
- **R5.** `node-spatial-index` (spatial-registry.lisp:170-176) is a get-or-create accessor that would allocate in `indexes.dat` with no lock. It has no caller in the tree.

Read and found not to write a store file:
- lookups and cache fills: the node cache (transactions.lisp:1157-1159), the skip-list node cache (skip-list.lisp:278-300) and the type-index cache (type-index.lisp:118-135) are in memory;
- `find-in-skip-list` unlinks dead nodes only under `*skip-list-sole-writer-p*` (skip-list.lisp:682-686), which only the open's replay binds (transactions.lisp:4719, 4820);
- statistics counters are in memory (stats.lisp:100-115);
- read pins are in memory (transactions.lisp:934-990);
- `vector-search` creates no segment (graph.lisp:352-372);
- `%unique-index-to-consult` and `%unique-tuple-index-for` without `:create-p` register nothing (unique-constraint.lisp:296-303, 454-481).

I found no access-time stamp.

#### 4. Not settled

1. **Lamport after a restore.** A6's replay never raises `lamport.dat`. Is a counter below ops already in the log acceptable, or must `%replay-record` call `peer-observe-lamport` with `(third op)`? Lines: transactions.lisp:4703-4730, 2871-2880; graph.lisp:1234.
2. **Which kind are `conflicts.dat`, `rejections.dat` and `disclosed/`?** None has a record or a redo; they look like kind 3, or need a flush before they are relied on. `disclosed/` fails open (peer-disclosure.lisp:3-14; peer-streaming.lisp:1080, 1095). The hub's manifest and per-device acks are in memory, so the next pull after a hub restore depends on `register-peer-device`'s `:manifest` (740-756).
3. **E2, replay over an older `schema.dat`.** I read that it would fail and did not run it. Lines: schema.lisp:359-394, 601-616, 1124-1146; vertex.lisp:65-76; edge.lisp:88-97.
4. **`replay` / `recreate-graph` on a serving graph (K1).** No lock, no log record, and the docstrings do not say whether a quiesced store is required. If not required, it needs the gate and a count. Lines: txn-log.lisp:170-188; transaction-restore.lisp:125-181.
5. **`migrate-store` on a memory peer.** It returns early for `(typep graph 'memory-graph)` (store-migration.lisp:191), and `memory-peer-graph` is not a `memory-graph` (memory-graph.lisp:105, 117). So it would write `migrations.sexp` there. Intended?
6. **A refused commit can leave a root sidecar naming a new, empty index (A1).** Harmless as far as I read (`install-*` and the claims are idempotent), but it is a file change by a commit that gets no record.
7. **Not read line by line:**
   - the B+ tree's read paths; I checked only that every `%bpt-write-page`, `%bpt-sync-*` and `%bpt-alloc-page` call sits in a mutator (bplus-tree.lisp:364-369, 685-948);
   - the Windows twins of `extend-mapped-file` and `%posix-extend-file-backing` (win32-map.lisp, win32.lisp);
   - the rules "forward timer" thread's firing (rules/thresholds.lisp:236-300).
8. **Left to the other reviewer:** the bodies of `open-graph`, `make-graph`, `open-memory-graph` and `close-graph`, the shadow swap, `restore-system`, `compact-device`'s replacement, `migrate-graph`, `backup`. One open-time write I passed: `open-store-log` sets the storage-version byte in `heap.dat` (transactions.lisp:4532-4534).

## Part 2: the open, the close, whole directories, the system directory

Audit of store-life edges and whole-directory operations, for the checkpoints design (#10082). Read-only; nothing edited, committed or run. All paths are relative to `the checkout's root`. Every row rests on lines I read; what I placed only by call site is listed under "Not settled".

**Headline findings**

- An open of a cleanly closed, unchanged store writes store files before its marker: `schema.dat` is rewritten on every open, and every vector segment's header is stamped dirty and msync'd.
- A store whose declarations changed while closed has `indexes.dat`, `views.dat`, `spatial-indexes.dat` and segment files rebuilt before the marker, and before `%gos-mutated`. An abort after that deletes the marker.
- The marker itself is never fsynced, nor is its removal, nor a disk store's directory.
- A clean close flushes only the mapped tables (msync `MS_SYNC`) and the commit log. Every sidecar, every segment, the mark and all peer files are left in the system's cache.
- `%copy-directory-tree` copies every subdirectory, so it would copy `checkpoints/`. Nine test call sites use it to fabricate a kill and want the whole copy, so the exclusion belongs at the two engine callers.
- No system-directory write is fsynced. Each is a `finish-output` at most.

---

#### Part 1 — the open

##### 1a. `open-graph` / `%open-graph-1` (disk), in execution order

"Marker" is `graph.lisp:1173-1175`; "mutated" is `(setf (%gos-mutated state) t)` at `graph.lisp:1210`.

| # | Step (file:line) | File touched | What it does | vs marker | vs mutated |
|---|---|---|---|---|---|
| 1 | `%recover-store-replacement`, `graph.lisp:1505` → `backup.lisp:839-847`, `791-837`, `753-789` | `<dir>.replacement/`, `<dir>.replaced/`, `replacement.dat`, `replacement.tmp` | Only if a replacement was cut short: renames `.replacement` to the store (`809-810`), fsyncs the parent then deletes `.replaced` whole (`769-772`), deletes an abandoned `.replacement` (`775-776`), deletes the store's own marker files (`781-788`) | before | before |
| 2 | `read-store-migration-record`, `graph.lisp:1551` → `store-migration.lisp:114-121` | `migrations.sexp` | read only | before | before |
| 3 | `ensure-directories-exist`, `graph.lisp:997` | store directory | creates it if missing | before | before |
| 4 | probes, `graph.lisp:1004-1014` | `tx/log-in-doubt`, `.dirty` | read only; under `:recover` an inherited marker stays until step 17 | before | before |
| 5 | `open-memory` ×2, `graph.lisp:1024, 1031` → `allocator.lisp:232-268` | `heap.dat`, `indexes.dat` | no write. `mmap-file :create-p nil` skips the create block (`mmap.lisp:204-215`); only the magic, version and pointer are read | before | before |
| 6 | `open-lhash` ×5, `graph.lisp:1027-1041` → `linear-hash.lisp:343-406` | `vertex/`, `edge/`, `ve-index-in/`, `ve-index-out/`, `vev-index/` | reads `struct.dat` (`348`); maps three files `:create-p nil` (`352-357`). `%journal-learn-room` writes nothing (`694-699`). `%journal-undo` writes `table.dat`, `overflow.dat`, `config.dat` only when the journal byte is armed (`733-751`) | before | before |
| 7 | `open-type-index` ×2, `graph.lisp:1079, 1081` → `type-index.lisp:74-82` | `vertex-index.dat`, `edge-index.dat` | no write at open; see step 16b | before | before |
| 8 | schema restore, `graph.lisp:1084-1098` | `schema.dat` | read; `init-schema` when absent is memory only (`schema.lisp:87-108`) | before | before |
| 9 | `set-store-recovery-policy`, `graph.lisp:1110-1111` → `shadow-store.lisp:153-167` | `policy.dat` | rewritten (`:supersede`), only when there is no `schema.dat` and `:recovery-policy` was given | before | before |
| 10 | `update-schema`, `graph.lisp:1116` → `schema.lisp:1124-1146` | `schema.dat` (+ `schema.dat.tmp`); system directory | Always ends in `save-schema` (`1146`): `schema.dat.tmp` then rename (`schema.lisp:110-119`, `graph.lisp:46-55`). Per new or changed type, `update-node-type` saves again (`schema.lisp:1096, 1115, 294`). System directory: `type-registry.log` (`953`, `1113`), `edge-occupancy.dat` (`1045`), `schema-manifest.dat` (`1063`). All skipped under `*schema-update-suppressed*` (`1131-1134`) | before | before |
| 11 | `restore-views`, `graph.lisp:1117` → `views.lisp:115-166` | `views.dat`, `indexes.dat` | read only; `open-bplus-tree` and `open-skip-list` only read (`bplus-tree.lisp:374-399`, `skip-list.lisp:444-467`) | before | before |
| 12 | `install-views`, `graph.lisp:1123` → `views.lisp:762`, `724-760` | `views.dat`, `indexes.dat` | KEEP: nothing. A class with no view group: `save-views` (`views.lisp:215-222`). Changed def-view: `regenerate-view` (`409-436`), which frees the old index, allocates a new one, calls `save-views` (`430`), and adds every node. New def-view: `save-views` (`759`) then `regenerate-view` | before | before |
| 13 | `regenerate-all-views` (`graph.lisp:1125`); interrupted B+ views (`1130-1133`) | `views.dat`, `indexes.dat` | as step 12 | before | before |
| 14 | `restore-spatial-index-roots` (`graph.lisp:1140`, `126-195`); report (`1144`) | `spatial-indexes.dat` | read only | before | before |
| 15a | `rebuild-spatial-indexes`, `graph.lisp:1160` → `spatial-query.lisp:445-508` | `spatial-indexes.dat`, `indexes.dat` | When no current, complete sidecar: frees indexes, writes the sidecar `:complete nil` (`490`), inserts, writes it complete (`507`). The code's own comment says this runs before `.dirty` (`graph.lisp:1154-1159`) | before | before |
| 15b | `install-spatial-indexes`, `graph.lisp:1167` → `spatial-registry.lisp:425-457` | `spatial-indexes.dat`, `indexes.dat` | Re-gridded precision, or an index declared since the close over stored nodes: `regenerate-spatial-index` (`spatial-query.lisp:510-580`; sidecar at `540`, `579`). Then `%create-missing-spatial-indexes` saves (`spatial-registry.lisp:492-501`) | before | before |
| 16a | `restore-vector-segments`, `graph.lisp:1171` → `251-318` | every `vseg-<owner>-<slot>.dat`, and `.rebuilding` | Each existing segment: `open-vector-segment` writes the dirty flag into the header and msyncs the header (`segment.lisp:156-168`). Unclean (`graph.lisp:294-308`) or missing with nodes (`309-315`): `rebuild-vector-segment` (`segment.lisp:631-768`) deletes `.rebuilding` (`668`), may delete the segment (`741`), creates the temp file (`747`), fills, closes, renames (`764`), reopens (`765`) | before | before |
| 16b | type-index growth on a read, `type-index.lisp:169-170 → 110-116 → 84-107` | `vertex-index.dat`, `edge-index.dat` | `get-type-index-list` extends the file when the type id is at or above its capacity. Reached before the marker from `%vector-segment-owner-has-nodes-p` (`graph.lisp:243-244`) and `%spatial-owner-has-nodes-p` (`spatial-registry.lisp:460-474`) | before | before |
| 17 | **the marker**, `graph.lisp:1173-1175` | `.dirty` | `with-open-file :if-exists :supersede`; content is `(get-universal-time)`. No fsync of the file or the directory | — | before |
| 18 | transaction manager, `graph.lisp:1190` → `transactions.lisp:3462-3470` | — | reads only | after | before |
| 19 | store registry, `graph.lisp:1203` (shadow) or `1206` → `graph-class.lisp:54-55` | system directory `store-registry.log`, `.lock` | append when the name is new (`store-registry.lisp:114-159`) | after | before |
| 20 | **mutated ← t**, `graph.lisp:1210` | — | — | after | — |
| 21 | `save-spatial-index-roots`, `graph.lisp:1213` | `spatial-indexes.dat` | rewritten unsettled, on every open | after | after |
| 22 | peer loaders, `graph.lisp:1234-1251` | peer sidecars, `applied-ops/` | Loaders read. `map-peer-log` cuts a torn tail of `field-stamps.log` / `node-origins.log` (`peer-merge.lisp:125-140`, called at `307`, `399`). `applied-ops/` is opened or made (`linear-hash.lisp:279, 302-318`) | after | after |
| 23 | unique and secondary roots, `graph.lisp:1261-1274` | `unique-indexes.dat`, `secondary-indexes.dat`, `indexes.dat` | restore reads; rebuild and save when a sidecar is absent; installs build what is newly declared | after | after |
| 24 | `open-store-log`, `graph.lisp:1282` → `transactions.lisp:4523-4542` | `heap.dat` byte 1, `tx/` | Version byte set when it is the older one (`4532-4534`). `tx/log-feeds` with file and directory fsync for a feeding role (`4537-4539`, `commit-log.lisp:440-446`). `open-commit-log` (`commit-log.lisp:680-713`): deletes a headerless last segment (`228`), ftruncate and fdatasync of the last (`252-256`), retire (`709`), a new segment with fdatasync and `tx/` fsync (`712`, `348-377`) | after | after |
| 25 | `prepare-count-recovery`, `graph.lisp:1295` → `count-journal.lisp:366-386` | `count-indexes.dat`, `count-journal.dat` | An existing journal is mapped with `:create-p` at its default T (`count-journal.lisp:89-90`): one zero byte written at offset 1 MiB − 1 and an fchmod, on every open (`mmap.lisp:204-215`, `posix.lisp:280-287`). Owed byte (`385`) | after | after |
| 26 | `delete-left-files` (`1296`), `recover-transactions` (`1298`), `replay-commit-log` (`1299`), `retire-log-at-open` (`1302`) or `close-store-log` (`1303`) | `tx/*`, all mapped tables, `transaction-id.dat` | the replay | after | after |
| 27 | `gc-heap`, `graph.lisp:1310-1311` | `heap.dat` | on a recovering open or on request | after | after |
| 28 | `rebuild-spatial-indexes` (`1352-1356`); `finish-count-recovery` (`1360` → `count-journal.lisp:388-410`) | `spatial-indexes.dat`, `indexes.dat`, `count-journal.dat` | journal made if counts are declared (`402-403`); owed byte cleared, boot identity written (`409-410`) | after | after |
| 29 | `attach-to-system-clock`, `graph.lisp:1366` → `transactions.lisp:3749-3780` | clock directory | `:attach` journal line; ceiling if the watermark crosses it | after | after |
| 30 | `ensure-directories-exist` (`1367`); `init-replication-log` (`1368` → `transactions.lisp:3476-3492`) | `tx/`, `tx/replication-<id>.log` | the replication log only for a store without a commit log | after | after |
| 31 | `start-replication`, `graph.lisp:1370` | device files | a device with `pull-pending.dat` runs `repair-cut-pull` (`peer-streaming.lisp:2351-2352`) | after | after |
| 32 | migration branch, `graph.lisp:1562-1628` | `migrations.sexp`, a whole-directory copy | Part 3 | after a full open | — |

##### 1b. `make-graph` / `%make-graph-1`

| Step (file:line) | File | vs marker (`graph.lisp:645-646`) |
|---|---|---|
| refusals: `%recover-store-replacement` (`896`), existing `.dirty` (`906-907`), `%refuse-a-store-at` (`910`, `730-736`) | — | before |
| `ensure-directories-exist` (`548`); `policy.dat` (`555-556`) | directory, `policy.dat` | before |
| `create-memory` ×2 (`567, 578` → `allocator.lisp:211-224`); `make-vertex-table`, `make-edge-table` (`570, 574`); `make-ve-index` ×2, `make-vev-index` (`582-588` → `linear-hash.lisp:267-341`) | `heap.dat`, `indexes.dat`, five lhash directories with four files each | before |
| `make-type-index` ×2 (`625-630` → `type-index.lisp:59-72`) | `vertex-index.dat`, `edge-index.dat` | before |
| `update-schema` (`638`) | `schema.dat`, system directory | before |
| `rebuild-spatial-indexes` (`644`) | `spatial-indexes.dat`, twice | before |
| **marker** (`645-646`): `with-open-file`, no `:if-exists`, no fsync | `.dirty` | — |
| store registry (`648`) | system directory | after |
| `(setf (%gos-mutated state) t)` only with `:replay-txn-dir` (`660`), then `replay` (`662`) | everything | after |
| peer loaders and `applied-ops/` (`663-687`); `tx/` (`702`); `init-replication-log` (`703`); `open-store-log` (`704`); installs (`711-717`); `start-replication` (`721`) | — | after |
| `stamp-store-migration-record` (`950-951` → `store-migration.lisp:231-244, 123-136`): temp then rename, `finish-output` only | `migrations.sexp` | after |

Every file of a new store exists before its marker. A make killed before `645` leaves `heap.dat` and the rest with no `.dirty`, which `open-graph` reads as closed cleanly. `%remove-made-store-files` (`738-745`, called at `954-959`) runs only on an unwind.

##### 1c. Memory graph

| Step (file:line) | File | vs marker (`%write-dirty-marker`, `memory-graph.lisp:211-214`) |
|---|---|---|
| **make**: refusals (`328-330`); directory (`331`); `update-schema` (`346`) | `schema.dat` | before (marker at `347`) |
| make: peer slots (`351` → `270-294`); `tx/` (`359-360`); `init-replication-log` (`361`); `open-store-log` (`362`); attach (`377`); `%write-memory-checkpoint` (`380-381`) | `applied-ops/`, `tx/`, clock directory, `graph.img` | after |
| **open**: directory (`1411`); `.dirty` noted, never refused (`1414`); schema read (`1263-1267`); `update-schema` (`1269`) | `schema.dat`, system directory | before (marker at `1270`) |
| open: peer slots (`1275`); image read (`1281`); `persist-highest-transaction-id` (`1286` → `transactions.lisp:1248-1270`), no flush | peer files, `applied-ops/`, `transaction-id.dat` | after |
| open: `restore-vector-segments` (`1300`); `open-store-log` (`1301`); replay and retire (`1306-1310`) | `vseg-*.dat`, `tx/` | after |
| open: attach (`1380`); `%write-memory-checkpoint :opening t` when the image is unstamped (`1383-1385`) | clock directory, `graph.img` | after |

A memory graph has no "mutated" state. Its marker is `:supersede` with no fsync.

##### 1d. The abort paths

| Function | What it writes or deletes | file:line |
|---|---|---|
| `%abort-graph-open` | Closes raw resources and the graph's tables (each a `munmap-file :save-p t`). Closes each vector segment, which writes the clean flag with no msync. Closes the count journal, the commit log and the peer logs. Deletes `.dirty` only when neither mutated nor inherited | `graph.lisp:490-529`; delete at `525-528` |
| Consequence | Steps 10 to 16 above rewrite `schema.dat`, `views.dat`, `spatial-indexes.dat`, `indexes.dat` and segments while mutated is NIL. A failure between `1173` and `1210` (for example the store-id collision at `1206`) deletes the marker. Only the mapped tables are msync'd; the sidecars, the segments and the directory are not | `graph.lisp:1116-1171, 1206, 1210, 525-528` |
| `%abort-memory-graph-open` | Once open: `close-graph :snapshot-p nil`, which removes the marker whoever wrote it. Before that: closes segments and logs, deletes `.dirty` only when it did not pre-exist | `memory-graph.lisp:216-262` |

##### 1e. The two questions

**A cleanly closed, unchanged store: does its open write store files before the marker?** Yes, two things:

1. `schema.dat` is replaced through `schema.dat.tmp` and a rename, on every open: `graph.lisp:1116` → `schema.lisp:1146`. The fingerprint test says so and leaves it out: `tests/type-id-width-tests.lisp:302-325` excludes `schema.dat`, `spatial-indexes.dat` and `tx/`. Only a frozen open (`*schema-update-suppressed*`, `schema.lisp:1131-1134`) skips it.
2. Each vector segment's header gets the dirty flag, msync'd: `segment.lisp:156-168`, from `graph.lisp:291`.

Nothing else. The lhash, allocator and type-index opens write nothing on such a store (rows 5 to 7). `linear-hash-tests.lisp:429-444` checks that an open alone leaves `config.dat` at its length. After the marker even an unchanged store is written: `spatial-indexes.dat` (row 21), the log (row 24), `count-journal.dat` (rows 25, 28).

**Declarations changed while closed: what is written before the marker?**

| Change | Written before the marker | file:line |
|---|---|---|
| A schema class added or changed | `schema.dat`, once per such type and once more; `type-registry.log`, `edge-occupancy.dat`, `schema-manifest.dat`; a type-index file extended if the new id is at or above capacity and step 16b reaches it | `schema.lisp:1038-1115, 294, 1146`; `type-index.lisp:84-107` |
| A new or changed def-view, or `:regenerate-views t` | `views.dat` (one to three times); `indexes.dat` (old index freed, new one allocated and filled, may grow) | `views.lisp:724-760, 409-436, 215-222`; `graph.lisp:1123-1133` |
| A spatial index re-gridded, or declared over stored nodes; a missing, incomplete or older sidecar | `spatial-indexes.dat` (incomplete, then complete); `indexes.dat` | `spatial-registry.lisp:425-457, 492-501`; `spatial-query.lisp:445-508, 510-580`; `graph.lisp:1160, 1167` |
| A vector segment missing, or not closed cleanly | `vseg-….dat.rebuilding` created, filled, renamed over `vseg-….dat`; or the segment deleted when no node has a vector | `segment.lisp:631-768`; `graph.lisp:286-318` |
| A new `def-index`, `:index` slot, `:unique` slot, `def-unique`, or count declaration | Nothing before the marker. Built at `graph.lisp:1261-1274` and `1360`, after the marker and after mutated | `graph.lisp:1261-1274`; `count-journal.lisp:395` |
| `:recovery-policy` on a directory with no `schema.dat` | `policy.dat` | `graph.lisp:1110-1111` |

---

#### Part 2 — the close

##### 2a. Every flush primitive the engine has

| Name and signature | file:line | What it calls | Platforms | Callers (non-test) |
|---|---|---|---|---|
| `(sync-region mapped-file &key addr length)` | `mmap.lisp:239-242` | `%map-flush` over the whole file length by default | all | `mmap.lisp:250`; `segment.lisp:168` (header only) |
| `(munmap-file mapped-file &key (save-p nil))` | `mmap.lisp:244-260` | With `save-p`: `sync-region`, then unmap and close; warns `flush-failed-warning` when the flush returned below zero | all | With `:save-p t`: `allocator.lisp:91`, `linear-hash.lisp:409-411`, `type-index.lisp:138`, `count-journal.lisp:104`. Without: `segment.lisp:195`, `allocator.lisp:248`, `linear-hash.lisp:404`, `backup.lisp:336`, `type-seeding.lisp:42` |
| `(%map-flush base length fd)` | `posix.lisp:479-483` | `msync(base, length, MS_SYNC)`; `fd` ignored. `+ms-sync+` is 4 on Linux, #x10 on Darwin (`posix.lisp:88`). No `MS_ASYNC` constant exists | Linux, macOS | `sync-region` |
| `(%map-flush base length fd)` | `win32-map.lisp:212-235` | `FlushViewOfFile` in 64 MiB pieces (`%flush-pieces`, `195-199`), then `FlushFileBuffers`; returns −1 on a `win32-error` | Windows | `sync-region` |
| `(%flush-view start size)`, `(%flush-file fd)` | `win32-map.lisp:203-210` | `FlushViewOfFile`, `FlushFileBuffers` | Windows | `%map-flush` |
| `(%posix-msync addr length flags)` | `posix.lisp:434-435` | `msync(2)` | POSIX | `%map-flush` |
| `(%posix-fdatasync fd)` | `posix.lisp:227-234` | Linux `fdatasync`; other POSIX `fcntl(fd, 51)`, which is F_FULLFSYNC; signals | Linux, macOS | `commit-log.lisp:256, 376, 500` |
| `(%posix-fdatasync fd)` | `win32.lisp:323-328` | `FlushFileBuffers` | Windows | same |
| `(%posix-fsync-file path)` | `posix.lisp:173-180` | open read-only, `fsync(2)`, close; signals. Plain fsync on macOS too | Linux, macOS | `commit-log.lisp:433, 445`; `memory-graph.lisp:1014` |
| `(%posix-fsync-directory path)` | `posix.lisp:163-170` | the same on a directory | Linux, macOS | `commit-log.lisp:377, 434, 446, 464`; `memory-graph.lisp:1020`; `backup.lisp:769` |
| `(%posix-fsync-file path)`, `(%posix-fsync-directory path)` | `win32.lisp:502-509` | both call `%flush-path` | Windows | same |
| `(%flush-path path)` | `win32.lisp:493-499` | opens the existing file or directory for writing, `FlushFileBuffers` | Windows | the two above |
| `flush-failed-warning`, reader `flush-failed-path` | `conditions.lisp:151-156`; exported `package.lisp:144-145` | signalled at `mmap.lisp:258-259` | all | handled only in `close-graph :around`, `graph.lisp:1667-1672` |

No `fsync-directory` or `%fsync` by those names exists. A stream's `finish-output` is the only "flush" anywhere else.

##### 2b. What a clean close does for each file

The order is `graph.lisp:1706-1847` (primary), then the peer `:after` (`1857-1882`), then `%settle-dirty-marker` from the `:around` (`1660-1686`, `1636-1658`). There are no `close-graph` methods for `master-graph` or `slave-graph`; theirs are `stop-replication` (`transaction-streaming.lisp:882-888, 900-904`).

| File | What the close does | On the disk? | file:line |
|---|---|---|---|
| `heap.dat`, `indexes.dat` | `close-memory` → `munmap-file :save-p t` → msync `MS_SYNC` of the whole file; Windows adds `FlushFileBuffers` | yes, the data | `graph.lisp:1827-1832`; `allocator.lisp:89-92` |
| `vertex/`, `edge/`, `ve-index-in/`, `ve-index-out/`, `vev-index/`: `config.dat`, `table.dat`, `overflow.dat` | `close-lhash`: three `munmap-file :save-p t` | yes, the data | `graph.lisp:1805-1819`; `linear-hash.lisp:408-411` |
| the same directories' `struct.dat` | nothing; written once at make by `cl-store:store` | never flushed | `linear-hash.lisp:302` |
| `vertex-index.dat`, `edge-index.dat` | `close-type-index` → `munmap-file :save-p t` | yes, the data | `graph.lisp:1799-1804`; `type-index.lisp:137-138` |
| `count-journal.dat` | `close-count-journal` → `munmap-file :save-p t` | yes, the data | `graph.lisp:1826`; `count-journal.lisp:99-105` |
| every `vseg-*.dat` | `close-vector-segment`: writes the clean flag, then `munmap-file` with no `save-p` | **no** | `graph.lisp:1823-1825`; `segment.lisp:187-197` |
| `unique-indexes.dat` | `%atomic-cl-store`: `.tmp` then rename; no fsync of the temp or the directory. A plain graph in a peer's store deletes it instead | **no** | `graph.lisp:1747`; `unique-constraint.lisp:1169-1180, 1211`; `graph.lisp:46-55` |
| `secondary-indexes.dat` | the same | **no** | `graph.lisp:1748`; `index.lisp:764` |
| `count-indexes.dat` | the same, after a rebuild when stale and the freeing of retired maps | **no** | `graph.lisp:1755-1761`; `count-index.lisp:668` |
| `spatial-indexes.dat` | the same, with `:settled t` | **no** | `graph.lisp:1765, 78-124` |
| `schema.dat`, `views.dat` | nothing at close | **no** | `schema.lisp:110-119`; `views.lisp:168-199` |
| `transaction-id.dat` | nothing at close; written in place by each commit, no flush | **no** | `transactions.lisp:1229-1270` |
| `policy.dat`, `migrations.sexp` | nothing | **no** | `shadow-store.lisp:161-166`; `store-migration.lisp:123-136` |
| `txn-log/snap-…` | `snapshot` (default `:snapshot-p t`): a stream to `txn-log/in-progress/…`, a rename, older ones deleted | **no** | `graph.lisp:1781-1795`; `txn-log.lisp:57-92`; `backup.lisp:252-275` |
| `tx/log-*.vgl` | `close-store-log` → `close-commit-log`: fdatasync if anything is unflushed (`960-961`), then an ftruncate of the last segment (`966`, `326-341`) with no flush after it, then segments deleted (`969`) with no `tx/` fsync | records yes; the cut and the deletions no | `graph.lisp:1843`; `transactions.lisp:4637-4658`; `commit-log.lisp:950-969` |
| `tx/log-in-doubt` | Written with file and directory fsync when the close's flush fails. The close then still deletes `.dirty`; the next open refuses on the note | yes | `commit-log.lisp:416-434, 513-516`; `graph.lisp:1004-1006, 1841-1842` |
| `tx/<id>.txn`, `tx/replication-*.log` (older engine) | marked or deleted; the fd is closed with no flush | **no** | `graph.lisp:1836-1845`; `transactions.lisp:4051-4082, 3527-3534` |
| peer: `field-stamps.dat`, `node-origins.dat`, `conflicts.dat`, `rejections.dat` | `replace-peer-file`: temp then rename, no fsync. The first two then delete their `.log` | **no** | `graph.lisp:1859-1874`; `peer-merge.lisp:258-268, 277-293, 377-387, 695-703, 161-166`; `peer-streaming.lisp:2431-2439` |
| peer: `applied-ops/` three files | `close-lhash` | yes, the data | `graph.lisp:1875-1878` |
| peer: `lamport.dat`, `pull-cursor.dat`, `push-ack.dat`, `disclosed/*` | nothing at close; written at run time with no flush | **no** | `transactions.lisp:2733-2741, 2767-2775, 2842-2850`; `peer-disclosure.lisp:43-53` |
| peer: `pull-pending.dat` | deleted by the close when nothing was unflushed, before any of the files it vouches for is on the disk | deletion not flushed | `graph.lisp:1881-1882`; `transactions.lisp:2820-2828` |
| `.dirty` | `%delete-file`; no directory fsync. Kept, or put back with `%touch-file`, when `*unflushed-files*` is non-empty | **removal not flushed** | `graph.lisp:1636-1658` |
| the store directory | never fsynced on a disk store. The only directory fsyncs are `tx/`, a memory store's location, and a replaced store's parent | **no** | `commit-log.lisp:377, 434, 446, 464`; `memory-graph.lisp:1020`; `backup.lisp:769` |

Only a failed msync of a mapped file, or a peer saver that signalled, keeps the marker (`graph.lisp:1667-1672`, `1859-1864`, `1640-1647`).

##### 2c. Memory graph close

| Step | What reaches the disk | file:line |
|---|---|---|
| `close-graph :before` → `%write-memory-checkpoint` | The log is flushed (`1221-1222`). `graph.img.tmp` is written, fsynced, renamed, then the store directory fsynced (`1003-1020`). `pull-pending.dat`, older `.txn` files and imaged segments are deleted after that (`1228-1233`) | `memory-graph.lisp:1450-1462, 1204-1233` |
| No image is written | with `:snapshot-p nil`, a stopped store, `commit-not-durable`, or a Windows sharing violation; the marker is still removed | `memory-graph.lisp:1451-1462` |
| primary method | The root savers are no-ops without an indexes heap (`unique-constraint.lisp:1176`, `index.lisp:751`, `count-index.lisp:657`, `graph.lisp:105`). Segments close without a flush. The log is closed as above | `graph.lisp:1747-1765, 1823, 1843` |
| peer `:after` | The four peer files are rewritten without fsync, after the directory fsync of the image | `graph.lisp:1859-1874` |
| marker | deleted; no directory fsync follows | `graph.lisp:1650` |

Not flushed at a memory graph's clean close: `schema.dat`, `transaction-id.dat`, every `vseg-*.dat`, all peer files, the marker's removal.

##### 2d. Summary: what a clean close leaves not flushed

- **Sidecars written by temp and rename:** `schema.dat`, `views.dat`, the four root files. Neither the temp nor the directory is fsynced.
- **Written in place:** `transaction-id.dat`, `policy.dat`, `lamport.dat`, `pull-cursor.dat`, `push-ack.dat`.
- **Mapped, but closed without `save-p`:** every vector segment, including its clean flag.
- **Never flushed since make:** each `struct.dat`, and the directory entries of every file and subdirectory.
- **Deletions and cuts:** `.dirty`, `pull-pending.dat`, the peer `.log` files, pruned snapshots, retired log segments, the last log segment's truncation.
- **The store directory** of a disk store.

Flushed: the two allocator files, the two type-index files, the fifteen lhash data files, `applied-ops/`, `count-journal.dat` (all msync `MS_SYNC`), and the commit log's records (fdatasync).

---

#### Part 3 — whole-directory operations

Signatures:

- `(%copy-file-sparse source destination)`, `shadow-store.lisp:37`
- `(%copy-directory-tree source destination)`, `shadow-store.lisp:82`; ftype `(function (t t) t)` declared at `graph.lisp:1398`
- `(shadow-store graph &key (timeout 60))`, `shadow-store.lisp:245`
- `(open-shadow-graph shadow-location graph-name &key lease fast-load expected-vectors (buffer-pool-size nil))`, `shadow-store.lisp:346`
- `(swap-in-shadow graph shadow-location &key (timeout 60))`, `shadow-store.lisp:574`
- `(%swap-in-shadow-1 name location shadow-location clock progress)`, `shadow-store.lisp:520`
- `(abandon-shadow graph shadow-location)`, `311`; `(discard-shadow shadow-location)`, `665`
- `(restore-system clock epoch &key require-exact rebuild (timeout 60))`, `system-restore.lisp:814`
- `(migrate-graph name old-location new-location &key (package :graph-db) include-deleted-p (delete-snapshot-p t) renumber-p (snapshot-file …))`, `backup.lisp:414`
- `(compact-device graph)`, `peer-streaming.lisp:1829`; `(%replace-store location build)`, `backup.lisp:879`
- `(replay graph txn-dir package-name &key (check-integrity-p t))`, `txn-log.lisp:170`
- `(recreate-graph graph snapshot-file &key package-name)`, `transaction-restore.lisp:125`

**How the copy works.** `%copy-directory-tree` walks every subdirectory with `uiop:collect-sub*directories source t t` and copies every file of each (`shadow-store.lisp:112-120`). It has no exclusion list. `%copy-file-sparse` writes through Lisp streams (`54-79`): no fsync of any file or directory.

**Every caller of `%copy-directory-tree`:**

| Caller | file:line | Source store |
|---|---|---|
| `open-graph`, the migration's way back | `graph.lisp:1603` | closed at `1601` |
| `shadow-store` | `shadow-store.lisp:299` | closed at `286` |
| tests that fabricate a kill or copy a closed store | `tests/memory-log-tests.lisp:53, 547, 1191`; `tests/commit-feed-tests.lisp:646, 1504`; `tests/commit-plan-tests.lisp:1027, 1163`; `tests/detach-tests.lisp:1061`; `tests/store-files-tests.lisp:95` | `%ml-crash` copies an **open** store as "what a kill at this moment leaves" (`memory-log-tests.lisp:48-54`) |

`%copy-file-sparse` alone is also called at `backup.lisp:392` and `backup.lisp:558`.

| Operation | Directory entries copied, renamed or deleted | Store state | Commit-log record? | `checkpoints/` as written today |
|---|---|---|---|---|
| `shadow-store` (`shadow-store.lisp:245-309`) | Deletes a stale `<loc>-shadow/` (`297-298`). Copies the whole tree to `<loc>-shadow/` (`299`), `tx/` and `txn-log/` included | Quiesced (`283`), closed with a snapshot (`284-286`), reopened read-only (`300`) | none | **copied with the rest**, as is any leftover `<id>.tmp/` |
| `open-shadow-graph` (`346-459`) | Opens the shadow with `:shadow-p t`; writes `lease.dat`, unflushed (`454`, `322-334`) | shadow open, unregistered | With `:fast-load`, commits write no record (`431`; `transactions.lisp:4398-4402, 3054, 3097`). Otherwise into the shadow's own copied `tx/` | untouched |
| `swap-in-shadow` (`574-663`, `520-572`) | Renames live to `<live>-retired-<epoch>` (`546`), shadow to live (`547`). Deletes `lease.dat` (`557-559`). No fsync of the parent. System journal `:swap` (`560`) | Shadow closed (`461-475`, `634`); live quiesced and closed (`635-638`); new one opened (`561`) | none; the system journal only, unflushed | The live one's goes to the retired directory. The shadow's arrives at the live location unchanged |
| `discard-shadow` / `abandon-shadow` (`665-676`, `311-316`) | Deletes the whole `-shadow` tree (`backup.lisp:711-724`) | not open | none | deleted with it |
| `restore-system` → `%restore-one-store` (`system-restore.lisp:685-735`) | Renames live to `<live>-retired-<E>` (`709`), the retained generation to live (`713`). Journal `:retire-live`, `:restore` (`711, 715`). Manifest `restore-<E>.manifest` in the clock directory (`888`, `615-627`), `:supersede`, unflushed | Quiesced and closed (`677-683`, `706`); reopened (`720`) | none | Each generation's moves with its directory; the restored generation brings back whatever it held when retired |
| `restore-system` → `%rebuild-one-store` (`737-787`) | Renames live to retired (`765`); `make-graph` at the location (`776`); the caller's `rebuild` function | closed, then a new store | The rebuild's commits go to the new store's log | The old one goes to the retired directory; the new store has none |
| `prune-retired-generations` → `%delete-generation` (`249-260`, `262-287`) | Deletes a whole retired tree; journal `:retire` | not open | none | deleted with it |
| `repair-interrupted-swap` (`460-475`) | Renames a stranded retired directory back (`471`); journal `:swap-aborted` | not open | none | moves with it |
| `open-graph :if-migration-pending :migrate` (`graph.lisp:1584-1628`) | Copies the whole tree to `:migration-backup` (`1603`), then `migrations.sexp` is written `:in-progress` (`1609-1612`), so the copy does not hold that record. `migrate-store` (`1625`); cleared (`1626`) | Closed for the copy (`1601`), reopened (`1604`), open during the migration | The copy: none. The steps: whatever each step's `run` commits | **copied with the rest** |
| `migrate-graph` (`backup.lisp:414-566`) | Source opened with schema updates suppressed (`500-507`). A logical dump to a temp-directory file (`513`), refused if the file exists (`:if-exists :error`, `252`). Source closed (`514`). `make-graph` at the new location (`522-523`), `save-schema` (`533`), `recreate-graph` (`543`). Copied by name: the files of `+peer-sidecar-files+` and of `applied-ops/`, `disclosed/` (`362-400`, `544`), and `migrations.sexp` (`549-560`). On failure it deletes what it made, but the names found there before (`402-412`, `517-521`, `563-564`). Refuses identical locations (`479-483`), a destination that holds a store or a `.dirty` (`graph.lisp:906-910`), an unknown version (`backup.lisp:341-346`) | source open then closed; destination open on return | none for the replay (see `replay`) | **not carried**: nothing copies it; the source's stays |
| `compact-device`, on disk (`peer-streaming.lisp:1863-1890`; `backup.lisp:879-909`) | Closes (`1873`). `<dir>.replacement/replacement.dat` by temp and rename, no fsync (`640-647`, `895`). `migrate-graph` into `.replacement` (`1879-1880`); the mark persisted there (`1883`); unique indexes dropped, the sidecar deleted (`1886-1890`). Renames the store to `.replaced` (`904-905`) and `.replacement` to the store (`906-907`). Then the parent is fsynced (`769-771`) and `.replaced` deleted whole (`772`, `726-739`, `699-709`) | closed throughout; the caller reopens | none | the old one is deleted with `.replaced`; the new store has none |
| `compact-device`, in memory (`peer-streaming.lisp:1892-1903`) | Checkpoint (`1897`), close (`1898`). Deletes every `tx/log-*.vgl` (`1900`) and `tx/replication-*.log` (`1901-1903`). Nothing else in the directory is touched | closed | none; the log itself is deleted | **left in place**: a `checkpoints/` would keep copies from before the compaction, against the docstring's "None of those survive this" (`1832-1836`) |
| `replay` (`txn-log.lisp:170-188`) into an open store | Deletes the target's `migrations.sexp` (`171-175`). `recreate-graph` on the newest complete `snap-` file (`176-178`): batches applied with `apply-transaction` as `restore-transaction` (`transaction-restore.lisp:152-177`), then the mark is raised (`178-179`). Every view regenerated (`txn-log.lisp:180-184`) | Open. In `make-graph :replay-txn-dir` it runs before the manager and the log exist (`graph.lisp:660-662`, `695-704`) | **none**: `commit-log-append` is called only from a commit (`transactions.lisp:4437`) and a slave's apply (`transaction-streaming.lisp:738`) | untouched; a checkpoint taken before it does not hold what it wrote |
| `snapshot` / `backup` (`txn-log.lisp:26-93`; `backup.lisp:244-275`) | A logical dump to `txn-log/in-progress/<name>`, renamed to `txn-log/snap-<time>-<uuid>`; older complete ones deleted | Open, `txn-lock` held (`37`); also at every default close (`graph.lisp:1781-1795`) | none | not a directory copy |
| `transaction-restore.lisp` | Holds `recreate-graph` and the snapshot readers only; no directory operation | — | — | — |
| `%recover-store-replacement` at open or make (`backup.lisp:839-847`) | Finishes or undoes a cut replacement (Part 1, row 1) | before the store opens | none | moves or is deleted with its directory |

Two facts for the design's exclusion rule:

1. Among engine callers, only `shadow-store` and the migration's way back copy a store directory whole.
2. The test callers copy an open store to stand for a kill. Such a copy should hold `checkpoints/`, so the exclusion cannot go inside `%copy-directory-tree` unconditionally.

---

#### Part 4 — the system directory

The registries, the manifest and the occupancy file live in `*system-directory*` (`type-registry.lisp:311-325`, `store-registry.lisp:82-97`, `runtime-schema.lisp:24-30`, `type-occupancy.lisp:29-37`). The clock's files live in the clock's own `location` (`system-clock.lisp:36-43`).

| Writer (file:line) | File | How written | Flushed? | How often | A power loss after its value was used |
|---|---|---|---|---|---|
| `%write-clock-ceiling (clock value)`, `system-clock.lisp:45-60` | `system-clock.dat` | 8 octets rewritten in place (`:if-exists :overwrite`) | **no**: `finish-output`; the comment says "not FSYNC" (`57-58`) | At each clock open, ceiling plus one block (`97`). At each clock close, the exact counter (`109`). From `%clock-reserve` when the counter reaches the ceiling (`286-292`): once per block of 4,096 ids by default (`19`), or once for a whole lease (`323-331`) | A reopen starts at the older ceiling (`91-94`). Epochs and transaction ids from there up are issued again, up to a block or a whole lease. A store's attach raises the clock above its own mark and pull cursor (`transactions.lisp:3768-3777`). Ids held nowhere in an attached store's mark stay open to reissue: a shadow's leased range, and epochs consumed by `%retired-path-for` (`system-restore.lisp:670-675`) |
| `open-system-clock`, `system-clock.lisp:77-79` | `system-clock.lock` | created empty; held with flock | no | per clock open | nothing: it records nothing |
| `journal-append (clock kind &rest plist)`, `system-clock.lisp:128-160` | `system-journal.log` | one printed line appended through a stream kept open | **no**: `finish-output` (`159`) | Per lifecycle event. `:attach` at every open or make with a clock (`transactions.lisp:3778`). `:detach` (`5035`), `:swap` (`shadow-store.lisp:560`), `:retire` (`system-restore.lisp:257`), `:swap-aborted` (`472`), `:retire-live` (`711, 767`), `:restore` (`715, 780, 785`), `:retire-live-aborted` (`726`) | A rename or a lease that happened is not recorded. The restore plan reads the journal for a store's generations, and `%retired-path-for` reads it for names never to mint again (`system-restore.lisp:648-675`). A torn last line is tolerated and cut (`258-284`) |
| `%journal-truncate-to (clock file pos)`, `system-clock.lisp:210-238` | `system-journal.log` via `system-journal.tmp` | temp then rename | **no** | only when a torn tail is found (`280-282`) | the old file or the new one |
| `%registry-append (registry record)`, `type-registry.lisp:179-188` | `type-registry.log` | one line appended, the file opened per call | **no**: `finish-output` (`188`) | Once per new type in the system: `%registry-assign` (`190-203`) from `registry-intern` (`299-307`) and `assign-type-id` (`schema.lisp:157-167`). Once per adopted id: `%registry-adopt` (`205-225`) from an open's reconcile (`schema.lisp:953`) and from seeding (`type-seeding.lisp:162-163`) | The id is already in the store's `schema.dat` and in every node head of the type. The reloaded registry counts from the highest surviving record (`type-registry.lisp:171-173`), so the same id goes to another symbol, or the same symbol gets another id in another store. The next open of the first store adopts its id back if still free, else refuses (`schema.lisp:936-953`) |
| `with-registry-append-lock`, `type-registry.lisp:274-297` | `type-registry.log` | opened with `O_CREAT` for the flock; no content | no | per intern that misses | nothing |
| `store-registry-intern (name &optional registry)`, `store-registry.lisp:114-159` | `store-registry.log`; `store-registry.lock` created (`129-131`) | one line appended (`142-154`) | **no**: `finish-output` (`154`) | Once per new graph name in the system: at its first open or make (`graph-class.lisp:54-55`), or a shadow's (`graph.lisp:1202-1203`) | The 12-bit store tag is inside every node id the store minted (`store-registry.lisp:3-5`). After the loss the next new name gets the same tag (`77`), or this name another one. Ids then resolve to the wrong store or to none |
| `%note-edge-occupancy (name store)`, `type-occupancy.lisp:76-99` | `edge-occupancy.dat` | one line appended | **no**: `finish-output` (`97`); never signals | once per new (edge class, store) pair, from `instantiate-node-type` (`schema.lisp:1044-1045`) | A hint only (`type-occupancy.lisp:3-7`): a lost line costs a sweep, not a wrong answer. The design leaves it as it is |
| `%write-schema-manifest-record (plist)`, `runtime-schema.lisp:36-55` | `schema-manifest.dat` | one line appended | **no**: `finish-output` (`52`); never signals | Once per type whose row changed, at definition (`schema.lisp:765-766`) and when a store instantiates it (`1063`), through `%schema-manifest-append-if-changed` (`707-733`). Once per namespace row (`runtime-schema.lisp:57-67`, `184`) | `%materialize-schema` builds runtime-defined types from this file (`runtime-schema.lisp:600-640`). A lost row means that class is not built at the next start, and a store whose `schema.dat` names it is refused at open (`schema.lisp:881-895`, called at `graph.lisp:1098`). A source-defined type re-asserts its row at the next open |
| `%write-manifest (clock manifest)`, `system-restore.lisp:615-627` | `restore-<epoch>.manifest`, in the clock directory | whole file, `:supersede` | **no** | once per `restore-system` (`888`) | the report of a restore is lost; I found no engine reader that acts on it |

No other writer under `*system-directory*`. Its other mentions only read or guard: `edge.lisp:803`, `interface.lisp:27`, `gui/api.lisp:134-161`, `schema-tools.lisp:45, 421-423`, `schema.lisp:671-680`. There is no directory fsync anywhere for either directory, so the first creation of each file is not durable either.

Where the design's "next id above the mark" is today: `first-tx-id` (`transactions.lisp:3447-3460`) and `attach-to-system-clock` (`3768-3777`).

---

#### Not settled

1. **Does SBCL's `:if-exists :supersede` replace `.dirty` in place or through a new file?** That decides what "the marker is on the disk" needs. Read SBCL's `open`; the call sites are `graph.lisp:1173-1175` and `memory-graph.lisp:211-214`.
2. **Operating-system semantics, not readable from this repository.** Does `msync(MS_SYNC)` on Linux make a file's new length durable after `extend-mapped-file` (`mmap.lisp:266-286`, `posix.lisp:280-287`)? Does macOS `msync` or plain `fsync` reach the disk? The engine uses F_FULLFSYNC only in `%posix-fdatasync` (`posix.lisp:227-234`), not in `%map-flush` (`479-483`) or `%posix-fsync-file` / `-directory` (`163-180`).
3. **Can a typed scan before the marker grow a type-index file?** I confirmed two paths (Part 1, row 16b). I did not read `map-vertices` / `map-edges` (`vertex.lisp`, `edge.lisp`), which `regenerate-view` and the spatial rebuilds call, nor `resolve-node-type-ids`, for whether they hand `%ti-list` an id at or above capacity.
4. **Bodies I placed by call site only**, all after the marker and after mutated: `recover-transactions`, `replay-commit-log` (`transactions.lisp:4732`), `gc-heap` (`gc.lisp:152`), `rebuild-unique-indexes`, `install-secondary-indexes`, `install-unique-*`, `install-count-indexes`, `rebuild-count-indexes`, `retire-older-logs`. Which files each writes is the other reviewer's ground.
5. **`repair-cut-pull`** (`peer-streaming.lisp:2295`), run from a device's `start-replication` at the end of an open: not read.
6. **`detach-store`** (`transactions.lisp:4994`): I read only its lease, journal and close lines (`5015-5045`). Whether it renames or copies anything is not confirmed.
7. **`uiop:directory-files` and `uiop:subdirectories` on CCL, ECL and LispWorks.** Do they list dotfiles and follow directory links, so that `%copy-directory-tree` (`shadow-store.lisp:112-120`) copies the same set everywhere? `posix.lisp:394-397` says some implementations leave dotfiles out.
8. **A side finding to check.** Opening an existing `count-journal.dat` writes a zero at its last octet (`count-journal.lisp:89-90` → `mmap.lisp:204-210`). A recorded plan whose payload is exactly `*count-journal-capacity*` octets ends at that octet (`count-journal.lisp:27, 34-35, 200-201`), and `prepare-count-recovery` opens the journal before the replay reads the plan (`373-374`, `205-211`). I did not run it.
9. **Does a retired generation's directory get reopened by anything other than `%restore-one-store`?** That decides whether a `checkpoints/` inside one could be taken for the live store's. I read `system-restore.lisp:600-893` and `244-260` only, not `1-240` or `290-600`.

## Part 3: a device's replay after a lost pull

All paths are under the checkout's root. Nothing was run; every claim is from reading.

#### Verdict: it does not

The memory device's replay does stand the case, but only because its update apply is an upsert. The disk apply, which a restored disk device would run, signals `nonexistent-key-error` at `lhash-update` (`transactions.lisp:1207`), and the open fails at the same record every time. So "a memory device meets the same case today" is true and does not carry over to disk.

#### 1. How a device learns it lost a pull

**Memory device**
- The flag is `pull-pending.dat` (`transactions.lisp:2797-2798`). Nothing compares the cursor with the image.
- `note-peer-pull-pending` writes it (`transactions.lisp:2811-2818`), called by `with-pulled-writes` before its body (`peer-streaming.lisp:1257-1269`). That wraps all three pulled applies: shipped nodes (`1373-1381`), an authored op (`1424-1426`), a purge (`1766-1770`).
- Only a checkpoint takes it up, after the image is written, under the manager lock (`memory-graph.lisp:1213-1230`). An open's own checkpoint does not (`1225-1230`), nor does anything while `pull-damaged-p` is set (`transactions.lisp:2820-2827`).
- `pull-cursor.dat` is written per authored op (`peer-streaming.lisp:1429`) and at the barrier (`2020-2022`), so a kill leaves it ahead of the image (`transactions.lisp:2787-2790`).
- At open the replay comes first (`memory-graph.lisp:1303-1323`, floor = image position, `408-409`). Then `start-replication` (`1386`) finds the marker (`peer-streaming.lisp:2349-2351`) and runs `repair-cut-pull` (`2295-2320`):
  - it finishes a cut purge and rebuilds views, secondary, unique, count, spatial and vector structures from the nodes (`2308-2314`);
  - it touches `resync-needed.dat`, memory only (`2315-2316`);
  - it leaves the marker down (`2317-2320`).
- The cursor is not reset. `peer-sync` reads `resync-needed.dat` (`2273`) and makes each session `:purge-unshipped` (`2279`), which is a full resync (`2201`). The hub then ignores the manifest and ships the whole scope (`1075-1091`), with no authored stream (`919`). The file goes when a sync ends with nothing deferred (`2291-2292`).

**Disk device, killed mid-pull**
- Same marker and writers; a clean close that saved everything takes it up (`graph.lisp:1879-1882`).
- After a kill, `repair-cut-pull` does the same rebuilds, writes no `resync-needed.dat` (`peer-streaming.lisp:2315`) and leaves the cursor alone.
- The pulled nodes are still in the files, and the hub re-sends what the cursor has not passed: the cursor moves at the barrier (`1379-1380`, `2020-2022`), the manifest only on the ack (`1098-1113`).
- So no disk device today has its log and lacks pulled nodes. The disk replay has never met this case.

#### 2. What the replay does

The path is `replay-commit-log` (`transactions.lisp:4732-4749`) → `%replay-record` (`4703-4730`) → `apply-transaction` (`2131-2186`). The `.txn` twin is `%recover-transaction-file` (`4810-4838`).
- There is no handler on the way (disk open `graph.lisp:1298-1299`, guard only at `1508-1512`; memory `memory-graph.lisp:1303-1310`).
- For a peer's op, the stamps and the applied-op-id are written before the apply (`4726-4729`).
- Each record is deserialized just before its apply (`4715`), and that looks up the local old node (`2600-2606`).
- `tx-delete` is a `tx-update` with no apply method of its own (`1145`; methods at `1161`, `1190`, `memory-graph.lisp:1499`, `1527`).

**(a) Update, node absent**
- The old node keeps the writer's pointers (`2603-2606`).
- Memory (`memory-graph.lisp:1527-1539`): `mem-table-put`, an unconditional `setf gethash` (`57-60`). No signal, no log line.
  - The node is whole (the record carries all its data, `transactions.lisp:2386-2414`) and sits in the table but in no type index, since only a create adds there (`1516-1520`, `1569-1571`).
  - `lookup-vertex` finds it; a typed scan does not (`vertex.lisp:287-306`).
  - Index removes of absent entries are no-ops (`view-plan.lisp:238-246`, `149-161`; `mem-skip-list.lisp:111-131`; `unique-constraint.lisp:202-210`; `index.lisp:514-516`).
  - The open's rebuilds (`memory-graph.lisp:1366-1370`) and `repair-cut-pull`'s use typed scans (`views.lisp:432-442`, `edge.lisp:834-857`), so this ghost ends up in no view or index.
- Disk (`transactions.lisp:1190-1208`): it writes the new data block (`1201`) and an archive head holding the writer's stale pointers (`1205`, `745-757`). Then `lhash-update` signals `nonexistent-key-error` (`linear-hash.lisp:574`, `588`; logged and re-signalled `879-885`; `tests/linear-hash-tests.lisp:71`).
  - The mark is not advanced (`2178`), so the open fails again at the same record.
  - Two heap blocks leak per attempt; `gc-heap` comes after the replay (`graph.lisp:1310-1311`).

**(b) Delete, node absent**
- Memory: a tombstone goes into the table and no index. The releases are no-ops (`unique-constraint.lisp:790-792`, `index.lisp:695-697`, `transactions.lisp:1719-1720`, `segment.lisp:1049-1051`). Counts are released for a node never counted (`count-index.lisp:358-359`, `285-289`), then rebuilt (`memory-graph.lisp:1369`).
- Disk: the same `nonexistent-key-error`.

**(c) Edge create, end vertex absent**
- No apply step reads the ends, on either backend. The edge gets its type, vev and ve entries keyed by the absent id (`transactions.lisp:1161-1188`; `edge.lisp:183-217`; `memory-graph.lisp:1499-1521`, `1666-1673`).
- No signal; the result is a dangling edge, which builds expect (`edge.lisp:841-844`).
- An application's view map function runs at replay (`view-plan.lisp:80-83`) and may signal if it looks an end up.

**(d) Store's revision older than the record expects**
- There is no check: the new revision is the record's old one plus 1 (`transactions.lisp:1194-1195`; `memory-graph.lisp:1531`). Disk takes the local pointers (`2603-2606`), so the chain stays sound. It is a whole-node overwrite.
- Views, unique, ordered and spatial indexes drop the record's old values, not the store's. An entry of the store's older value stays (`view-plan.lisp:296-298`; `unique-constraint.lisp:784-787`; `index.lisp:689-692`; `transactions.lisp:1713-1715`).
- In memory `repair-cut-pull` rebuilds them. On disk that runs only if `pull-pending.dat` is among the opened files (`peer-streaming.lisp:2350`); a plain open after a kill rebuilds spatial and counts only (`graph.lisp:1352-1360`).

**A precedent in the code:** `reconcile-slave-write` turns an update of an absent node into a create and drops a delete of one, for a filtered slave only (`transactions.lisp:2094-2106`, `2153-2155`).

#### 3. After the replay and the full resync

**Is the op still delivered?** Yes, if its id is above the push-ack.
- The feed is the log: the push reads peer-op records above `push-ack.dat` (`peer-streaming.lisp:1799-1805`, `870-897`, `2134-2142`).
- The device's log keeps everything above min(mark, push-ack) (`transactions.lisp:4573-4574`; `memory-graph.lisp:411-413`).

**Where the push cursor is and which way it moves**
- `push-ack.dat` is in the store's directory (`transactions.lisp:2838-2850`), written on the hub's ack (`peer-streaming.lisp:2155-2156`).
- A memory kill does not move it.
- A restore moves it backwards, never forwards: a checkpoint holds every file but `tx/`, `txn-log/`, `checkpoints/` and `.dirty` (design lines 168-170).
- The device then streams those ops again, and the hub drops them by op-id (`1555-1556`) and acks the highest seq (`1656`, `1681`, `1691`).
- Records between the older ack and the checkpoint id may be gone from the log; the read simply starts where the log does (`commit-log.lisp:872-912`).

**Does the full sync overwrite or merge?**
- A shipped node with an unpushed edit that is present locally is not applied but deferred (`1363-1368`). The barrier then acknowledges nothing and purges nothing (`2017-2030`). The push follows (`2243`), the hub merges per field (`1525-1536`), and the next session ships the result.
- A shipped node without one overwrites the local copy as an update, after `add-node-to-indexes` (`1248-1255`), and its stamps are dropped (`1377-1378`). That call is what puts (a)'s ghost back in the type index.
- Unshipped nodes without an unpushed op are purged (`1786-1797`, an untyped table scan that finds ghosts and tombstones, `vertex.lisp:229-233`; `2027-2030`).

#### 4. Tests

None makes an own op on a node that only a lost pull brought.
- `a-pull-stays-pending-after-a-kill` (`tests/memory-log-tests.lisp:311-329`): pull, then an independent own create, then a kill.
- `an-older-device-s-pull-stays-pending-after-a-kill` (`1152-1173`): the same for an older store.
- `a-memory-device-that-lost-its-pull-resyncs-in-full` (`tests/peer-cut-pull-tests.lisp:156-176`) and `a-deferred-recovery-sync-keeps-asking-for-a-full-one` (`233-255`): a lost hub edit and the marker, no own op.
- `tests/peer-replication/device.lisp:229-258`: a real pair, lost pull then full resync with purge, no own op.
- `a-peer-s-last-op-is-applied-again-at-an-open` (`tests/peer-feed-tests.lisp:173-192`): replays an own op over a node that is present.

#### 5. Other state a restore rolls back

All of these are in the store's directory, so a checkpoint holds them. After a memory device's kill today none of them is behind the nodes; they are level or ahead. Rollback is a new direction.

| State | File | Today, after a memory kill | After a rollback |
|---|---|---|---|
| Lamport counter | `lamport.dat`, written on each advance (`transactions.lisp:2867-2880`) | Never behind | **Not healed**: neither replay path raises it from a record's lamport (`4703-4730`, `4810-4838`). Its only callers are `peer-streaming.lisp:1433`, `1587`, `1621`, `1989` and `transactions.lisp:2951`. The next own op can be stamped at or below a replayed one (`2938-2943`) and lose to it at the hub's merge. Applies to a hub too. |
| Field stamps | `field-stamps.dat` and `.log` (`peer-merge.lisp:96-100`, `218-237`) | Ahead; the resync drops stamps of shipped nodes (`peer-streaming.lisp:1377-1378`) and purged ones (`1742`) | The replay puts own ops' stamps back (`transactions.lisp:4726-4727`) |
| Node origins | `node-origins.dat` and `.log` (`peer-merge.lisp:339-405`) | Ahead, harmless | Set once, never overwritten (`345`). (a)'s ghost is given the device's own origin by the replayed update (`unique-constraint.lisp:751`, `733-744`). It matters only for `:origin`-scoped unique slots, until a purge (`peer-streaming.lisp:1741`). |
| Applied op-ids | `applied-ops/` (`memory-graph.lisp:290-294`; `graph.lisp:1892-1906`) | Ahead; state shipping ignores op-ids (`peer-streaming.lisp:1389-1393`) | Own ops are recorded again by the replay (`transactions.lisp:4728-4729`), and a hub's re-homed ops likewise |
| Conflicts, rejections | `conflicts.dat` (`peer-merge.lisp:599-613`, `664-666`), `rejections.dat` (`peer-streaming.lisp:2427-2460`) | Kept | Records since the checkpoint are lost. A rejection comes back if the push-ack rolled back too (idempotent, `2450-2460`); a conflict surfaced by a lost pull does not. |
| Pull cursor | `pull-cursor.dat` | Ahead; this is why the full resync exists | Level with the files. The next id is drawn above max(mark, cursor) (`transactions.lisp:3455-3458`). |
| Push cursor | `push-ack.dat` | Unmoved | Backwards; tolerated, see 3 |
| Device registry (hub) | No file: the application's table, with manifest and cursors in RAM (`peer-streaming.lisp:717-756`; `graph.lisp:1228`). On disk only `disclosed/<origin>.dat`, written before nodes go out (`peer-disclosure.lisp:43-63`, `89-108`). | Kept | **Not tolerated**: a node shipped since the checkpoint falls off the list, and purges come from that list alone (`peer-streaming.lisp:1095-1096`), so its later scope exit sends no purge. |

#### The test that would decide it

Use `tests/peer-vector-tests.lisp`'s device on disk (`with-pv-device`, line 39).

1. `(pv-ship g (gen-id) (pv-data "pulled" 0.5 0.5))`.
2. An own update of that node in `with-transaction` (copy, set `title`, `save`, as `%ml-rename`, `tests/memory-log-tests.lisp:59-63`).
3. `(graph-db::apply-peer-purge g (list id))`: takes the node out of the files with no record, standing in for the restored files.
4. `(close-graph g :snapshot-p nil)`, then `(leave-last-commit-to-replay g)` (`tests/suite.lisp:157-173`).
5. `(pv-open #'open-graph dir)`.

Expected from this reading: the open signals `graph-db::nonexistent-key-error`. Twins: a delete in step 2, and a `pv-cites` edge to the pulled node, which should open with a dangling edge.

The memory twin is `a-pull-stays-pending-after-a-kill` with the own create replaced by the same update, then `%ml-crash` and `pcd-memory-device` with `open-memory-graph`. Expected:
- the open returns;
- `(lookup-vertex pulled)` has the new title;
- `%ml-titles` lacks it;
- `pcd-op-count` is 1 (`tests/peer-compact-tests.lisp:125-131`);
- `(pv-ship g pulled ...)` afterwards brings it back into `%ml-titles`.

