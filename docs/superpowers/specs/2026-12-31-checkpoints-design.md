# Checkpoints, and the open after a power loss

GH #10082; the tracker is #10085. The second of three designs: the
first is the log (`2026-12-24-durable-commit-log-design.md`, called
"the log's design" here), the third is what a reader sees while a
commit is applied (#10083). Designed 2026-12-31 with Kevin. The
decisions in section 1 are his; the choices in section 13 are mine,
for him to confirm or change. A reviewer read it as its builder would
and checked its claims against the code; what that changed is on
#10082. Approved by Kevin on 2026-12-31 with section 13's choices as
written. Section 16 is what the audits of unit 0 changed afterwards.

## 0. The problem

The log's design puts the record of every commit on disk before the
commit returns. It does not make the store survive a power loss:

- **The store's files can be torn.** The heap, the hash tables and the
  indexes are mapped files written in place. The system writes their
  pages when it likes, in any order. After a killed process they are
  whole, because the system still has the pages. After a power loss any
  of them can be part old and part new, and no replay of commit records
  mends a torn allocator block or a hash table cut in a split.
- **An open cannot tell the two apart.** `.dirty` says only that the
  store was open.
- **A store whose log is in doubt stays shut** (the log's design,
  section 5): nothing opens it but a backup.
- **A clean close does not put everything on the disk.** It flushes
  the mapped tables, but not a vector segment
  (`close-vector-segment`), not the files that are written and not
  mapped (the schema, the views, the roots, the mark, a peer's
  files), and not the marker's own removal. A power loss in the half
  minute after a close can leave a store that looks closed and is not
  whole.
- **The system directory is not flushed either.** The clock's ceiling
  and the registries' lines survive a killed process and not a power
  loss (`%write-clock-ceiling` says so). Ids can then be issued twice.

So today a power loss is answered from the last backup, without what
came after it.

## 1. Decided

By Kevin:

1. **The mapped store stays. After a power loss a store is restored
   from its last whole checkpoint, and the log is replayed from
   there** (2026-12-24, #10051).
2. **A checkpoint is a copy of all the store's files, taken with
   commits held** (2026-12-31, #10082), from the numbers of section 3.
3. **Commits may wait a few minutes while a checkpoint is taken, and a
   store may take a few minutes to come back after a power loss**
   (2026-12-31; his words: "A few minutes is fine").

## 2. What a caller can rely on

Once a store has a whole checkpoint:

- **After a power loss, an open that was told to recover gives the
  store with every commit that returned at `:strict` or `:flushed`**,
  each whole, in order, none missing before another. A `:relaxed`
  commit of the last few milliseconds can be gone (the log's design,
  section 2). Nothing else is lost and nothing is torn.
- **The same open brings back a store whose log was in doubt**, with
  what its log holds. A commit that signalled `commit-not-durable` may
  be gone.
- **The open says what it did**: that the files were not trusted, the
  checkpoint it restored, and how many records it replayed.
- **A killed process costs what it does now.** No checkpoint is
  restored; the open replays what is above the mark.
- **While a checkpoint is taken, writers wait and readers do not.**
- **A checkpoint never looks whole when it is not**, and one that
  could not be finished leaves the one before it in place.

A store gets its first checkpoint a minute after the first open that
finds none (section 5). Until it is whole the store is where every
store is today, with one difference: an open that sees that the
machine went down refuses, and says so, where today it goes on with
files that may be torn (section 6).

## 3. What was measured

`spike/checkpoint-shapes.lisp` and `spike/checkpoint-copy-bench.py` on
the local branch `spike-checkpoint-10082`; the tables are on #10082.

**The production host** (2026-12-31, load 0.9, the stores open; ext4
on a RAID-1 pair of 7,200 rpm disks, write cache protected): six
stores hold 55.5 GiB of data in files listed as 123 GiB. One holds
47.0 GiB, the others 0 to 3.5 GiB. Of the largest, 4 GiB were copied
with the holes left out in 8.8 s (467 MiB a second), the copy was
flushed in 20.2 s (203 MiB a second), and read back from memory at
5 GiB a second.

**The development host** (a shared virtual disk, busy), a store of
500,000 nodes, 381 MiB of data:

| | seconds |
|---|---|
| copy the open store's files, commits held | 0.60 |
| flush the copy | 7.97 |
| copy back, and flush | 0.55, 8.98 |
| `snapshot`, the dump of every node | 41.5 |
| `replay` of that dump into a new store | 100.7 |

So:

- **The copy goes at the rate memory is copied**, and only its flush
  at the disk's. The flush can come after commits go on.
- **Commits would wait about 100 s for the largest store** and under
  8 s for each of the others. If the system slows the copy to the
  disk's rate once tens of GiB are waiting to be written, 4 minutes.
- **A dump costs 24 to 83 us a node to take and 83 to 200 us a node to
  come back from** (the lower figures are the production host's, for
  small nodes: `gate-5.3.0-ab-5.3.0-linux-xeon-1-839d5f0.report`).

Not measured: a copy of the whole 47 GiB; a read of a checkpoint from
a disk that has just started, which is what a restore does; how many
records a second a replay applies; anything on macOS or Windows.

## 4. Approaches

| | A. Copy all the files | B. Copy the pages that changed | C. A second copy fed from the log |
|---|---|---|---|
| Writers wait | the copy's time | seconds | not at all |
| What can go wrong unseen | nothing: the copy is the files | a page the engine did not note | any change without a log record |
| Work | least | A, and noting every write | most: each commit applied twice |

**A was chosen** (section 1). It meets the limits Kevin gave, and it is
the only one where the checkpoint cannot differ from the store. Its
weak point is that the wait grows with the store, 2 to 5 s a GiB.

- **B can be added to A later**: the layout and the way back are the
  same.
- **On a file system that can clone a file** (XFS, btrfs, APFS; not
  ext4) A's copy can be a clone, in under a second, with nothing else
  changed. Not in this design.
- **Not chosen: C.** Schema changes, new indexes and a device's pulls
  have no log record, and one image cannot hold two instances of one
  store.
- **Not chosen: a dump of the nodes** as the checkpoint. Tens of
  minutes to rebuild the largest store, and a dump holds none of a
  peer's tables.
- **Not open to this store: a dump from a forked child**, as Redis
  takes it. A fork does not freeze a shared file mapping.

How others do it (looked up 2026-12-31):

- **MongoDB's mapped engine (MMAPv1)** was backed up as A is taken:
  `db.fsyncLock()` flushes and blocks writes "to ensure that the data
  files are safe to copy" with `cp` or `tar`, since files copied
  while writes are in progress "reflect an inconsistent state". Its
  lock may block reads too, which the gate of section 5 does not.
  (mongodb.com/docs/manual/reference/method/db.fsyncLock, and the
  v3.0 manual's "Back Up with Filesystem Snapshots".)
- **Redis** forks, and the child writes the dump from memory that
  copy-on-write freezes (redis.io, "Redis persistence"). A shared
  file mapping stays shared across a fork (`mmap(2)`), so a child of
  this engine would see every later write.
- **PostgreSQL** copies while writes go on and mends the copy from
  page images in its log (from memory; not chosen, #10051).

## 5. A checkpoint

**Where.** `checkpoints/<id, 16 hex digits>/` in the store's
directory, where the id is the highest transaction id the copy holds.
While it is written it is `<id>.tmp/`. A directory without `.tmp` is
whole.

**What it holds.** Every file of the store's directory but these:
`tx/` (the log), `txn-log/` (the dumps), `checkpoints/`, `.dirty`. So
`transaction-id.dat` is in it, and is the id.

**The steps:**

| | Step | A failure, a kill or a power loss here leaves |
|---|---|---|
| 1 | Refuse a store that has stopped or whose log is in doubt. Ask for room: the octets the store's files hold, and a tenth more | nothing |
| 2 | Close the writers' gate (below) and wait for the writers that are past it | nothing |
| 3 | Flush the log, at every level: no checkpoint may hold a commit that a power loss takes from the log | nothing |
| 4 | Read the mark. Copy the files to `<id>.tmp/`, holes left out, through the system's own cache | a `.tmp` directory, which an open deletes |
| 5 | Open the gate | the same |
| 6 | Flush each copied file and each directory of the copy | the same |
| 7 | Rename `<id>.tmp` to `<id>`; flush `checkpoints/` | the same, or the new checkpoint whole |
| 8 | Delete the checkpoints before it. The log may now let go of what is at or below the id (section 7) | an older checkpoint, which the next one deletes |

- **A checkpoint that fails** deletes its `.tmp`, opens the gate and
  signals; the store goes on, with the checkpoint it had.
- **One is kept.** While the next is written there are two, so a store
  needs room for twice its data beside itself.
- **The room is asked of the system.** `%disk-room` answers on Windows
  alone today; it gets its Linux and macOS twin (`statvfs`).
- **`checkpoints/` is left out wherever a store's directory is copied
  whole**: a shadow, a migration's way back, a replacement
  (`%copy-directory-tree`'s callers).

**A memory graph.** Its image is its checkpoint already: flushed,
renamed, with its position (the log's design, section 8). What that
design left is its other files: the schema, a peer's files and the
vector segments are not flushed, and a segment is written in place.
So `checkpoint-memory-graph` also copies those files to
`checkpoints/<position>/`, in the same hold of the manager lock as the
image, by steps 4 and 6 to 8 above. Its open takes them from there
when section 6 says the files are not trusted. A memory graph has no
gate: its checkpoint holds the manager lock now, and still does.

**The writers' gate.** A checkpoint must find the files as a kill at
that moment would leave them, since the open of a restored checkpoint
is the open after a kill (section 6). So nothing may write a store's
files while they are copied.

- **The gate is not the manager lock.** Beginning a transaction takes
  that lock, so holding it would stop readers for the copy's time. The
  gate stops writers only: a commit before its append, a slave's
  apply, a device's pull, and every other writer of the files.
- **The rule:** a write to a file that a checkpoint holds is made past
  the gate, or the file is replaced whole by a rename.
- **A tripwire for the tests:** with a switch on, a write to a mapped
  file of a store whose gate is closed signals. The suites run with it
  on. It is off otherwise: the mapped writes are the engine's hottest
  path.
- A commit that waits at the gate waits inside its time limit, and is
  refused by it as it would be by a long wait for the lock.

**When.** `checkpoint-graph` takes one and returns its id. A store
also takes one by itself, from a thread of its own:

- **the first**, a minute after an open that finds none, so that a
  store which lives for seconds, as a test's does, never pays;
- **the next**, when the log above the last passes a size or an age
  (section 13 has the defaults).

A store opened with `:checkpoints nil` takes none by itself. A
consumer that wants the wait at a quiet hour calls `checkpoint-graph`
then; that starts the size and the age again.

**A checkpoint that is not followed.** The log is kept above the last
checkpoint (section 7), so a store that takes no newer one would fill
its disk: no room for the copy, or `:checkpoints nil` and no call.
When the log above a checkpoint is four times the size that starts
one, the store warns, deletes that checkpoint, and lets its log go as
a store without one does.

## 6. The open

**Whether the files are trusted.** `.dirty` gets the boot's identity
(`boot-identity`, which the count journal already uses, #521). An
open decides before it maps anything:

| It finds | It means | The open |
|---|---|---|
| no marker | closed cleanly | as now |
| a marker of this boot | a killed process | as now: `:if-not-closed` decides, and the replay is above the mark |
| a marker of another boot, or no identity to compare | the machine went down | does not trust the files |
| `tx/log-in-doubt` | a flush of the log failed: the files may be ahead of the log | does not trust the files |
| `checkpoints/restoring` | a restore was cut | goes on with it |
| a marker without an identity, from an older engine | not known | as a killed process (section 13) |

**A store without a marker has to be whole**, and today it need not
be (section 0). So a close flushes every file of the store that a
checkpoint holds, mapped or not, and the directory, and only then
takes the marker away.

**Not closed by this design:** a kill in the moment between a flush
of the log that failed and the note that says so (#10082's first
comment, point 2). The open after it sees a marker of this boot and
trusts the files, which may be ahead of the log. "The mark is above
the log's last record" does not tell it: a device's pull, a store put
back from a dump, `compact-device` and a shadow's load all raise the
mark without a record. Closing it needs the store to note what it
logged apart from what it applied; it is left, and named in the
manual.

**When the files are not trusted:**

- Without `:if-not-closed :recover` the open refuses as now, and its
  condition says which of the rows it found.
- With it, and a whole checkpoint whose id the log reaches back to
  (the log starts at or below the id): the restore below.
- With it, and no such checkpoint: `no-whole-checkpoint-error`. Its
  restart `trust-files` goes on as after a killed process, which is
  what an open after a power loss does today without saying so.
- **A store whose log is in doubt has no such restart.** Without a
  checkpoint it refuses as now (`log-behind-data-error`): going on
  would leave files that are ahead of the log, and readers that are
  never sent those commits.

**The restore:**

| | Step |
|---|---|
| 0 | Refuse if the files were changed outside the log since the checkpoint (section 8) |
| 1 | Write `checkpoints/restoring` with the checkpoint's id; flush it |
| 2 | Delete the store's files that a checkpoint holds |
| 3 | Copy the checkpoint's files in; flush each, and the directory |
| 4 | Delete `tx/log-in-doubt` if it is there, then `restoring`; flush. Write `.dirty` for this boot |
| 5 | Go on as the open after a kill: replay the log above the mark, and what else such an open does (the heap's collection, the counts' scan, a spatial index rebuilt) |
| 6 | A device: section 10 |

- The checkpoint is copied, not moved: a store always has a whole one.
- A power loss in steps 1 to 4 leaves `restoring`, and the next open
  starts at step 2. A kill in step 5 leaves a marker of this boot, and
  the next open goes on with the replay; a power loss there restores
  again.
- The log is never restored and never cut by this: it is the record.
- After step 5 the store is at its log's end, and its files are in
  the system's cache alone until the next checkpoint. Another power
  loss restores the same checkpoint again.
- The files that were not trusted are deleted, not kept.

## 7. The log

- **A store with a whole checkpoint keeps every segment that holds a
  record above the checkpoint's id.** `log-retire-floor` takes the
  lower of that and what it gives now.
- **A store without one lets go as now.**
- So the log grows between checkpoints, and the size that starts a
  checkpoint bounds it and the replay.
- **No checkpoint record is written to the log.** The log's design
  kept a record kind for one; the directory's name carries the id.
- **A checkpoint that is not followed is given up** before its log
  fills the disk (section 5).
- **An older engine that opens the store** ignores `checkpoints/` and
  lets go of segments below its mark. A restore then finds a log that
  starts above the checkpoint's id, and refuses (section 6).

## 8. Changes that have no log record

A restore brings back the files as they were at the checkpoint, and
the replay brings back what the log has. What changed a store's files
since, without a log record, is not brought back:

- a schema change, a view or an index made or dropped, a store
  migration, `gc-heap`;
- a commit that writes no record: a device's pull, a shadow's load
  with the log set aside, a store put back from a dump;
- files put in place whole: a shadow swapped in, `compact-device`'s
  replacement, `restore-system`, a migration's way back. The
  checkpoint the store had is then of other files, and is deleted
  with the swap.

**The count.** A store counts such changes in two places: in a file
among those a checkpoint holds, and in `tx/`, which no restore
touches. A change raises the one in `tx/` first, flushed, then makes
its change past the gate, then raises the other. A restore compares
the checkpoint's count with the one in `tx/`: equal, and nothing was
changed outside the log since the checkpoint. An open after a kill
sets the file's count to `tx/`'s, since a kill loses nothing.

Each such change is one of three kinds, and the plan's first task
sorts every one:

1. **The open does it again**, from what the program declares or from
   what the other side holds. A declared index that a store lacks is
   built by its open now. It does not count.
2. **It ends with a checkpoint**, and is not reported done before
   that checkpoint is whole. It counts, for a power loss before then.
3. **It counts, and no more.** A restore from a checkpoint with a
   lower count refuses, and says so, with a restart for the caller
   who knows that the change can be made again.

Nothing is of a fourth kind: a change that a restore loses unseen.

## 9. The system directory

Every write there is flushed before what it records is used: the
clock's ceiling (one flush for each block of 4,096 ids), a line of the
type registry or the store registry, the clock's journal, the schema
manifest. Each is rare. The edge-occupancy file is a hint and stays
as it is. An open draws the next id above its mark and its pull
cursor, and raises the clock above them (`transactions.lisp`); after
a restore's replay the mark is at the log's end, so no id of the log
is issued again. A test says so.

## 10. Roles

- **A master, a hub:** the log is what its readers are sent, and it is
  not restored. A restored store is at its log's end, so no reader is
  ahead of it.
- **A slave:** its applies are in its own log. It replays them and
  asks its master for what is above.
- **A device:** its own ops are in its log; what it pulled since the
  checkpoint is not. So it is marked for a full sync
  (`resync-needed.dat`), as a memory device that lost a pull is now
  (#573). The replay may meet one of the device's own ops on a node
  that only a lost pull brought. The audit and a test showed that a
  device on disk did not stand it (section 16, point 16), and Kevin
  decided the way on 2027-01-01 (#10121): the replay of a device's
  log reconciles, an update of a node that is not there becoming a
  create and a delete of one being dropped, and the full sync mends
  the rest. Built in unit 4
  (`docs/superpowers/plans/2027-01-01-checkpoints-4-device-restore.md`).
- **A plain store in a peer's directory**, and each role opened in
  another: by the rules of #10115, unchanged.

## 11. Dumps and backups

- **A dump says what it reaches**: `snapshot`'s header gets the mark
  as it was when the dump was taken.
- **A whole checkpoint never changes**, so a backup can copy it while
  the store runs. With the log's segments above its id it restores to
  the last flushed commit. A function that keeps a checkpoint from
  being deleted while it is copied away is not in this design.

## 12. Goals, and what this is not

**Goals:** section 2.

**Not in this design:**

- Replaying a log onto a restored dump, or to a chosen moment.
- Copying only the pages that changed; cloning files (section 4).
- What a reader sees during an apply (#10083).
- A power loss that the disk lies about: a drive that reports a flush
  it has not done.

**What would make it a failure though it works:**

- a checkpoint that looks whole and is not;
- a restore that loses a commit that returned, and does not say so;
- an open that goes on with files it has reason not to trust, and
  does not say so;
- a commit rate that is lower when no checkpoint is being taken.

## 13. Choices to check

Mine, for Kevin to confirm or change. The first four change the most.

1. **A restore copies the checkpoint**, so one always exists (section
   6). For the largest production store that is a read and a write of
   47 GiB on one pair of disks: my estimate is 8 minutes, not
   measured, and the open after a kill that follows (the replay, the
   heap's collection, the counts) is not measured either. That is
   above "a few minutes". Moving the checkpoint into place would take
   no time and leave the store without one until the next.
2. **A device's restore** rests on what a memory device does after a
   lost pull, which has yet to be read (section 10).
3. **Without a checkpoint an open that sees a power loss refuses**,
   where today it goes on (section 6). That changes what `open-graph`
   answers, so the callers' audit comes before the code. A first look
   (2026-12-31, every branch of the consumers checked out on the
   development host): three pass `:recover` where a service starts.
   After a power loss before a store's first checkpoint, such a
   service would not start until someone chose `trust-files` or a
   backup.
4. **The first checkpoint comes a minute after the first open that
   finds none** (section 5). At the upgrade the largest production
   store then holds its writers for the copy's time, a minute after
   its service starts.
5. **Readers go on during a checkpoint**; a gate stops writers only
   (section 5). I told him "commits wait"; holding the manager lock
   would have stopped every transaction's start as well.
6. **Checkpoints are in the store's directory, and one is kept.** The
   largest production store then needs 47 GiB more, and 94 GiB while
   one is written; its volume had 6.3 TiB free on 2026-12-24
   (#10051).
7. **A store takes the next by itself** when the log above its last
   is 256 MiB or 24 hours old, and a consumer sets the hour by
   calling `checkpoint-graph`. The size is a guess until the replay's
   rate is measured.
8. **A checkpoint that is not followed is given up** when its log is
   four times that size, with a warning (section 5): the store goes
   on without one sooner than it fills its disk.
9. **The restore is the open's own work under `:if-not-closed
   :recover`**, not a call of its own.
10. **The files that were not trusted are deleted.**
11. **An older engine's marker, without an identity, counts as a
    killed process.** It can be met once, at the first open after the
    upgrade.
12. **A change without a log record that the open cannot do again is
    counted, and a restore from before it refuses** (section 8). One
    that ends with a checkpoint holds the largest store's writers for
    the copy's time.
13. **A close flushes every file before it takes the marker away**
    (section 6). A close gets slower by those flushes; not measured.
14. **A memory graph's other files are copied at its checkpoint**
    (section 5).
15. **The moment between a failed flush and its note stays open**
    (section 6).
16. **The system directory's writes are flushed** (section 9).

## 14. Tests

- **A power loss cannot be made by a test.** It is made up: the
  store's directory is copied at a moment; its files are then damaged
  (ranges zeroed, a file cut short, a file put back from an older
  copy), the marker is given another boot's identity (`boot-identity`
  is swapped, as the count journal's tests do), and the open's result
  is compared with what the log says the store holds.
- **A model-based test** (#10085's layer): commits, checkpoints, kills
  and made-up power losses in a random order against a model of the
  store, on disk and in memory.
- **Each step of section 5 and section 6 cut**: a kill and a power
  loss after each, and the open after it.
- **Each row of section 6's table**, and each role and backend of
  section 10: plain, master, slave, hub, device; on disk and in
  memory; the real pairs in `tests/replication-runs.sh`.
- **A power loss after a clean close**: each file a checkpoint holds
  put back as it was before the session, with no marker; and the same
  for the system directory's files.
- **Each kind of section 8**: a change that the open does again, one
  that ends with a checkpoint cut before it, and one that a restore
  refuses for.
- **The tripwire** on in every suite, and a stress run with
  checkpoints taken under every kind of write.
- **TLA+:** `Commit.tla` gets the checkpoint, a power loss that also
  scrambles the files, and the restore. The rule: after any fault and
  an open, the store holds the commits of the log on the disk, and
  those alone.
- **Rates:** commits a second with no checkpoint running, before and
  after, by turns, on the production host and a second machine; the
  wait and the restore for the whole largest store there.
- **Windows:** the copy reads files that are mapped; run by hand
  (`tests/windows.sh`).

## 15. Order of work

Left to the plan, with this as a start:

0. The audits: `open-graph`'s callers (choice 3); every writer of a
   store's files outside a commit or without a record, for the gate
   and for section 8; a memory device's replay after a lost pull
   (choice 2).
1. The close's flushes, and the system directory's. The boot's
   identity in the marker, the table of section 6, and the refusal.
   No restore yet.
2. The gate, the checkpoint, the log's floor, a memory graph's other
   files.
3. The restore, and the count of section 8.
4. A device's restore.
5. The store's own thread and its defaults; the rates; the manual,
   the architecture figures, the CHANGELOG.

No release says that a store survives a power loss before unit 5.

## 16. What the audits changed (2026-12-31)

Unit 0's audits are whole in
`../notes/2026-12-31-checkpoints-audits.md`; the callers' audit is a
comment on #10082. Each point below is my reading of them, and binds
the plan of the unit it names. The ones marked **for Kevin** change
what section 2 promises or what section 10 left open.

**Unit 1 (the close, the marker, the system directory):**

1. **An open writes before its marker today.** `schema.dat` is
   rewritten by every open, each vector segment's header is stamped,
   and a store whose declarations changed while it was closed has its
   views, its spatial index and its segments rebuilt, all before
   `.dirty`. So the marker is written, and flushed with its directory,
   before the first of those, and a make writes it first of all.
2. **A clean close flushes the mapped tables and the log alone.** The
   close flushes every file a checkpoint holds by walking the
   directory, not from a list of writers: a list would miss the next
   file someone adds.
3. **A dump is flushed too** (`snapshot`'s file, before its rename).
   The design left `txn-log/` out; a consumer that restores from dumps
   after a power loss reads the newest one.
4. **The refusal of section 6 is switched on in unit 5**, with the
   store's own checkpoints. Until then an open that sees a power loss
   under `:recover` warns and goes on as today (the callers' audit).
5. **The engine's own report tells the operator to delete `.dirty`.**
   After a power loss that vouches for files nobody checked; the
   report for that case says so instead.

**Unit 2 (the gate, the checkpoint):**

6. **The gate closes before `plan-writes`, not before the append.** A
   commit writes the store's files before its log record: a declared
   index's first map and its root file, a vector segment's growth, a
   peer's Lamport counter and conflicts.
7. **A file replaced by a rename is not safe by that alone.** The root
   files (`views.dat`, the four index root files) hold addresses into
   `indexes.dat`; one renamed in during the copy can name a root the
   copied `indexes.dat` lacks. Section 5's rule becomes: every write
   to a held file is made past the gate.
8. **For Kevin: a read that has to write waits at the gate.** Two
   reads write today: a scan that asks the type index for a type id
   past its file's capacity extends the file, and a count lookup
   rebuilds stale counts. Section 2 says readers do not wait; those
   two do, for the copy's time, and no other read does.
9. **The tripwire sits lower than `set-byte`.** `serialize-uint64` on
   a mapped file, the B+ tree's page copy, the hash table's journal
   copy and the growth of a mapped file all pass the three generic
   writes by.
10. **About twenty writers hold no lock a commit takes** (the notes,
    Part 1, list 2): `gc-heap`, the compactions, the batched segment
    rebuild, schema and view saves, a peer's cursors and its lists.
    Each gets the gate by hand, and the tripwire is how a missed one
    is found.
11. **`%copy-directory-tree` gets the exclusion as an argument.** Its
    two engine callers leave `checkpoints/` out; the tests that copy
    an open store to stand for a kill want it copied.
12. **A memory device's `compact-device` deletes `checkpoints/`**: it
    promises that nothing from before it survives.

**Unit 3 (the restore, the count):**

13. **The replay raises a peer's Lamport counter** from each record it
    applies. Today no replay does, and a restored counter can be below
    ops that are in the log.
14. **A file that says what the other side holds is not restored**: a
    hub's `disclosed/`. It joins `tx/` among what a checkpoint leaves
    out, and its writes are flushed. A hub restored without it would
    never purge what it shipped since the checkpoint.
15. **To sort into section 8's kinds, beyond its list:** a type a
    store adopts from another store's declaration at its first node
    (`schema.dat` changes and the open does not redo it; a replayed
    node of that type would not decode); `replay` on an open store
    (no lock and no record today); `conflicts.dat` and
    `rejections.dat`; `delete-view`, `reset-vector-segment`, a
    migration's record, `policy.dat`.

**Unit 4 (a device), for Kevin:**

16. **A device on disk does not stand the replay of its own op on a
    node that only a lost pull brought**: the update's apply signals,
    and every open fails at the same record. A memory device stands it
    because its apply is a plain put. Section 10's "a memory device
    meets the same case today" does not carry over. The ways I see: the
    replay of a restored device reconciles as a filtered slave's apply
    does (an update of an absent node becomes a create, a delete of
    one is dropped) and the full sync mends the rest; a pull becomes a
    change of kind 3; or a pull gets a log record. To be decided with
    the test's result before unit 4.

**Found on the way, with issues of their own:** opening a count
journal writes a zero at its last octet; a path's flush on macOS is a
plain `fsync`, not `F_FULLFSYNC`.
