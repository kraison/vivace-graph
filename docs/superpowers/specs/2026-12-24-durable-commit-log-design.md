# One log for a store, flushed before a commit returns

GH #10051 (the audit this came out of), #10056 (the lock). Designed
2026-12-24 with Kevin; the decisions in section 1 are his, with their
dates on #10051. Approved by him on 2026-12-24 with the choices of
section 14; the tracker is #10085. The model of 2026-12-25 changed
sections 4 and 5 in six places, listed in section 14 for him to
confirm, and the feed's model of 2026-12-26 sections 4 and 7 (section
14, points 11 and 12). The memory graph's model of 2026-12-29 wrote out
section 8 (section 14, point 13, which he confirmed on 2026-12-29), and
the model of the retirement that day section 17 (section 14, point 14,
which he confirmed with the plan on 2026-12-30). Of the units of
section 15 the lock, the log's writer, the feed, the memory graph's
journal and the retirement with the image's stamp are built; the
numbers come from a throwaway prototype (section 3).

This is the first of three designs. The second is checkpoints and
recovery after a power loss; the third is what a reader can see while
a commit is applied. Section 12 says what this one leaves to them.

## 0. The problem

A commit has a file of its own. It is written under a temporary name,
renamed to `<id>.txn` under the manager lock (the commit point),
applied, and deleted after the lock is released. A master or a peer
appends the same octets to `tx/replication-<id>.log` as well. Nothing
on that path is flushed to disk.

- **A power loss can take back a commit that returned.** A killed
  process cannot: the kernel still has the pages.
- **The files themselves are a source of defects.** An older file
  left behind is replayed over newer commits (#10027, #10029); a
  checkpoint deletes a live commit's file (#10034); a slave keeps a
  second copy (#10035); a memory graph clears its files in the wrong
  order (#10037); on Windows the delete is 6 of a commit's 8 ms
  (#10026). Earlier: #422, #537, #555, #556.
- **The three directory operations are a third of a small commit**,
  and one of them, the rename, is done under the manager lock.
- **Commits get slower as writers are added** (#10056): threads sleep
  on the manager lock, and run cold when they wake.

## 1. Decided

By Kevin on 2026-12-24:

1. **A commit survives a power loss**, not only a killed process.
2. **The memory-mapped store stays.** After a power loss a store is
   restored from its last whole checkpoint, and the log is replayed
   from there. Not chosen: page-level logging; a copy-on-write store.
3. **A commit is flushed before it returns, by default**, with an
   explicit opt-out for a store or for one transaction.
4. **The flush comes after the manager lock**, so that one flush can
   cover several commits. The strict shape, flush under the lock and
   before the apply, is offered as a store setting and as an option to
   `with-transaction`.
5. **The production host's disk decides**; Linux first, macOS second,
   Windows last.
6. **#10042 comes to `experiment` before this is built**, ahead of
   the rest of the Windows port: both rewrite `%commit`, the replay,
   the slave's apply and the pulls.

## 2. What a caller can rely on

A commit has one of three levels. A store has a default, `:flushed`
unless it was opened with another; `with-transaction` takes
`:durability` to choose for one transaction.

| Level | When `commit` returns | Another thread can read it | A power loss can lose it |
|---|---|---|---|
| `:strict` | its record is on disk, then it was applied | only once it is on disk | no |
| `:flushed` (default) | it was applied, and its record is on disk | from the apply: about 0.15 ms before it is on disk, on the production host | not once `commit` has returned |
| `:relaxed` | it was applied | from the apply | yes: the commits of the last few milliseconds (`*log-flush-interval*`, 5 ms) |

- **At every level a commit takes effect whole or not at all**, and a
  killed process loses nothing that was appended. The levels differ
  only in what a power loss can take.
- **A power loss never leaves part of a commit, and never a commit
  without the ones before it**: the log is cut at its first record
  that is not whole, and everything after that is dropped.
- **Nothing leaves the process before it is on disk.** A slave or a
  device is sent a record only once it is flushed, at every level.
- **A `:strict` commit also flushes every commit before it.**

**Until the second design is built, a power loss is answered as it
is today: from the last backup, without what came after it.** This
design puts the record of every commit on disk; nothing yet replays
those records onto a backup, and a snapshot does not say which record
it reaches. The store's own files can be torn by a power loss, as
now. So no release says that a store survives a power loss before
both designs are in it (section 14).

## 3. What was measured

A throwaway prototype of the commit path (`spike-durable-commit`,
local; no recovery), run on the production host: 32 cores, idle; an
ext4 volume on a RAID-1 pair behind a controller whose write cache is
protected by a capacitor pack. A plain graph; each writer edits one
node of its own; 8,000 commits a run; rounds agree within 5%. All the
tables are on #10051 and #10056.

A flush there takes 0.12 ms (99th centile 0.28 ms), and 16 threads get
30,000 flushed appends a second on one file.

Commits a second:

| writers | the engine now | now, lock tried before a sleep | one log, no flush | flush under the lock | flush after the lock |
|---|---|---|---|---|---|
| 1 | 4,423 | 4,296 | 9,190 | 3,903 | 3,750 |
| 4 | 3,474 | 6,438 | 9,853 | 3,983 | 7,740 |
| 16 | 1,532 | 5,681 | 8,067 | 3,087 | 6,296 |

The last three columns have the lock tried before a sleep.

- A lone writer gives up 12% to 15% for a flushed commit.
- With 4 writers the default level is 2.2 times today's rate, with 16
  writers 4.1 times. `:strict` is 1.15 and 2.0 times; `:relaxed` 2.8
  and 5.3 times, and 2.1 times for a lone writer.
- On the development host (a shared virtual disk, busy) a flush takes
  0.6 ms with a tail to 20 ms, and on a Windows laptop's SSD 2.8 ms.
  There a lone writer's flushed commit is slower than today's by more.

Not measured: more writers than free cores; a flush that takes
milliseconds (the pack failed); any workload but one small edit.

## 4. The log

**One append-only log for each store**, in `tx/`, in segments:
`log-<number, 16 hex digits>.vgl`. The number only orders the segments:
one above the highest id the log held when the segment was made, or one
above the last segment's number, whichever is higher (as built; the
segment a stopped log writes holds ids below its number). It replaces the `.txn` files and
the `replication-*.log` files: it is the record a replay reads, a
memory graph's journal, and the feed a slave or a device is sent.

A record:

| Octets | |
|---|---|
| 8 | length of what follows |
| 4 | CRC-32C of what follows |
| 1 | kind: a transaction; a peer's op; later, a checkpoint's mark |
| 8 | transaction id |
| n | the body: the header and the writes as they are sent now; for a peer's op, then the op's identity packet and the op's field stamps (#10041), as its `.txn` file had them |

- The body's packets are today's, octet for octet, so what goes over
  the wire does not change, and neither does `*peer-protocol-version*`.
  The stamps are not sent, as now.
- **A peer's op has a kind of its own**, and its identity comes after
  the writes (changed 2026-12-26, section 14, point 11). The identity
  is drawn under the lock, so with it in front the whole body would be
  summed there. And a store can hold records that are no ops: a device
  that was compacted, a store that was plain before. The feed sends a
  peer's ops and nothing else.
- **A new segment** begins when the last is 64 MiB, and at each open.
  The directory is flushed when one is made. **Its header says where
  the segment before it ends**, and nothing beyond that is read there.
- **Reading stops at the first record that is not whole** (short, or
  its CRC wrong) in the last segment, and the segment is cut there. In
  an earlier segment, before the end its successor names, that is
  damage: the open refuses, and names it.
- **An open flushes the log it found**, after the cut and before the
  new segment, the replay and the feed. A killed process leaves records
  that were never flushed; a later flush is of the new segment only,
  and would leave a commit on the disk without the ones before it.
- **Segments are retired in the background**, never by a commit: one
  whose last id is at or below the applied-through mark (section 6;
  for a memory graph, its image's position, section 8), below what
  every slave and device that is being served has had, beyond a size
  that is kept for those that are away, and below the last checkpoint
  once there are checkpoints (section 17 has the rules; as first
  written: "below what every connected or registered slave and device
  has had"). Before unit 5 a log that feeds keeps every segment; a
  store with no slave keeps one segment.

## 5. The commit

The steps are those of the atomic-commit design
(`2026-12-24-atomic-commit-design.md` on `windows-port`, section 3),
with the file's steps replaced:

| | Step | Was |
|---|---|---|
| 1 | Serialize, outside the lock | the same, and a temp file written |
| 2 | — | settle an older unmarked file |
| 3 to 6 | validate, plan, room, hold off | the same |
| 7 | **Append the record**: one write to the open log. The commit takes effect here. `:strict`: flush now | rename the file; append to the replication log |
| 8 | write what was planned | the same |
| 9 | **Advance the applied-through mark**; release the lock | mark the file |
| 10 | `:flushed`: wait until the log is flushed past this record. Hooks | delete the file |

- **An append that fails** truncates the log back to where the record
  began, **flushes that**, and the commit is refused. Without the
  flush a power loss can bring back a record the system had already
  written, of a commit that was refused. If the truncate fails, the
  record may be whole or not, so the store stops, and the commit
  signals `commit-not-durable`: the next open applies it if it is
  whole, and cuts it off if not. If the flush of the cut fails, that
  is a flush that fails.
- **The flush** (step 10) is shared: the first thread that needs one
  flushes up to what is appended by then, and every thread whose
  record that covers returns with it. A thread waits only while
  another is flushing. **A flush counts up to the end of the last
  record that was appended whole when it began**: not to the size of
  the file, which can hold a record whose append failed, and not to
  what is appended when it ends.
- **`:relaxed`** skips step 10. A thread of the store flushes every
  `*log-flush-interval*`, when something is unflushed.
- **A flush that fails stops the store**, at once and for every
  thread waiting on it. It is not tried again on that descriptor: the
  kernel may have dropped the pages and will then report success.
  This is one more cause for #10045, with a step of its own, because
  those commits are applied, and the mark is past them:
  - **The octets of every record stay in memory until it is flushed.**
  - **The store first says on the disk that its log is in doubt**
    (`tx/log-in-doubt`), then writes the unflushed records to a new
    segment and flushes that, and takes the note away. Then the log
    has them, and the store recovers as in the other design.
  - If that fails too, or the process ends before it, the note stays
    and the store stays shut, through a restart too: an open refuses
    it and says that its log may be behind its data. Its slaves and
    devices have to be synced whole once it is back, and a checkpoint
    (the second design) is what restores it.
  - **A commit that was waiting for that flush signals
    `commit-not-durable`**: whether it stands is not known until the
    store is open again. That is a third outcome beside "nothing
    happened" and "done". Only a failure of the log gives it: this
    one, or a record that cannot be cut off again.
- **The call that flushes:** `fdatasync` on Linux; `fcntl
  F_FULLFSYNC` on macOS, where `fsync` does not reach the disk;
  `FlushFileBuffers` on Windows.

## 6. The applied-through mark, and the replay

`transaction-id.dat` holds the highest id that was applied whole,
written at the end of each apply, as now. It becomes the one thing a
replay goes by:

- **An open replays the records above the mark, in order, and nothing
  else.** At most one of them, the first, can have been applied in
  part. That is the replay a commit's plan must be safe for (#10043,
  #10039).
- **An older record can never be replayed over a newer one**, which
  is what #10027, #10029, #10035 and #10037 each are in the files.
- The mark is not flushed. After a power loss it and the store's
  files are not trusted at all: that is the second design.
- **A memory graph has no such mark**: what it applied is gone with
  the process. It replays every record above its image's position
  (section 8).

## 7. The feed

- **A master or a hub sends from its log**, through a second
  descriptor, up to the flushed position and no further. A log whose
  flush failed does not move that position: what it wrote again is
  sent after the next open.
- **A hub's pull ships the store's state as well as the log.** Before
  it answers one, it flushes the log up to that pull's frontier, at
  every level. **An op it re-homes is flushed before the device is
  told that it was taken**, on a `:relaxed` store too.
  That flush is the only one a push waits for: a re-home's commit
  waits for none of its own unless the hub is `:strict`, and its
  hooks run before it is on the disk (#10098, 2026-12-28: with a
  flush for each op a push was 13 to 20% slower than before the log
  on the production host; with one for the push it is 34 to 47%
  faster than that there, and four to five times faster on an NVMe
  whose flush takes a millisecond; `docs/perf-baselines.md`).
- **A slave appends what it receives to its own log**, applies, and
  advances its mark. A `:strict` slave flushes each record before it
  applies it. At the other levels the log's thread flushes within
  `*log-flush-interval*`: no caller waits for a slave's record, and a
  wait for each would hold a slave to 700 records a second on an
  ordinary SSD (section 3's flush times), below what its master
  commits. It asks its master for what follows its mark, as now: after
  the replay of its open that is its log's last id.
- **A slave whose apply fails takes nothing more** until it is opened
  again, as a store whose commit was not applied whole (section 14,
  point 10): the next record's apply would put the mark past it.
- **A device** pushes from its log above its push-ack, as now from
  its feed, and only what is flushed: it flushes before it pushes.
  What it pulls is applied without a record, as now.
- **A store that an older engine wrote** keeps its
  `replication-*.log` files, and the feed reads them first, for a
  slave or a device still behind them (section 9).

## 8. A memory graph

Its journal is the same log. A checkpoint writes the image with the
log position it holds, and an open replays every record above that
position: the position in the image is read and kept, which it is not
today. The segments below it are then retired like any others. Nothing
clears files in an order any more.

Written out on 2026-12-29 with its model (`docs/tla/README.md` has the
case that fails without each of the first four):

- **The position is the highest id applied** when the image is written,
  with the manager lock held: the field both image formats have had all
  along (`highest-tx-id`). The format does not change.
- **An open applies the records above the image's position**, not
  above the mark. A memory graph does keep the mark's file, and after
  a kill it names commits that the process took with it.
- **A checkpoint flushes the log before it writes the image**, at every
  level. Without that an image can hold a commit that a power loss
  takes from the log: the store has it, and its hub is never sent it.
- **An open puts the mark at the image's position at least.** The mark
  is what the next id is drawn above, and it is not flushed.
- **Segments go by the image that is on the disk**, never by what the
  session applied: a close without its checkpoint (`:snapshot-p nil`)
  retires nothing. A checkpoint begins a new segment, so the ones
  before it can go at once and an open after it reads no old record. A
  peer's segments stay, as on disk, until unit 5.
- **A store that has stopped writes no image**: its close leaves the
  image and the log as they are, and the next open applies the record
  that was not applied whole. The model does not need this (a replay
  over part of a commit is the replay a plan is made safe for); it
  keeps an image from ever holding part of a commit.
- **The three levels**, as on disk, `:flushed` unless
  `make-memory-graph` or `open-memory-graph` is given another.
- **A store that an older engine wrote** has `.txn` files in place of a
  log. Those above its image's position are replayed first, once; the
  next checkpoint deletes them. Its replication logs stay and are read
  first, as on disk (section 9).
- **The image says when a view was set aside** (#10046, not built):
  found by the model, noted there.

Until the second design a memory graph is no more said to survive a
power loss than a store on disk: its schema, its peer files and its
vector segments are not flushed.

## 9. A store written by an older engine

At its first open by this engine:

1. Leftover `.txn` files are settled as the old engine's open does,
   once.
2. The `replication-*.log` files are kept and read as they are, for a
   slave or a device that is still behind them. New records go to the
   new log. They are retired by the same rule as segments.
3. **The store is stamped so that an older engine refuses it.** A
   released engine reads only the storage version in `heap.dat`, so
   that is what changes: the new engine opens version 3, does steps 1
   and 2, and writes the new version there. No data is rewritten, and
   `migrate-graph` is not needed. A memory graph has no `heap.dat`:
   its image gets the stamp, and the plan's first task is to find what
   an older engine does with such an image, and to make it refuse
   (found, and written out in section 17).

There is no way back but a snapshot and `replay`. By this project's
versioning a change of the storage version is a major release.

## 10. The manager lock (#10056)

Built first, as a unit of its own, since the grouping in section 5
depends on commits leaving the lock quickly:

- **A thread tries the manager lock for a bounded while before it
  sleeps on it**, on SBCL only until it is measured on the others.
- **At most two threads try at a time** (changed while building, on a
  measurement): the others sleep. With every waiter trying, 16 writers
  on a machine with no free core were a fifth slower than with the
  plain lock; with two trying they are faster at every width tried.
  The lock's own waiters do not show a machine's other load, so "only
  when a core is free" could not be built as first written. Where
  every writer does have a core, all of them trying is 2.4 times
  faster again; Kevin, 2026-12-24: two now, and a lock that finds its
  own limit soon (#10063).

A transaction still takes the lock to begin, and so waits twice.
The lock is what keeps it from beginning inside another's apply and
seeing half of it; beginning without the lock belongs to the third
design. The numbers of section 3 were measured with both waits. A
commit path where one thread applies a queue of waiting commits would
do more, and is not designed here.

## 11. Tests

1. **A kill at every step** of section 5, of a child process, for
   each level, on disk and in memory, for a plain store, a master, a
   slave, a hub and a device. After each: every read path against a
   plain model, and the log against the store.
2. **The log cut at every octet of its last three records**, and one
   octet changed in each: the open stops at the first record that is
   not whole and drops the rest; a damaged earlier segment refuses.
3. **A power loss, as far as this design goes:** the log cut back to
   its flushed position at any moment. The record of every `:strict`
   and `:flushed` commit that returned is in it, whole and in order,
   and nothing was sent to a slave or a device that is not.
4. **A flush that fails**: the store stops, the records are written
   to a new segment, and it opens again with every applied commit in
   its log; the waiting commits signal `commit-not-durable`. With the
   new segment failing too: it stays stopped and says why. **An
   append that fails**, with and without its truncate.
5. **Nothing is sent before it is flushed**: a slave beside a master
   whose flush is held.
6. **An older engine's store**, with `.txn` files left and a slave
   behind its replication logs.
7. **The numbers of section 3 as a baseline** on the production host,
   and a test that 16 writers that do not conflict are not slower than
   one.
8. **TLA+:** `Commit.tla` with the log's append, the flushed
   position and the applied-through mark in place of the file's name
   and mark; a new fault, a power loss that drops the unflushed tail.
   The rules of the other design, and: a commit that returned at
   `:strict` or `:flushed` is in the log after any fault.

## 12. Not in this design

- **Checkpoints, and the open after a power loss** (the boot's
  identity in `.dirty`; restoring the store's files): the second
  design. Until then section 2's last paragraph holds.
- **What a reader sees during an apply**, and closing the 0.15 ms of
  the default level for readers in the process: the third.
- **A queue of commits applied by one thread.**
- **#10042 to #10046**, the atomic-commit design: this one changes
  its steps 1, 2, 7, 9 and 10 and no other.
- **The moment a commit's id is drawn.** #10043 draws it after the
  application's functions have run, and keeps read pins at or below it
  until the commit is stored (#10059). The log's append takes the id as
  that design hands it over, and keeps that rule.

## 13. Approaches not chosen

- **Flush under the lock for everyone.** Half the rate with several
  writers (section 3). Kept as `:strict`.
- **Hide a commit from readers until it is flushed.** What PostgreSQL
  and MySQL do. It needs every reader to read a snapshot, and the
  views and indexes to have more than one state: the third design.
- **Keep the files and flush each.** A flush of the file and of its
  directory for every commit, and all the defects of section 0.
- **Keep the kernel from writing a page before its record is
  flushed**, as MongoDB's MMAPv1 did with a private mapping. It
  doubles the memory in use for changed pages, and is not needed when
  a power loss is answered from a checkpoint.

## 14. Choices to check

Mine, for Kevin to confirm or change:

1. The upgrade is in place and one-way (section 9).
2. `:relaxed` may lose 5 ms of commits; the interval is a variable.
3. Segments of 64 MiB; a store with no slave keeps one.
4. The lock is tried first on SBCL only, until measured elsewhere.
6. A failed flush gives a waiting commit a third outcome,
   `commit-not-durable` (section 5).
9. (2026-12-25, from the model; `docs/tla/README.md` has the case
   that fails without each.) The cut after a failed append is flushed
   before the commit is refused. A cut that fails gives
   `commit-not-durable`, where section 5 said that the commit counts
   as made: its record may not be whole. A flush counts up to what was
   appended whole when it began. An open flushes the log it found. A
   segment's header says where the one before it ends. A store whose
   flush failed says so in a file, so that it stays shut through a
   restart.
10. (2026-12-25, from the review of unit 2.) A commit whose record is
    in the log and whose apply fails stops the store, in unit 2
    already: with the replay by the mark, a later commit would put the
    mark past it and no open would finish it. #10045 still has the
    answer "done" for that commit and the recovery without a close.
11. (2026-12-26, with the feed's model and plan, unit 3;
    `docs/tla/README.md` has the cases.) From the model: a slave whose
    apply fails takes nothing more until it is opened again. The others
    come from reading the code for the plan: a peer's op has a record
    kind of its own, with the identity after the writes; a slave waits
    for no flush but a `:strict` one; a device flushes before it
    pushes; the feed of a log in doubt stays at the flushed position;
    an older store's replication logs are read from unit 3 on, not
    from unit 5; a master and a peer retire no segment until unit 5.
12. (2026-12-27, from building unit 3 and its review.) A store that
    has fed says so in its files (`tx/log-feeds`), so that an open in
    another role retires none of its segments. A slave's apply records
    its count plan, as a commit's does: its log is replayed now. An op
    that a hub re-homes has a record though it writes nothing. A store
    that has stopped ships nothing and takes nothing from a device. A
    commit whose thread leaves before the wait for its flush is flushed
    soon. `open-graph` takes a slave's filter, since its replay applies
    records.
13. (2026-12-29, with the memory graph's model and plan, unit 4;
    confirmed by Kevin that day.)
    Section 8's points. From the model: the open goes by the image's
    position, the checkpoint flushes the log first, the open raises
    the mark to the image's position, and segments go by the image on
    the disk. Mine, beside it: a checkpoint begins a segment; a stopped
    store writes no image; a memory graph is `:flushed` by default,
    like a store on disk; an older store's `.txn` files are replayed
    above the image's position and go at the next checkpoint; and the
    stamp that makes an older engine refuse a memory graph stays in
    unit 5, where section 9 has it: between the two units an older
    engine that opens a memory graph after a kill of this one reads
    the image and not the log.
14. (2026-12-29, with the retirement's model and plan, unit 5.)
    Section 17's points. From the model: a log that feeds goes no
    further than what a connected slave has, where "was sent" leaves a
    slave behind when its connection ends; a slave below the log's
    start is refused, where it was sent the rest with a gap; where the
    log starts is on the disk before anything goes, and an open finds
    it. Mine, beside it: the size kept for readers that are away
    (`*log-keep-size*`, 256 MiB, for a hub) in place of readers that
    keep the log while they are away, so a registered device that is
    away keeps nothing beyond it; a master keeps every segment unless
    it is given a size, until a slave can be made from a copy of its
    master (#10099); a device behind the log's start is sent its
    whole scope by itself, and its manifest is then what it
    acknowledges; a device's own log goes by its push-ack; the
    log's start is read from the oldest segment's header, with no file
    of its own; the master says it in its handshake, in a key an older
    slave ignores; a store that has fed and is opened in another role
    still retires nothing; and the stamp on a memory graph's image:
    the native format's first octets and a version of its own on both
    formats, an image at the make, and one written again at the first
    open of an older engine's store.
7. The storage version changes, stamped in place: a major release
   (section 9).
8. No release claims that a store survives a power loss until the
   second design is in it too (section 2).
5. (Changed 2026-12-24.) #10027, #10034 and #10035 come to
   `experiment` with #10042 after all: it is built on #10027's mark in
   the log file, and the review of that unit fixed the other two. The
   log then replaces what they fixed.

## 15. Order of work

1. The lock (#10056): try before a sleep.
2. The log's writer and reader, the three levels and the shared
   flush, for a plain store on disk. The replay by the mark.
3. The feed from the log: master and slave, hub and device.
4. The memory graph's journal.
5. The upgrade, and the retirement of segments.
6. The baseline on the production host; the manual; the figures in
   `docs/architecture.md`.

Each with its TLA+ rule and its kill tests before the next.

## 16. Room ahead (#10090, 2026-12-28)

**A flush of a file that grows also commits the filesystem's journal**,
since the file's new length is metadata. As first built the log grew
with every record, and a lone writer's commit on the production host
fell from 4,161 a second before the log to 3,384. So the segment that
is appended to is given its octets before the records reach them: its
*room*, zeros after its last record. A flush then has only the
records to write.

Measured with a prototype (`spike-room-ahead-10090`, local), by turns
with the log as built, three rounds, commits a second for 1 / 4 / 16
writers at `:flushed`:

| | as built | zeros ahead | `posix_fallocate` | before the log |
|---|---|---|---|---|
| `linux-xeon-1` | 3,384 / 5,370 / 1,966 | 5,496 / 7,240 / 1,955 | 4,582 / 6,107 / 2,269 | 4,161 / 5,384 / 2,680 |
| `linux-i7-1` | 586 / 1,882 / 5,618 | 1,197 / 4,760 / 4,749 | 1,352 / 3,964 / 5,846 | 5,004 / 6,591 / 5,235 |
| `linux-xen-1` | 196 / 491 / 697 | 1,635 / 2,248 / 1,486 | 983 / 1,233 / 1,077 | 1,938 / 2,432 / 2,097 |

A flush of a file that grows took 0.13 ms on `linux-xeon-1` and 1.4 ms
on `linux-i7-1`; of one with its room, 0.03 ms and 0.6 ms. #10090 has
`:strict`, the rounds and the spread; `docs/perf-baselines.md` has the
log as it was then built, and the room as built against it on the
three machines (its entry for #10090): 5,305 / 7,195 / 1,915 on
`linux-xeon-1`.

As built:

- **Zeros, not `posix_fallocate`.** The blocks `fallocate` gives are
  unwritten, and the first write into each changes metadata again: the
  same median flush, the slow twentieth of a file that grows, and
  fewer commits than zeros for one and four writers on `linux-xeon-1`
  and for every count on `linux-xen-1`. PostgreSQL
  fills a new WAL segment with zeros (`wal_init_zero`), and RocksDB's
  manual says of `fallocate` that it does not spare the metadata
  write in a flush.
- **The append makes the room, and flushes nothing for it.** An
  append whose record would pass the room first writes zeros from
  where the record will end to a boundary ahead (`%give-room`), then
  its record: no octet of a record is written twice, however large it
  is. The commit's own flush carries the zeros and the new length,
  once; the flushes after it find no metadata to commit. No thread
  makes room ahead of need.
- **The room doubles from 64 KiB to steps of 1 MiB**
  (`*log-room-first*`, `*log-room-step*`): twice the records' end, at
  most a step past it, never less than the record needs, as a multiple
  of 64 KiB. A store's first commit writes 64 KiB, a long log a
  mebibyte for about every 2,600 commits of the benchmark's size.
- **A segment that is no longer appended to is its records.** A roll
  cuts the old segment's room off, and so does a close. An open
  already cut the last segment at its first record that is not whole,
  which takes a killed process's room with it. Four cases leave a
  segment its room. A log that has stopped is not cut at its close:
  the open reads what is whole in its last segment. The segment whose
  flush failed keeps its room when the unflushed records are written
  to a new one. A cut that fails, at a roll or a close, is logged and
  no more. And a kill between the making of a new segment and the cut
  of the old one leaves the old one, which is no longer the last, as
  it was. Nothing reads any of them by its length: an earlier segment
  is read up to the end its successor names, and the last one is cut
  by the next open.
- **A reader stops at the room.** A record's length is at least 13
  octets and its id is above the one before it; the room's are 0. A
  reader beside the writer (`map-commit-log`) bounds itself by the
  file's size as before, and finds no record there.
- **A record that cannot be written takes the room with it**: the cut
  back to where it began (section 5) cuts the zeros too, and the next
  append makes them again. Zeros that cannot be written refuse the
  commit in the same way.
- **A full disk refuses a commit up to a step sooner.**
- **No segment is used again**, as PostgreSQL does with its old ones:
  a retired segment is deleted as before.
- **The same code on Windows**, where room gained and lost nothing
  (#10090, 2026-12-25).
- **No rule of `docs/tla/Commit.tla` goes by a file's length**, so the
  model is as it was.

## 17. Retiring segments, and the stamp on an image (#10080, 2026-12-29)

Written out with its model (`docs/tla/README.md` has the case that
fails without each rule). Until this unit a log that feeds keeps every
segment, and an open reads them all through.

**What may go.** A segment that is not the last, the oldest first,
when all of these hold:

1. **It holds nothing above what the store's files hold**: the
   applied-through mark, or a memory graph's image on the disk
   (section 8). As built.
2. **Every reader the store is serving has had it**: a slave that is
   connected, by the last id it was sent; a pull that is being
   answered, by its cursor. And **a device's own log holds nothing
   above its push-ack**: what the hub has acknowledged, which the
   device keeps in a file. A device's op that the hub has not taken
   is in no other place that is sent.
3. **For a master and a hub, the segments kept hold at least a set
   size at or below that id** (`:log-keep-size`, octets; `nil` keeps
   every segment, as before this unit). That is what a slave or a
   device that is away comes back to. It also covers what a
   connection held when it ended: a slave says what it has only when
   it connects, and after that the master knows what it sent, not
   what arrived. **A hub's is `*log-keep-size*`, 256 MiB, unless it
   is given one. A master's is `nil` unless it is given one**: a
   slave that is behind has no way back yet (below).

By role: a plain store and a slave, by 1 alone, as built. A master and
a hub, by 1, 2 and 3. A device, by 1 and its push-ack. A memory graph
has its image's position for 1, and its checkpoint begins a segment as
built. **An older engine's `replication-*.log` files** are the log's
oldest part and go first, by the same rule. **A store that has fed and
is opened in a role that does not feed retires nothing**: the note
`tx/log-feeds` stays, and such an open does not know the store's
readers. An older engine wrote no note: its store has fed when one of
those files holds something. It made an empty one at every open of any
store, which says nothing (#10114).

**When.** Never by a commit. The log's own thread is asked to look
when a segment is begun, when a session ends or reads on into another
segment, and after a memory graph's checkpoint; an open and a close
retire as built.

**Where the log starts, and who is behind.** A segment's number is one
above the highest id the log held when it was made, so the header of
the oldest segment kept says what went before it: *the log starts
above* that number less one, or above the id before its first record,
whichever is lower (a segment that a stopped log wrote holds ids below
its number). That header was written and flushed when its segment was
made, before anything older could go, and an open finds it: it is the
note of the model. The first segment of a store that already has a
mark gets the number after the mark; with an older engine's
replication logs, the log starts above the id before their first.

- **A slave below the log's start is refused.** Nothing makes a
  slave from a copy of its master at a known place in the log yet: a
  snapshot records no position, and a slave made from one
  (`make-graph :slave-p t :replay-txn-dir`) counts its own ids
  (#10099). So a master keeps its whole log unless its application
  sets a size, and a new slave is made empty and sent all of it, as
  now. The master's handshake says where its log starts
  (`:log-starts-above`, a key an older slave ignores); the slave
  signals `slave-behind-error` in its replication thread and does not
  connect again, as for a handshake that does not match. The master
  looks again when it takes the session on, under the lock that a
  retirement holds, and closes the connection. Until this unit such a
  slave was sent what was left, with a gap and without a word.
- **A device below the log's start is sent its whole scope**, as after
  `register-peer-device`: the hub answers its pull as a full resync.
  Nothing on the wire changes, and nobody has to do anything. The hub
  then takes as the device's manifest only what that pull's
  acknowledgement names. A device puts off the create of a node it
  has an op of its own to push for; a device that asked for the full
  resync keeps its cursor then, but this one was not asked and moves
  it on. Such a node is so sent again, whole, at the next pull: the
  ops between are no longer in the log.
- **A session whose segment has gone ends.** Rule 2 keeps that from
  happening; if it does, the reader connects again and is judged as
  above.

**The stamp on a memory graph's image** (section 9, point 3). An
engine before the log restores `graph.img`, never looks at
`tx/log-*.vgl`, and so opens without the commits since the last
checkpoint, without a word. To make it refuse:

- **Every image begins with the native format's four octets and a
  version that an older engine does not read.** The native image is
  version 10, with version 9's layout. The cl-store image is version
  11: those eight octets, then what cl-store wrote. An older engine
  takes either for a native image and signals "Unsupported
  memory-image format". A larger version in the cl-store image's own
  list would only send it to its rebuild from the nodes.
- **`make-memory-graph` writes an image**, so that a store killed
  before its first checkpoint has one to refuse by.
- **The first open of an older engine's memory graph writes its
  image again** before it returns, once: the cost of one checkpoint.
  A store on disk has one octet changed in its heap (as built, unit
  2).

With the stamp a store cannot be written by an older engine after
this one, so its `.txn` files are never newer than its log's records
(#10080's note on a downgrade).

**How others do it.**

| | What is kept for a reader that is away | One that falls behind it |
|---|---|---|
| PostgreSQL | `wal_keep_size`, by default nothing; a replication slot keeps all its reader has not confirmed, up to `max_slot_wal_keep_size`, by default without limit | a new base backup |
| MySQL | binary logs for `binlog_expire_logs_seconds`, 30 days | provisioned again (the clone plugin) |
| MongoDB | an oplog of a set size, 5% of the free disk, 990 MB to 50 GB | "too stale": a whole sync |
| Redis | a backlog of 1 MB | a whole sync, by itself |

A slot that nobody reads fills its server's disk: PostgreSQL's manual
warns of it, and gave slots a limit in version 13. That is why a
reader that is away keeps nothing here beyond the size.

**What an open costs for the log it keeps.** An open reads every
segment through. On the development machine, busy: 137,000 records a
second, so 2.8 s for 64 MiB of 150-octet records, 11.5 s for 256 MiB,
and 0.7 s for 64 MiB of 1,000-octet ones (#10080). It reads each
record with two calls; the plan has a task to read a segment in one
piece, measured before and after, and the default size is looked at
again with that number.

**Not chosen.**

- **A file that says how far the log was retired.** The oldest
  segment's header says it, and is on the disk before a retirement
  can begin. Its one inexact case costs a reader that was away for
  the whole kept size a whole sync one retirement early.
- **Readers that keep the log from going while they are away**
  (PostgreSQL's slots): a device that is lost and still registered
  would keep its hub's log for ever.
- **A slave that reports what it has**, so that a master knows more
  than what it sent: a change of the master's wire. The kept size
  covers it.
- **Segments used again.** A retired segment is deleted (section 16).

**The model** (`docs/tla/Commit.tla`): the log lets go of its first
records, which are flushed, once the store's files or its image hold
them; a log that feeds notes first how far it goes, in a file, and
goes no further than what the connected slave has; a slave below the
note is refused. The rules that fail without each are in section 14,
point 14.

With a hub's log retiring, the model found one thing that sections 7
and 8 lean on and did not say. A pull's frontier can be a mark that no
record stands behind: a power loss took the record, and the mark's
file kept its id. Such a pull ships nothing that is not on the disk,
and it stays so only because the mark's file never moves back
(`persist-highest-transaction-id`) and an open draws the next id above
it: otherwise an id below a frontier that a device has would be given
again, and that device would never be sent the commit. No code changes
for it; the model has the rule now (`docs/tla/README.md`).
