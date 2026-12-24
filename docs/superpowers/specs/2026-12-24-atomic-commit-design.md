# A commit takes effect whole, or not at all

GH #10029. Designed 2026-12-24, after Kevin turned down a repair of
half-applied commits because it "violates the principle of atomicity".
Kevin approved it on 2026-12-24, with the choices in section 12. Its
rules were checked with TLA+ (section 8), and two drafts by a fresh
reviewer against the code, which changed section 7 most.

## 0. The problem

A transaction's log file gets its final name, and from then on the
transaction counts as committed: an open replays it, a slave can have
it. Only after that does the engine run the application's code on the
data (views, index functions, geometries), grow its files, and write.
Anything that stops it there leaves part of the transaction in place,
an error for a caller whose data will still arrive, and a log file
that a later open applies over newer commits. Causes, each tried on
2026-12-24 (the full list is on #10029):

- **The data, or the application's own code failing on it.** Every
  open then runs the same code on the same data. In five of these
  cases the store could not be opened again.
- **A time limit, or the end of the thread.**
- **Something that runs out or is held:** the disk, Lisp memory, a
  file's reserved address space; on Windows, `transaction-id.dat`
  held by another program.
- **The machine or the engine:** a disk read error, a damaged index.

## 1. Decided

By Kevin on 2026-12-24:

1. **A commit can only fail before it takes effect.** Not chosen: a
   repair by the next commit, with or without hiding the part; an open
   that skips writes older than the store's.
2. **The design is checked with TLA+ while it is made.**

## 2. What a caller can rely on

- **An error from a commit means that nothing happened**, and that
  nothing will: not now, not at the next open, not on a slave.
- **A commit that returns has taken effect whole.** Every transaction
  and snapshot that begins later sees all of it.
- **A store that was killed opens again**, whatever the application's
  code does with its data.

Three things stay as they are, and the manual will say so:

- **A time limit around a commit can run out just after it.** The
  limit is reported although the commit took effect, as with any
  database. The transaction is whole either way, and the new
  `transaction-committed-p` says which it was.
- **An after-commit hook's error reaches the caller**, as documented.
  It comes after the commit, and is about the hook.
- **A plain read, outside any transaction, can run beside a commit
  that is being written** and see part of it. What it sees is always
  of a commit that has taken effect, never of one that fails.

One store cannot promise the first: one that keeps no log
(section 9).

## 3. The commit, step by step

All of it under the manager lock, but the first step.

| | Step | If it fails |
|---|---|---|
| 1 | Serialize, write the log file under a temporary name (as now) | refused |
| 2 | Settle an older log file that is still unmarked: mark or delete it | refused |
| 3 | Validate: conflicts, unique, values, cardinality, domains (as now) | refused |
| 4 | **Plan**: run all of the application's code; work out every row, key and total (section 4) | refused |
| 5 | **Room**: grow the files, make new index files, take the locks (section 5) | refused |
| 6 | **Hold off** time limits and thread ends (section 6) | |
| 7 | Name the log file; append to the replication log | the name is taken back: refused |
| 8 | **Write what was planned.** No application code, no growth. Then pass it to the connected slaves | the store stops and recovers (section 7) |
| 9 | Mark the log file. Remove old versions that nobody can see. Let time limits through; release the lock | step 2 of the next commit; a removal is logged |
| 10 | Delete the log file; hooks; then the warnings that were kept | logged; a hook's error to the caller |

The commit takes effect at the end of step 7. If the append fails and
the name cannot be taken back either, the file says "committed" and
nobody can change that, so it counts as committed: the store goes to
section 7, whose replay appends and applies it, and the caller gets no
error.

Step 2 is new because a mark can fail too. Today that is logged and
the next commit goes ahead; a kill then replays the old file over it.

The removal of old versions comes after the mark, because the
transaction is whole without it. No replay follows it, so it cuts each
chain with a single store: stopped anywhere, it only leaves space in
use.

## 4. The plan

A plan is made from the transaction's writes before anything changes,
and holds for each structure what to put, remove and set:

| Structure | Planned | Refused here, not later |
|---|---|---|
| Nodes, their type and edge lists | the new heads, with revision and commit number set, since the application's code may read them; the old version to keep | |
| Views | each view's function on the old and the new node: rows out, rows in; the new totals | the function fails; a key with no order; a value that cannot be stored |
| Ordered and unique indexes | keys from the index functions, in stored form | the function fails; a key with no order (a vector has one since #657); text too long for a B+ tree page |
| Spatial indexes | the shape's cells, and any warning about precision | a `node-geometry` method fails |
| Vector segments | as now: checked and grown before | another length |
| Count indexes | as now (#521); their journal file is made in step 5 | |
| A peer's records of an op | the applied op and the field stamps | |

- **Order is checked by comparing a key with itself**, part by part inside
  lists and vectors (`check-entry-order`). As built (#10043): a search
  meets only some of an index's keys, and none in an empty one, so a key
  with no order could pass it.
- **The application's code sees the transaction as if it were
  applied**, through the overlay that lets a transaction read its own
  writes (#408). Tried: a view whose function follows edges made in
  the same transaction gives the same rows before the commit as the
  commit stores, for creates and for updates. A replay, a slave and a
  peer have no such transaction, so the overlay learns to work from a
  list of writes. One thing it does not cover: a view's function that
  reads another view sees that view without this transaction. That
  never had a defined order, and the manual will say so.
- **A total is set, never added to.** The plan works out the new total
  as now, from the old total and the new value; step 8 stores it. A
  replay works it out from the rows. This fixes #10039, which the
  model found: after a kill, a view's total counts a transaction
  twice. It holds for a key's total and for the one over all keys.
  Where there are no rows there is no total, which fixes #10040. A key
  that a function yields twice for one node counts once, as it is
  stored once.
- **Warnings raised under the lock are kept**, and issued last of all,
  so that a caller's handler cannot leave the commit or skip a hook.
- **The code runs no more often than now**, only earlier.
- **It may only read** (#10053, as built): a write signals where it is
  made, so the error's backtrace names the function.
- **Two things stay in the writing**: the application's code for writes
  that have no plan, which are those of an open, a slave, a restore and a
  pull (#10046), and a peer's records of its own op, at step 7 (#10044).

## 5. Room

Each structure says how much the plan can need at most, and its file
is grown to that before step 7:

- the heap and the index heap: every block with its header, archived
  heads and count rows included;
- a hash table: the overflow buckets that the inserts can need. **The
  splits that they bring on are done here**, not in step 8. A split
  only moves what is there, so it harms nobody if the commit is then
  refused. One whose lock is not free is left to a later commit;
- a B+ tree: its height and one page more, for each insert;
- the type index, the journals, and new files: an index's roots, the
  count journal. Empty, they harm nobody either. A new vector segment
  would: its first vector fixes the length for all. So it is removed
  again if the commit is refused.

Then:

- **The disk is asked under the lock, on every system**, for what the
  plan writes and a margin. Now it is asked before the lock, on
  Windows only (#10031). This is a check and not a reservation: if
  another program fills the disk in the moments after it, that is a
  case for section 7.
- **`transaction-id.dat` is opened here**, and written in step 8
  through that descriptor. A program that holds it closed, or a process
  with no descriptor left, refuses the commit. (Changed while planning:
  it was to stay open with the store. Then nothing could replace the
  file on Windows, which a test does.)
- **A file that must grow in step 8 after all does so**, and is logged
  and counted. The tests fail on a count above zero, so that an
  estimate that is too low is found there.
- **Locks.** A thread may hold a view's lock, a vector segment's or a
  hash table's split lock for long, or while it runs application code
  or waits for something else. Step 8 may not wait for such a thread.
  So views' and segments' locks are taken here, in the order the code
  already keeps, and step 8 does no split. The locks left for step 8
  (a hash bucket's, a list's, the heap's, the pins') are held only for
  the engine's own short work. The plan's first task lists every lock
  and its holders; a test takes each one that is not on that list and
  sees step 8 go on.
- **A view can be deleted or rebuilt between steps 4 and 5.** With its
  lock held it is looked up again, and planned again if it changed.

## 6. Holding off time limits

From step 7 to the end of step 9 the thread takes no interrupts. Tried
on SBCL (Windows and Linux), CCL and ECL (Linux):

- a time limit and the end of a thread wait until the work is done;
- on SBCL **a deadline still stops a wait for a lock**, so it is
  lifted for these steps;
- on SBCL the garbage collector is not held up.

A limit can therefore be late by the time of one commit's writes.
LispWorks has a form for the same, not tried.

## 7. When the writing fails all the same

What is left is the fourth group of causes, Lisp memory running out,
and a disk filled in the last moment. The transaction has taken
effect, so there is no way but forward. **The store stops, and
recovers by itself as it does after a kill**: the way PostgreSQL
treats an error after its commit record is written.

1. **It stops.** The commit returns without an error: it has taken
   effect, and nobody can see the store without it. From then on the
   store lets nobody in: no transaction, snapshot, commit or plain
   read. They get `store-not-accepting-error`, with the cause. Those
   already inside get it at their next read or write, so that they
   leave.
2. **The log file stays.** Neither the commit's own clean-up, nor a
   close, nor a memory graph's checkpoint removes it or writes over
   what it is for. Now each of them would.
3. **It waits for those inside, then lets go of the files**, without
   marking the store clean. Files may not go while somebody reads
   them, so every read counts as inside for as long as it lasts, in
   the store that it reads. Lookups and scans do now. Rows of views,
   counts, ordered walks, and spatial and vector searches will. The
   slaves' sessions are ended, a rebuild in the background is waited
   for, and a peer's tables that are only in memory are saved.
4. **It is opened again**, as after a kill, with the arguments it was
   opened with. That open repairs the hash tables, lists and trees
   that were stopped inside a change, replays the log file, and
   appends to the replication log what it lacks. The slaves connect
   again and catch up from there.
5. **If the open fails, it is tried again**, after a second at first
   and at most a minute, each time with a line in the log. When the
   cause is gone, the store is back.

**Who does it.** Steps 3 to 5 are a new function, `recover-store`.
`open-graph` and `make-graph` take a function to call when the store
stops, on a thread of its own, and `recover-store` is what they take
if none is given. So nobody has to step in.

**The store comes back as a new graph object**, as `swap-in-shadow`
returns one. `lookup-graph` finds it by its name, and `*graph*` is set
to it where its global value was the old one. The old object refuses
for good, and its error says why. So no thread can come back with an
old lock or an old number. An application that keeps the graph in a
place of its own gives its own function: that calls `recover-store`
and puts the new graph there. One with forward rules does too, since
rules are switched on anew after every reopen, as now.

What it costs, and what it does not save:

- **The store is away for as long as an open after a kill takes**: a
  walk of every node, and more if a vector segment must be built.
- **A thread that is inside and never calls the engine again keeps the
  store shut.** The log names it.
- **The stopped commit's after-commit hooks are not called**, as after
  a kill. The function gets the transaction, and can do their work.
- **A memory graph on a device** loses what it pulled since its last
  checkpoint, until its next full sync, as after a kill.
- **A close in the meantime** ends the recovery, and leaves the store
  as a kill does.

"Stopped" is kept apart from the states a store can be in now
(read-only, detaching), because each of those is lifted by its owner.

**Two drafts did it otherwise.** The first did the work again in the
open store, from the same plan. That could free memory in use, since
the first try has moved the old versions; and a slave already
connected could miss the transaction for good, which the model now
shows. The second opened the store into the same graph object, where a
caller could go on with the lock and the numbers of before. An open
after a kill has been through 100 forced kills on Windows.

## 8. What was checked with TLA+

`docs/tla/Commit.tla` models two threads that commit, the four places
a transaction writes, the log file's name and mark, the replication
log, a slave that is connected or catches up, the stop, the close and
the open. Any cause of section 0 may strike at any step, any number of
times, and so may a kill, the open's own steps included. The rules
checked:

- whoever is let in finds every transaction whole;
- an error means that nothing happened; a return, that it did;
- a slave has every transaction up to its highest, and no other;
- an id is given again only when nothing has it;
- with no fault of the machine, the store never stops;
- a store that is not open, opens again, once there is room and those
  inside have left.

| The design | TLC |
|---|---|
| the code now: bad data, a time limit, no room, a fault, a kill | broken by each |
| the repair that was turned down | an error for a transaction that takes effect |
| the first draft: done again in the open store | a slave misses a transaction |
| **this design, every cause** | **holds** |
| without the plan, without room first, without holding off | the store stops |
| without the finish of a name that cannot be taken back | an error for a transaction that takes effect |
| without keeping the log file of a stopped commit | part of a transaction is left |
| without settling the older file | an older value over a newer one |
| without totals that are set | a transaction counted twice (#10039) |
| without setting a view aside (section 9) | a store that never opens |
| without a mark on the disk for it | a view with rows missing |

So each rule is needed, and together they are enough, at the sizes
checked, always with two threads and with no limit on faults and
kills: three transactions and a slave (1,033,904 states), and four
without the slave (5,471,872). That the store opens again was checked
with two transactions, and at most two faults or kills in a run. To
see that the rules themselves can fail, the model was also broken on
purpose, and each rule failed in some case.

**What this is not.** TLC visits every state at these sizes; that is
not a proof for any number of transactions. It checks the design, not
the code: section 10 ties the two together. Not modelled: a power loss
that loses writes the system had accepted; the steps inside one
structure; the old versions of a node; the wait for those inside; what
a slave or a peer does inside its own apply; a store with no log file.

## 9. The other ways into the apply

- **An open**, in its replay and wherever else it runs the
  application's code: when it builds a view, a tree or a spatial index
  anew. This data has taken effect, so a failure here must not keep
  the store shut. A view or an index whose code fails is **set
  aside**: a mark on the disk first, then the open goes on and says
  so. A read of it signals an error that names the cause, commits pass
  it by, and regenerating it brings it back. After this design it
  takes changed code, or a log file from an older engine, to get
  there. A unique index set aside is not enforced, with the warning
  that an unbuilt one gives now.
- **A slave.** It receives into a temporary name, runs the replication
  filter, plans the writes that are left, takes room, and only then
  names the file. All of it under the manager lock, which it does not
  take now, so that no snapshot there begins inside an apply. A plan
  that fails leaves the slave as it was; replication stops with the
  cause, as now for a failed apply, and takes the transaction up again
  when it is started anew. A delete that is replayed takes the node's
  rows out of its views even when the node is gone already.
- **A peer's pull** has no log file. It plans, takes room and holds
  off first, so that bad data changes nothing. For what is left, the
  store stops too, and the marker of #573 has the open repair it. Now
  readers go on beside it.
- **A replay on a peer** records the op alone now. That it sets the
  field stamps too, and what a real kill loses of them, is #10041, a
  fix of its own.
- **A bulk load or restore without a log** does the same, but has
  nothing to go forward from. A failure in the writing stops it for
  good, with an error that says so, and it is built again, as now
  after a kill.
- **A memory graph** keeps its log files as its record and replays
  them all in order, so step 2 does not apply; no room is taken. It
  recovers from its last image and those files.

## 10. Tests

1. **Every step, every way.** A test point before each write of step 8
   and each step around it. For each point in turn: an error, a
   warning, a time limit, a thread's end, and a kill of a child
   process. After each, every read path is compared with a plain model
   of the store: all of the transaction, or nothing. Run for a commit,
   a replay, a slave, a peer and a memory graph.
2. **Each cause on #10029**, as a test that fails today.
3. **Each broken case of section 8**, as a test of its rule, watched
   to fail with the rule taken out.
4. **No growth in step 8**, over the random transactions of the
   model-based index tests.
5. **A store that stops**, with readers of every kind, open
   transactions, a second store and a slave connected: it comes back
   by itself, nothing is missing on either side, and nobody reads a
   file that is gone.
6. **Speed**, measured before the first change and after the last, on
   Windows and Linux, with and without views.

## 11. Approaches not chosen

- **Write first, and take it back on a failure.** It needs the old
  content of every byte changed and of every table in memory, and the
  taking back can fail too.
- **Do it again in the open store**, or open it into the same graph
  object: the two drafts (section 7).
- **Put the plan into the log file**, so that a replay runs no
  application code. It makes a second write to the disk under the
  lock, for every commit, and changes the file's format; slaves and
  peers would still plan. It can be added later.
- **Copy on write for every structure.** The cleanest, and a new
  engine.

## 12. Choices to check

The session's, approved by Kevin with the design:

1. A commit returns without an error when its writing stops the store
   (section 7): an error would invite the caller to repeat it.
2. A stopped store refuses reads too, until it is back. The
   alternative is to show part of a transaction.
3. It recovers by itself, in the same process, as a new graph object.
   The alternative is to stay stopped until the application opens it
   again: less to build, and somebody has to step in.
4. A view that fails in a replay is set aside; it does not keep the
   store shut.
5. A time limit can be late by one commit's writes.
6. It is built on `windows-port`, as a unit of its own, because the
   mark it rests on (#10027) is only there. It reaches `experiment`
   with the port, or with #10027 if that goes earlier. On Kevin's word
   later that day a branch for `experiment` holds #10027, #10034, #10035,
   #10042 and #10043, without the port's own files.

## 13. Order of work

Each part ends with its tests, and is of use alone:

1. The test points, the list of locks, and the speed before. Planned
   with part 2.
2. Hold off, keep warnings, `transaction-id.dat` opened first, settle
   the older file.
3. The plan: ordered and unique indexes, spatial, then views and their
   totals (#657, #10039, #10040). Old versions are removed after the
   mark.
4. Room, on every system (#10031).
5. The store that stops, the count of those inside for every read, and
   its recovery; then a name that cannot be taken back, which ends
   there.
6. The open that sets aside; slaves; peers; restores.
