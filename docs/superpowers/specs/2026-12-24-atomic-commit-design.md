# A commit takes effect whole, or not at all

GH #10029. Designed 2026-12-24, after Kevin turned down a repair of
half-applied commits because it "violates the principle of atomicity".
This is the design; the plan follows its approval. Its rules were
checked with TLA+ (section 8).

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
  code does with the data in the log.

Two things stay as they are, and the manual will say so:

- **A time limit around a commit can run out just after it.** The
  limit is reported although the commit took effect, as with any
  database. The transaction is whole either way, and the new
  `transaction-committed-p` says which it was.
- **A plain read, outside any transaction, can run beside a commit
  that is being written** and see part of it. What it sees is always
  of a commit that has taken effect, never of one that fails.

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
| 8 | **Write what was planned.** No application code, no growth | done again at once; then section 7 |
| 9 | Mark the log file; let time limits through; release the lock | step 2 of the next commit |

The commit takes effect at the end of step 7. If the append fails and
the name cannot be taken back either, the file says "committed" and
nobody can change that, so it counts as committed: the store goes to
section 7, which appends and applies it, and the caller gets no error.

Step 2 is new because a mark can fail too. Today that is logged and
the next commit goes ahead; a kill then replays the old file over it.

## 4. The plan

A plan is made from the transaction's writes before anything changes,
and holds for each structure what to put, remove and set:

| Structure | Planned | Refused here, not later |
|---|---|---|
| Views | each view's function on the old and the new node: rows out, rows in; the new total of each key touched | the function fails; a key with no order; a value that cannot be stored |
| Ordered and unique indexes | keys from the index functions, in stored form | the function fails; a vector (#657); text too long for a B+ tree page |
| Spatial indexes | the shape's cells, and any warning about precision | a `node-geometry` method fails |
| Vector segments | as now: checked and grown before | another length |
| Count indexes | as now (#521) | |
| A peer's records of an op | the rows they will hold | |

- **Order is checked by looking.** Each new key is searched for in its
  index, and the plan's own keys are sorted with the index's order.
- **The application's code sees the transaction as if it were
  applied**, through the overlay that lets a transaction read its own
  writes (#408). Tried: a view whose function follows edges made in
  the same transaction gives the same rows before the commit as the
  commit stores, for creates and for updates. A replay, a slave and a
  peer have no such transaction, so the overlay learns to work from a
  list of writes.
- **A total is set, never added to.** A replay works it out from the
  rows. This fixes #10039, which the model found: after a kill, a
  view's total counts a transaction twice.
- **Warnings raised under the lock are kept**, and issued after it is
  released, so that a caller's handler cannot leave the commit.
- **The code runs no more often than now**, only earlier.

## 5. Room

Each structure says how much the plan can need at most: the
allocations and their headers in the heap and the index heap, one
overflow bucket and one split for each insert into a hash table, one
page for each level of a B+ tree. Its file is grown to that before
step 7. A new index, its roots file and a new vector segment are made
here too: empty, they harm nobody if the commit is then refused.

- **The check for disk room runs on every system.** Now it does on
  Windows only (#10031).
- **`transaction-id.dat` is opened once**, with the store, and written
  through that descriptor. Nobody can then hold it closed.
- **A file that must grow in step 8 after all does so**, and is logged
  and counted. The tests fail on a count above zero, so that an
  estimate that is too low is found there.
- **The locks step 8 needs**, a view's and a vector segment's, are
  taken here, so that a slow reader delays a commit that can still be
  stopped.

## 6. Holding off time limits

From step 7 to the end of step 9 the thread takes no interrupts. Tried
on SBCL, on Windows and Linux:

- a time limit and the end of a thread wait until the work is done;
- **a deadline still stops a wait for a lock**, so it is lifted for
  these steps;
- the garbage collector is not held up.

A limit can therefore be late by the time of one commit's writes. CCL,
ECL and LispWorks have forms for the same; none of them is tried yet.

## 7. When the writing fails all the same

What is left is the fourth group of causes, and Lisp memory running
out. The transaction has taken effect, so there is no way but forward:

1. **Do it again at once**, under the lock and from the same plan.
   Every step can be repeated. A structure that was stopped inside a
   change is put right first as an open does it: a hash table from its
   journal, a skip list by its repair, a B+ tree by building it again
   from the nodes.
2. **If that fails, the store lets nobody in**: no transaction, no
   snapshot, no plain read. They get `store-not-accepting-error`, with
   the cause. Whoever asks next, at most once a second, first tries
   again to finish. When the cause is gone the store is back, with
   nobody stepping in.
3. **A close, or a kill, leaves the store as a kill does**: the dirty
   marker and the unmarked log file stay, and the next open finishes.

The commit itself returns without an error, since it has taken effect
and nobody can see the store without it. A transaction that began
before may read on; its own commit is refused.

Plain lookups and scans already ask to be let in, by taking a pin.
Rows of views, counts, ordered walks, and spatial and vector searches
do not, and get the same check.

## 8. What was checked with TLA+

`docs/tla/Commit.tla` models two threads that commit, the four places
a transaction writes, the log file's name and mark, the replication
log, the redo, the close and the open. Any cause of section 0 may
strike at any step, any number of times, and so may a kill, the
open's own steps included. The rules checked:

- whoever is let in finds every transaction whole;
- an error means that nothing happened; a return, that it did;
- no slave can have a transaction that its master refused;
- an id is given again only when nothing has it;
- a store that is not open, opens again;
- with no fault of the machine, the store never closes its doors.

| The design | TLC |
|---|---|
| the code now: bad data, a time limit, no room, a kill | broken by each |
| the repair that was turned down | an error for a transaction that takes effect |
| **this design, every cause** | **holds** |
| without the plan, without room first, without holding off | the store closes its doors |
| without the finish of a name that cannot be taken back | an error for a transaction that takes effect |
| without settling the older file | an older value over a newer one |
| without totals that are set | a transaction counted twice (#10039) |
| without setting a view aside (section 9) | a store that never opens |

So each rule is needed, and together they are enough, at the sizes
checked: two threads, and two, three and four transactions (5,643,424
states at four), with no limit on faults and kills. That the store
opens again was checked with two transactions, and at most two faults
or kills in a run.

**What this is not.** TLC visits every state at these sizes; that is
not a proof for any number of transactions. It checks the design, not
the code. Section 10 ties the two together. Not modelled: a power loss
that loses writes the system had accepted; a slave's and a peer's
apply; a store with no log file; the steps inside one structure.

## 9. The other ways into the apply

- **An open's replay.** These transactions have taken effect, so a
  failure here must not keep the store shut. A view or an index whose
  code fails is **set aside**: the open goes on and says so, a read of
  it signals an error that names the cause, commits pass it by, and
  regenerating it brings it back. After this design it takes changed
  code, or a log file from an older engine, to get there. A unique
  index set aside is not enforced, with the warning that an unbuilt
  one gives now.
- **A slave.** It receives into a temporary name, plans, takes room,
  and only then names the file: the same steps, without the append. A
  plan that fails leaves the slave as it was; replication stops with
  the cause, as now for a failed apply, and takes the transaction up
  again when it is started anew.
- **A peer's pull** has no log file. It plans, takes room and holds
  off first, so that bad data changes nothing. For what is left, the
  marker of #573 stays: the next open repairs.
- **A restore and a bulk load without a log** do the same, and a
  failure in the writing still means starting over, as now.
- **A memory graph** keeps its log files as its record and replays
  them all in order, so step 2 does not apply; no room is taken.

## 10. Tests

1. **Every step, every way.** A test point before each write of step
   8 and each step around it. For each point in turn: an error, a
   warning, a time limit, a thread's end, and a kill of a child
   process. After each, every read path is compared with a plain model
   of the store: all of the transaction, or nothing. Run for a commit,
   a replay, a slave and a memory graph.
2. **Each cause on #10029**, as a test that fails today.
3. **Each broken case of section 8**, as a test of its rule, watched
   to fail with the rule taken out.
4. **No growth in step 8**, over the random transactions of the
   model-based index tests.
5. **Speed**, measured before the first change and after the last, on
   Windows and Linux, with and without views.

## 11. Approaches not chosen

- **Write first, and take it back on a failure.** It needs the old
  content of every byte changed and of every table in memory, and the
  taking back can fail too.
- **Put the plan into the log file**, so that a replay runs no
  application code. It makes a second write to the disk under the
  lock, for every commit, and changes the file's format; slaves and
  peers would still plan. It can be added later.
- **Copy on write for every structure.** The cleanest, and a new
  engine.

## 12. Choices to check

Mine, not Kevin's; each can be changed:

1. A commit returns without an error when its writing is stuck
   (section 7): an error would invite the caller to repeat it.
2. A stuck store refuses reads too. The alternative is to show part of
   a transaction.
3. A view that fails in a replay is set aside; it does not keep the
   store shut.
4. A time limit can be late by one commit's writes.
5. It is built on `windows-port`, as a unit of its own, because the
   mark it rests on (#10027) is only there. It reaches `experiment`
   with the port, or with #10027 if that goes earlier.

## 13. Order of work

Each part ends with its tests, and is of use alone:

1. The test points and the speed before.
2. Hold off, keep warnings, `transaction-id.dat` open, settle the
   older file, finish a name that cannot be taken back.
3. The plan: ordered and unique indexes, spatial, then views and their
   totals (#657, #10039).
4. Room, on every system (#10031).
5. The stuck store, and its check on every read.
6. The replay that sets aside; slaves; peers; restores.
