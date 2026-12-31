# A commit, step by step

What a commit does, in order, with the function that does each step, and
the locks its writing takes. The steps are those of the design,
`docs/superpowers/specs/2026-12-24-atomic-commit-design.md` (#10029).
Of that design, #10042 and #10043 are built: steps 2, 4, 6, 9 and 10.
Step 5 is planned (#10044), and so is the store that stops and recovers
when step 8 fails (#10045).

**Every store has a commit log** (#10077; #10078 for a master, a
slave, a hub and a device; #10079 for a memory graph; the design is
`docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`): one
append-only log in `tx/` in place of a file for each commit. Its steps
1, 2, 7, 9 and 10 are others, in the second table below. The first
table is an engine's from before the log: the tests make a store that
way (`*commits-to-files-p*`), for what such an engine leaves behind,
and nothing else commits by it.

All is in `transactions.lisp`, called from `%commit`, unless it says
otherwise. `tests/commit-steps-tests.lisp` puts a fault, a time limit, the
end of the thread and a warning before each step;
`tests/commit-kill.sh` kills a process there.

## The steps

| | Step | Done by | When it fails |
|---|---|---|---|
| 1 | Ask for disk room (Windows); serialize; write the log file under a temporary name. No lock is held | `check-disk-room`, `prepare-tx-persistence` | refused |
| | *Take the manager's lock* | `with-commit-lock` | |
| 2 | Mark or delete an older log file that still says it is to be applied | `settle-unmarked-files` | refused, `older-transaction-unsettled-error` |
| 3 | Validate | `validate`, `validate-live-heads`, the constraint checks, `*commit-validators*` | refused, or tried again after a conflict |
| 4 | Call the application's code, and work out every row, key, cell, total and count | `plan-writes` (`write-plan.lisp`, with `view-plan.lisp` and `count-journal.lisp`) | refused, with the code's own error, `index-entry-error` or `write-during-commit-error`; `withdraw-plan` gives the nodes their old heads back |
| 5 | Room and locks. Now: grow the vector segments, open the id file. *The rest: #10044*. Then draw the id | `ensure-vector-segment-capacity`, `with-id-file`, `tm-next-epoch` in `with-storing-epoch` | refused |
| 6 | Hold off time limits, interrupts and the end of the thread | `holding-off-interrupts` (`utilities.lisp`) | |
| 7 | Write the id into the log file and give the file its name; append to the replication log | `finalize-tx-persistence` | the name is taken back (`withdraw-transaction-file`): refused. On a peer, a failure to record the operation comes after the log's entry and takes nothing back: the caller gets an error, later commits go ahead, and the next open applies the transaction over them (#10045) |
| 8 | Write what was planned: the count journal, nodes and adjacency, views, spatial indexes, vector segments, unique indexes, ordered indexes, counts, old versions removed, the id file; then hand it to the slaves | `apply-transaction` | **part of it stays, and later commits still go ahead, until #10045.** The next open applies all of it, over anything newer: close the store and open it before another commit |
| 9 | Mark the log file; let the limits through; release the lock | `%flag-transaction-file` | noted, and step 2 of the next commit settles it |
| 10 | Delete the log file; call the hooks; issue the warnings that were kept | `cleanup-transaction`, `*after-commit-hooks*`, `call-with-transaction` | a file that cannot go yet is deleted later; a hook's error goes to the caller, and the commit stands. A limit that waited since step 6 leaves before the hooks: none is called, and the log says so |

## With a commit log

`commit-log.lisp` has the log; `%commit` and `call-with-transaction` call
it. Steps 3 to 6 and 8 are those above. `tests/commit-steps-tests.lisp`
and `tests/commit-kill.sh` (`CK_LEVEL`) put their faults and their kills
before these steps too; `tests/commit-durability-tests.lisp` has the
rest. The rules are checked by `docs/tla/Commit.tla`.

| | Step | Done by | When it fails |
|---|---|---|---|
| 1 | Ask for disk room (Windows), with the record's size; serialize, and sum the record's body. No file is written; no lock is held | `check-disk-room`, `assemble-tx-bytes`, `crc32c` | refused |
| 2 | Nothing: there is no older file to settle | | |
| 7 | **Append the record** to the log: the commit takes effect here. A record that would pass the segment's room first has zeros written ahead of it, which no flush is made for (#10090). A `:strict` commit then flushes the log, with every record before it. A peer's record is of a kind of its own: the op's identity and its field stamps follow the writes. Its conflicts are recorded before the append, and the op is recorded as applied, with its stamps, after it | `append-log-record` (`commit-log-append`), `commit-log-flush`; `commit-peer-op`, `record-committed-op` | the record is cut off again, the segment's room with it, and the cut flushed: refused, `log-append-error`. A cut that fails, or a flush that fails: the store stops, and the commit signals `commit-not-durable`. A peer that cannot record its op stops as in step 8: its open finishes the commit from the record |
| 8 | Write what was planned, as above, and hand nothing to a slave: a master's sessions read the log | `apply-transaction` | **the store stops**: its record is in the log and the mark is below it, so no commit may come after it. The caller gets the error; the next open applies all of it (#10045 is to answer "done", and to recover without a close) |
| 9 | The mark is the last write of step 8: `transaction-id.dat`, the highest id applied. Old versions are removed after it. Let the limits through; release the lock | `persist-highest-transaction-id`, `reap-old-versions` | old versions that cannot be removed are logged, and the commit stands |
| 10 | Wait until the log is flushed past the record, by a flush that the waiting commits share; a `:relaxed` commit has the store's thread flush within `*log-flush-interval*` instead. Then the hooks and the kept warnings | `await-durable` (`commit-log-await`, `commit-log-flush-soon`) | `commit-not-durable`: no hook is called, and the log says so. A limit may end the wait: the commit stands |

- **A transaction that only read** has no record, and waits for no flush.
  Its id and its hooks are as before. On a peer it makes no op. An op
  that a hub re-homes has a record though the merge left it nothing to
  write: its conflicts are recorded, and it is known when it is pushed
  again.
- **Nothing leaves the store before it is on the disk** (#10078). A
  master's session sends from the log, up to its flushed id, and waits
  for the next flush (`stream-log-records`, `commit-log-wait-flushed`);
  what an older engine left in `replication-*.log` is sent first. A hub
  flushes the log before a pull's first packet and before it
  acknowledges a push, and a device before it pushes (`flush-feed`), at
  every level. A peer's feed is the ops of its log (`map-peer-ops`).
  A store that a master, a hub or a device has opened says so in
  `tx/log-feeds`. Its log lets go of what its readers have had ("A
  retirement", below); an open in a role that does not feed retires
  none of it, since it does not know the store's readers (#10080).
- **A slave** reads a transaction whole, then does steps 6 to 9 for it
  with no plan: it appends the record, a `:strict` one flushes, it
  applies, and the mark is the apply's last write
  (`receive-record`, `apply-received-record`). It waits for no flush
  otherwise: the log's thread flushes within `*log-flush-interval*`. A
  record its log or its mark has is dropped. An error after the append
  stops the slave and ends its thread; what its log refused comes again
  with the next connection.
- **The levels** (`:durability` of `make-graph`, `open-graph`,
  `make-memory-graph`, `open-memory-graph` and `with-transaction`):
  `:strict`, on the disk before anybody can read
  it; `:flushed`, the default, on the disk when the commit returns;
  `:relaxed`, within 5 ms. The manual's chapter 5 says what a power
  loss can take at each.
- **A store that stops** (`stop-store`) begins no transaction, and
  refuses the commit of one that was under way, one that only read
  too (`store-not-accepting-error`, reason `:stopped`), until it is
  closed and opened. Reads outside a transaction go on. The stop is a
  flag of the store's own: a detach's or a shadow's window does not
  lift it. A commit that was not flushed before a failed
  flush signals `commit-not-durable`: whether it stands is known at the
  next open. The log writes what it had not flushed to a new segment,
  and says in `tx/log-in-doubt` that it had to; while that file is there
  an open refuses the store (`log-behind-data-error`). The rest of a
  stop, for a failure in step 8 too, is #10045.
- **An open** cuts the log at its first record that is not whole, flushes
  it, and applies the records above the mark, in order, and nothing else
  (`replay-commit-log`). Any role's open does, since a store may be
  opened in another role. The `.txn` files of an older engine are
  settled first, once, and the store's heap then says storage version 4:
  an engine without the log refuses it.
- **A memory graph's open** has no mark to go by: what the process
  applied went with it. It reads the image, whose position is the
  highest id applied when it was written, puts the mark at that
  position at least, and applies what is above it: an older engine's
  `.txn` files first, then the log's records (`replay-floor`,
  `%open-memory-graph-1`). Every image begins with eight octets that
  an engine without the log refuses, versions 10 and 11; a make writes
  one, and the first open of an older engine's graph writes it again,
  which takes its `.txn` files' place (`image-stamped-p`, #10080).

**The id is drawn last** (#10059). To a reader, an id that has been drawn is
a commit that is stored. Drawn before step 4, a scan begun by one of the
functions, or beside them, was pinned at a commit that was yet to come; the
next commit freed the versions the scan still read, and it could return
another node's data. `with-storing-epoch` closes what is left: a read pin
taken from the drawing to the end of step 9 is no later than that id. The
plan is made with the id expected next, which only the application's
functions see, in `commit-epoch`; the writing puts the drawn one in the
nodes.

The commit takes effect with the name in step 7, or with the append of
its record. `transaction-committed-p` says, from step 9 on, that it did.

An open that applies the log files an older engine's kill left does
steps 2, 6, 8 and 9 in the same way (`apply-transaction-file`). So do a
device's pulls, under the manager's lock (`with-pull-lock` in
`peer-streaming.lisp`), but they have no record: one that was cut is sent
again, and none is applied to a store that has stopped: the device's
writer passes the pull over and answers its end with the refusal. A hub
that has stopped answers no pull and takes no push. `replay`, which restores a snapshot into a new store, does
not hold limits off. Planning all of these is #10046.

**ECL lets time limits in all the same** (#10047): its
`mp:without-interrupts` opens at many ordinary calls.

**Application code runs in step 4** (a view's map and reduce functions, a
`node-geometry` method, a `:canonicalize` or `:current-p` function, a
slave's `:replication-filter`), and commit validators run in step 3. Both
hold the manager's lock, so one that never returns stops all commits, but a
time limit still ends it and refuses the commit. No view's lock is held
while a view's function runs. Such code may only read: a node made, saved
or deleted, a slot set in a node that the transaction writes, and a commit
to the same store signal `write-during-commit-error` (#10053), also by way
of a commit to another store. A transaction that only reads is let through:
it is not committed, so it has no id, no log file and no hooks.

**In step 8 it still runs for writes that are not planned** (#10046): the
records and the log files that an open applies, a slave's apply, a restore
and a device's pull. There an error leaves part of the transaction, and limits are held
off, except in a restore. `apply-transaction` without a plan does each pass
as it goes; views are planned and stored one after the other in both cases.
**An entry's order and size are checked in a plan only**: the others store
what the log says, as before.

## A memory graph's checkpoint

`checkpoint-memory-graph`, and a close that is not told
`:snapshot-p nil`: `%write-memory-checkpoint` in `memory-graph.lisp`,
with the manager's lock held throughout, so no commit and no pull comes
between its steps. `tests/memory-log-tests.lisp` copies the store
before each step and opens the copy; `CK_CHECKPOINT=1
tests/commit-kill.sh` kills a process there. The rules are
`docs/tla/Commit.tla`'s.

| | Step | Done by | A kill before it leaves |
|---|---|---|---|
| | A store that has stopped is refused: part of a commit may be in its tables | `check-store-not-stopped` | |
| 1 | Flush the log, at every level: no image may hold a commit that a power loss takes from the log | `commit-log-flush` | the old image and the log |
| 2 | Write the image under a temporary name, with the highest id applied as its position; flush it; give it its name; flush the directory | `write-memory-image` | the old image, and part of a new one that no open reads |
| 3 | A device: take the pull's marker up | `clear-peer-pull-pending` | the new image; the next sync is a full one |
| 4 | Delete the `.txn` files an older engine left, the oldest first | `clear-memory-journal` | files at or below the image's position, which an open leaves out |
| 5 | Unless nothing may go (a hub told to keep every segment): go on in a new segment | `commit-log-begin-segment` | records at or below the position, which an open leaves out |
| 6 | Delete the segments before it that the store may let go of, the oldest first ("A retirement", below) | `retire-log` | the later ones of them: a log that opens |

- **Nothing is retired but by the image on the disk** (`log-retire-mark`,
  `image-position`): a close without its checkpoint keeps every
  segment, and so does a store that has stopped, whose close writes no
  image. Its next open applies the record that was not applied whole.
- **A flush that fails** stops the store, and no image is written. **An
  image that cannot be written** leaves the old one and every segment,
  and the store goes on. **A segment that cannot be made**, or that is
  made and cannot be taken up, is logged: the records stay, and the
  next append makes the segment again before its record, so that none
  goes to the old one past the end the new one names. A time limit
  waits from the new segment to the last deletion. **A close whose
  flush fails** still closes, without an image, and so does one on
  Windows whose old image another program holds (#10107).
- **A log that feeds lets go of less** (a hub's, a device's), as on
  disk: not past a pull that is being answered, a hub's size, or a
  device's push-ack (#10080). `compact-device` deletes a memory
  device's whole log, the oldest first, once its image is written:
  every op is pushed by then.
- **What a device pulled has no record**, here as on disk: it lasts
  through an image only, and the marker says when one is owed.

## A retirement

What a store's log lets go of, and when (#10080;
`docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`,
section 17): `retire-log` in `transactions.lisp`. Never by a commit:
the log's own thread is asked when a segment is begun, when a session
reads on into another segment and when a reader ends
(`commit-log-retire-soon`); an open does it after its replay, a close
before the log's files are let go of, and a memory graph's checkpoint
as its last step. `tests/commit-feed-tests.lisp` copies a store before
each delete and opens the copy; `CK_RETIRE=1 tests/commit-kill.sh`
kills a process while its log retires. The rules are
`docs/tla/Commit.tla`'s.

| | Step | Done by | A kill before it leaves |
|---|---|---|---|
| 1 | Take the readers' lock: no reader is taken on until the last delete | `log-readers-lock` | |
| 2 | The floor: the highest id the store's files hold; for a master and a hub no further than what each reader has had, with the size they keep; for a device no further than its push-ack; nothing for a store that has fed (its note, or an older engine's replication logs that hold something: #10114), in a role that does not | `log-retire-floor`, `feeds-from-log-p` | |
| 3 | Delete an older engine's replication logs at or below the floor, the oldest first, while what is kept is the size or more; the last of them only when the commit log goes on where it ends; all of them once the commit log's own start is past their end, since the feed no longer starts with them | `retire-older-logs` | the later ones, which the feed starts with |
| 4 | Delete the segments that hold nothing above the floor, but the last and the size, the oldest first | `commit-log-retire` | the later ones: a log that opens, and starts where its oldest segment's header says |

- **Where the log starts is in the oldest segment that is left**: its
  number is one above every id the log held when it was made, and a
  segment that a stopped log wrote says it by its first record
  (`commit-log-starts-above`). That header was flushed before anything
  older could go, so no kill leaves a log that starts where nothing
  says so. With an older engine's replication logs the feed starts
  before their first id, as long as the commit log goes on from them
  (`feed-starts-above`).
- **A reader is judged and listed in one hold of the lock**
  (`call-as-log-reader`): a slave's session by the last id it was
  sent, a pull by its cursor. One below the start has missed a record:
  a slave is closed with nothing sent and signals `slave-behind-error`
  at its own end, and a device is answered as a full resync.
- **A segment that cannot be deleted**, on Windows while another
  program has it open, stays with every later one, and goes the next
  time.
- **A log in doubt retires nothing.** **An open and a close do not
  fail for a retirement**: what could not be looked at is logged, and
  the log's thread or the next open looks again.
- **An open's own checkpoint leaves a device's pull marker**: the
  first open of a memory graph whose image is not stamped writes one
  before the device has repaired a pull that a kill cut
  (`%write-memory-checkpoint`'s `opening`).

## The locks of step 8

Traced on 2026-12-24 on SBCL: a commit of a create, an update, a delete
and an edge, on a type with a view, a unique slot, an ordered, a spatial
and a vector index and a count.

A thread that holds one of the first four can keep it for long. Step 8
waits for it with the manager's lock held, so all commits wait, and a time
limit does not end the wait. #10044 is to take these before step 7, where a
limit still refuses the commit.

| Lock | Taken for | Who else holds it, and for how long |
|---|---|---|
| **A hash table's split lock**, for writing, when an insert splits the table | the vertex and edge tables only | **An untyped `map-vertices` or `map-edges` holds it for reading over the whole scan, and runs its function under it: it can hang the store (#10048).** `gc-heap` walks the tables under it too. Any lookup holds it for reading, briefly |
| **A view group's lock**, for writing | each view of the node's class | A walk while it reads its entries; with `:count` it looks the nodes up too, but runs no application code. `delete-view`. A rebuild runs the view's map function under it, but takes the manager's lock first |
| **A vector segment's lock**, for writing | each vector put or removed | **A `vector-search` over its whole scan, with the application's `:filter` run under it.** Growing, closing |
| **The heap's and the index heap's allocation lock** | each block | An allocation that grows the file, for the time that takes. No application code |

**An index is declared, dropped or built again with the manager's lock
held** (`with-commits-held-off`, #10061): a plan has looked up the indexes
that there are, so none may come or go until it is stored. Commits wait for
the whole build.

The rest are held only for the engine's own short work, never while it runs
application code or waits for something other than a lock further down:

- **the manager's own**, held from step 2 to step 9. A transaction at its
  last attempt holds it over its whole body, and so do an attach to a clock,
  a rebuild and a memory graph's checkpoint, with its flush and its image;
  a commit waits for those before step 2, where a limit refuses it;
- the transaction's own: nobody else takes it;
- a hash table's split lock for reading, its bucket's, its count's and its
  overflow file's. The adjacency tables (`ve`, `vev`) never split: a push
  ignores the request;
- a type index's list, its cache and its growth;
- inside a skip list: a node's stripe, the cache, the count. On ECL one
  read-write lock a list instead. A B+ tree has one read-write lock;
- a free list's bin; the read pins'; the id file's (`watermark-lock`);
- the table locks of the graph's tables of views, indexes and segments, and
  of its node cache;
- **the buffer pool's, which all stores of the process share**. Its own
  thread refills the pools under it.

With a commit log, step 7 takes the log's own lock for a moment, after
the manager's, and for the time of a flush and of making a file when a
segment is full (on Windows also up to two seconds for a program that has
the new file open); step 10 waits on it with no other lock held; and a log
whose flush failed takes the manager's, then its own, to write its new
segment. The thread whose flush failed waits for the manager's lock
with time limits held off. A master's session takes the log's lock for a
moment, to see its segments and to wait for a flush; it holds no other.
A slave holds the manager's lock from its append to its mark, through a
`:strict` flush too. Step 7 of a store without a commit log takes the
replication log's lock.
Step 5 takes the system clock's,
when the store has one, and lets go of it before the name.

## Order

The manager's lock, then the system clock's; or the manager's, then a
view group's, one at a time, then what a skip list takes. Step 4 takes a
view group's for reading while it looks up what is stored. A segment's
comes after the manager's. **Nothing may wait for the manager's lock with
one of the first three held**: a function run under them must not commit or
open a snapshot.
