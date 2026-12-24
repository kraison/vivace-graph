# A commit, step by step

What a commit does, in order, with the function that does each step, and
the locks its writing takes. The steps are those of the design,
`docs/superpowers/specs/2026-12-24-atomic-commit-design.md` (#10029).
Of that design, #10042 and #10043 are built: steps 2, 4, 6, 9 and 10.
Step 5 is planned (#10044), and so is the store that stops and recovers
when step 8 fails (#10045).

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

**The id is drawn last** (#10059). To a reader, an id that has been drawn is
a commit that is stored. Drawn before step 4, a scan begun by one of the
functions, or beside them, was pinned at a commit that was yet to come; the
next commit freed the versions the scan still read, and it could return
another node's data. `with-storing-epoch` closes what is left: a read pin
taken from the drawing to the end of step 9 is no later than that id. The
plan is made with the id expected next, which only the application's
functions see, in `commit-epoch`; the writing puts the drawn one in the
nodes.

The commit takes effect with the name in step 7. `transaction-committed-p`
says, from step 9 on, that it did.

A slave's apply and an open that applies the log files a kill left do
steps 2, 6, 8 and 9 in the same way (`apply-transaction-file`). So do a
device's pulls, under the manager's lock (`with-pull-lock` in
`peer-streaming.lisp`), but they have no log file to mark: one that was cut
is sent again. `replay`, which restores a snapshot into a new store, does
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
log files that an open applies, a slave's apply, a restore and a device's
pull. There an error leaves part of the transaction, and limits are held
off, except in a restore. `apply-transaction` without a plan does each pass
as it goes; views are planned and stored one after the other in both cases.
**An entry's order and size are checked in a plan only**: the others store
what the log says, as before.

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
  last attempt holds it over its whole body, and so do an attach to a clock
  and a rebuild; a commit waits for those before step 2, where a limit
  refuses it;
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
  thread refills the pools under it;
- a slave's mailbox, for one message.

Step 7 takes the replication log's lock. Step 5 takes the system clock's,
when the store has one, and lets go of it before the name.

## Order

The manager's lock, then the system clock's; or the manager's, then a
view group's, one at a time, then what a skip list takes. Step 4 takes a
view group's for reading while it looks up what is stored. A segment's
comes after the manager's. **Nothing may wait for the manager's lock with
one of the first three held**: a function run under them must not commit or
open a snapshot.
