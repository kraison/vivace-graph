# TLA+ specifications

Designs of the engine's protocols, written so that a checker can visit
every order their steps can happen in. A spec checks a design, at the
sizes it is given; it does not check the code. Why, and the trial this
is part of: #548.

## Running

`tla2tools.jar` is the one file needed, from the TLA+ project's
releases (1.7.4 was used), and Java (17 was used). Nothing here is
part of the build or of CI.

```
TLA2TOOLS=/path/to/tla2tools.jar docs/tla/check.sh 2    # 2 minutes
TLA2TOOLS=/path/to/tla2tools.jar docs/tla/check.sh      # 3: 6 minutes
TRACE='with #547, one drop' TLA2TOOLS=... docs/tla/check.sh
```

Each line is one version of the design and what TLC found; the script
exits 1 when that is not what the case expects. `TRACE` prints the
steps to the violation of the case it names. After editing the
algorithm in a spec's comment, translate it again:
`java -cp tla2tools.jar pcal.trans -nocfg SlaveCatchup.tla`.

## SlaveCatchup: a slave catching up with its master

The feed as it was in the files: a `.txn` file for each commit, a
replication log appended to after it, and a session's mailbox. No store
on disk feeds that way since #10078; `Commit.tla` has the feed from the
commit log. This spec stays as the record of #504 to #551, whose cases
`tests/recovered-log-tests.lisp` still runs on a store made as that
engine made it.

Four rules: every transaction is applied once and in order
(`OnceInOrder`), the slave holds nothing its master has not committed
(`NotAhead`), the slave's receiving thread never ends (`SlaveAlive`),
and every commit reaches the slave in the end (`CaughtUp`).

| Version of the design | TLC, 3 transactions |
|---|---|
| before #504, an append taken as one step | applied twice |
| after #504, an append taken as one step | passes |
| at f76d66a | the slave dies: part of a transaction is sent (#547) |
| with #547's fix | passes while no connection drops |
| with #547's fix, one dropped connection | the slave dies (#549) |
| and reconnecting only at an end between transactions | the slave dies |
| and reconnecting at any end, two drops | passes |
| #549's fix without #547's, two drops | passes |
| both fixes, a master killed once | a transaction is never sent (#551) |
| and a recovery that logs it once its file is gone, one kill | passes |
| the same, killed again in that recovery | a transaction is never sent |
| and a recovery that logs it first, two kills: **the code now** | passes |

The second row passes and the code was still wrong: an append is not
one step to a reader of the file. What counts as one step is the part
of a spec to review first.

The last row was also run with a dropped connection as well as the two
kills: it passes, in 2,693,134 states and about ten minutes.

| Step | Code |
|---|---|
| `Commit`, `Append1` to `Append3` | `%commit`, under the manager lock: `finalize-tx-persistence`, the rename and the append |
| `Apply`, `Broadcast`, `Cleanup` | `apply-transaction` and its `:after`; then `cleanup-transaction` |
| `Recover` to `RecoverCleanup` | `recover-transactions`: `log-recovered-transactions`, then the replay |
| `Open` | `init-replication-log`: each open starts a log |
| `Accept`, `Register`, `ReadLog`, `Mailbox`, `Close` | `make-slave-session-handler`, `stream-logged-transactions` |
| `Connect`, `Header`, `Write`, `Failed`, `Die` | `slave-loop`, `follow-master`, `receive-transaction`, `apply-replicated-transaction` |
| `Drop` | the network: any suffix of what was in flight is lost |
| `Kill` | the master's process ends; its files stay |

Not modelled: a killed slave process, more than one slave, commits that
overlap, the peer feed, the slave's own transaction files.

## Commit: what a transaction leaves when something stops it

The design of #10029: a commit fails only before it takes effect
(`docs/superpowers/specs/2026-12-24-atomic-commit-design.md`); on the
log of #10085: one log for a store, flushed before a commit returns,
and a replay that goes by the highest id applied
(`docs/superpowers/specs/2026-12-24-durable-commit-log-design.md`). Bad
data, a time limit, a lack of room, a fault of the store's files or of
the log, a kill and a power loss may strike at any step, any number of
times. Beside the store is what it feeds (#10078): a slave with a log
and a mark of its own, or a device that pulls the store's state and is
told when an op it pushed was taken. No rule goes by a file's length,
so a segment's room ahead (#10090) changed nothing here. The store may
be a memory graph (#10079): what it holds goes with the process, a
checkpoint writes it to an image with the highest id applied as its
position, an open reads the image and applies the log's records above
that, and records that the image holds are retired. And a log lets
go of its first records (#10080): that of a store on disk once they
are applied, and one that feeds a slave no further than what the
slave that is connected has; it notes how far it went, and a slave
below that is refused.

The log is in the model three times: as the system has it, which a
kill leaves; as the disk has it, which a power loss leaves; and how far
the engine takes it to be on the disk, which is what a waiting commit
and the feed go by. The rules are about the first two.

The rules of #10029: whoever is let in finds every transaction whole
(`Whole`); a plain read comes only upon what took effect
(`SeenIsDone`); an error means that nothing happened
(`ErrorMeansNothing`) and a return that it did (`OkMeansDone`); a
slave has every transaction up to its highest, and no other
(`SlaveWhole`); an id is given again only when nothing has it
(`FreshIds`); without a fault of the machine the store never stops
(`NeverStuck`); and a store that is not open, opens (`ComesBack`).

The log's: it holds the transactions that took effect, in order, and
no other record (`LogWhole`; of a memory graph, those above the last
record retired); a commit that returned at `:strict` or `:flushed` is
on the disk, in the log or in an image (`Durable`); the disk never has
a commit without the ones before it, and neither has what a power loss
leaves (`NoGaps`); a commit that was refused is not on the disk either
(`RefusedStaysOut`); a `:strict` commit is on the disk before anybody
can read it (`StrictUnseen`); only a fault of the log leaves a caller
without a plain answer (`AlwaysSure`); and a commit that waits for its
flush, returns (`Returns`).

The feed's: nothing leaves the process before it is on the disk, no
record for a slave, no commit at or below the frontier of a pull that
was answered and no word that a pushed op was taken (`NotSent`); a
slave's log holds every transaction up to its last, once and in order
(`SlaveLogWhole`), and the slave every one up to its mark
(`SlaveWhole`); a slave is below where the log starts only when the
log went on while it was away (`NotLeftBehind`); every commit reaches
the slave in the end, unless the log went on without it (`CaughtUp`);
and a pull is answered (`Answered`).

The checkpoint's, of a store on disk (#10120). With `DiskCkpt` a
checkpoint puts a copy of the store's places on the disk, whole, with
its writers held, and the log is kept above it. A power loss then
leaves the places torn, the disk's log and the checkpoint. An open
puts the checkpoint's places back in two steps, which a kill or a
power loss can part and the next open then repeats, and replays the
log above it. A change of the files that no log record says is
counted. The rules above hold through it, a commit that returned at
`:strict` or `:flushed` being in the disk's log or in the checkpoint
(`Durable`); the log reaches back to the checkpoint, so that a restore
is never refused for the log (`Reaches`); and no restore undoes a
change without a record (`NothingUndone`). Without a checkpoint a
store on disk is lost by a power loss, as before: that is #10122's.

| Case (`check-commit.sh 2 checkpoint`) | TLC, 2 transactions |
|---|---|
| a store on disk; every cause; it opens again; beside a slave | pass: 17,502, 1,091,282, 14,797 and 73,408 states |
| a log that goes below its checkpoint (`KeepAbove=FALSE`) | `Reaches` fails in 12 steps |
| a restore that skips the count (`CountChecked=FALSE`) | `NothingUndone` fails in 4 steps |
| broken: a restore from where the log does not reach, both rules off | `Durable` fails in 12 steps: a commit that returned is gone |

The seven take under a minute on eight cores (2027-01-01); "a store on
disk" with 3 transactions passes in 240,745 states. Not modelled:
which files a power loss tears (all of the places are taken as torn),
a device's restore (#10121), and a memory graph's files beside its
image.

```
WORKERS=15 TLA2TOOLS=... docs/tla/check-commit.sh  # every case: 5 h 20 min
TLA2TOOLS=... docs/tla/check-commit.sh 2            # 2 hours
TLA2TOOLS=... docs/tla/check-commit.sh 3 designed   # by label
SLAVE=none TLA2TOOLS=... docs/tla/check-commit.sh 4 'every cause'
SLAVE=device TLA2TOOLS=... docs/tla/check-commit.sh 3 'no fault'
TLA2TOOLS=... docs/tla/check-commit.sh 3 memory      # a memory graph's
TLA2TOOLS=... docs/tla/check-commit.sh 3 retire      # the retirement's
TLA2TOOLS=... docs/tla/check-commit.sh 2 checkpoint  # a disk store's
TRACE=1 TLA2TOOLS=... docs/tla/check-commit.sh 2 'without flushing a cut'
COVERAGE=1 TLA2TOOLS=... docs/tla/check-commit.sh 2 'every cause'
```

The times are of 2026-12-30, on half the cores of the development
machine while it was busy with other work; before the retirement
(#10080) they were 19 and 16 minutes. "designed: every cause" alone
is about two hours of the first.

| Version of the design | TLC, 3 transactions |
|---|---|
| **as designed, every cause**, beside a slave | passes, in 83,879,714 states; with a log that lets go of nothing, in 12,467,536 |
| as designed, every commit `:strict`; every commit `:relaxed` | passes, with a log that lets go of nothing (7,662,632 and 7,745,804 states) |
| as designed, the three levels mixed | passes, with 2 transactions |
| as designed, and it opens again, a waiting commit returns, and every commit reaches the slave | passes, with 2 transactions and at most two faults, kills, power losses or closes |
| **as designed, every cause**, beside a device | passes, in 32,923,224 states; with the three levels mixed, and that a pull is answered, with 2 transactions |
| **the log under the commit as it is built today** (without #10044, #10045, #10046): bad data, a time limit, a fault of the log, a kill, a power loss | passes |
| the same, with no room, or a fault of the store's files | part of a transaction is seen (#10044, #10045) |
| the same, with other code at the next open | the store never opens again (#10046) |
| an apply that fails repaired, with an error for the caller | the error is for a commit that takes effect |
| an apply that fails done again in the open store | passes: the slave is sent it from the log now |
| without the plan, the room first, or holding stops off | the store stops |
| without setting totals | a total counts a transaction twice |
| without setting a failing view aside | the store never opens again |
| without a mark on the disk for such a view | rows are missing from it |
| a record that cannot be cut off again: an error, and the store goes on | the record, or a piece of one, stays in the log of a commit that was refused |
| the same, counted as a commit | a return for a commit whose record is not whole |
| a cut that is not flushed before its commit is refused | a power loss brings the refused commit back |
| a flush that counts the file's size, a failed record too | that record is on the disk, and counted as flushed |
| a flush that counts what is appended when it ends | a record is sent to the slave before it is on the disk |
| an open that does not flush the log it found | the same |
| a slave that goes on after an apply of its own failed | its mark is past a transaction that it does not have |
| a pull that is answered before the log is flushed to its frontier | a device has state that is not on the disk |
| an op that is acknowledged when its commit has returned, on a `:relaxed` store | a device is told of an op that is not on the disk |
| **a memory graph as designed, every cause**, a power loss that it is opened after among them | passes, in 12,746,184 states; with the three levels mixed, and that it opens again, with 2 transactions |
| a memory graph as designed, beside a slave, and beside a device | passes, with 2 transactions |
| a memory graph whose open applies the records above its mark | after a kill, nothing is applied: the mark's file outlived the process |
| an image written before the log is flushed | after a power loss the image has a commit that the log lacks |
| records retired by the highest id applied | a commit that returned is in no image and no log |
| an open that leaves the mark below its image | the mark is below a commit the store has; with its record retired, the id is given again |
| an image that does not say that a view was set aside | after a kill, rows are missing from the view |
| a log that feeds, retired by what is applied | a slave that is connected is below where the log starts |
| the same, retired by what the slave was sent | the same, once a kill ends the connection: what was sent and not logged is gone |
| a slave below where the log starts that is fed what is left | its log has a gap |
| a log's start that is noted after the records go | a slave that connects between the two is fed, and its log has a gap |
| a log's start that is not on the disk | after a kill, a slave that is behind is fed, and its log has a gap |

**What the model changed in the design** (2026-12-25, before any code;
the spec's section 14, point 9): the last six rows. The design had
none of: the flush of a cut, an answer of its own for a cut that
fails, where a flush counts to, the flush at an open. Two more came
from writing the steps down: a new segment's header says where the one
before it ends, or the records a stopped store writes again could not
be told from damage; and a store whose flush failed says so in a file,
or a restart would open it as if nothing were wrong.

**What the feed's model changed** (2026-12-26, before any code; the
spec's section 14, point 11): one thing. The last three rows are the
feed's rules, and the design had the last two. It had no word on a
slave whose own apply fails: such a slave has a record in its log
above its mark, and the next record's apply would put the mark past
it, so it takes nothing more until it is opened again. The rest
passed as section 7 had it.

**What the memory graph's model changed** (2026-12-29, before any
code; the spec's section 8 and section 14, point 13): four things, the
four rows before the last. Section 8 had the first, the open by the
image's position. It had none of: the flush before the image, the
mark raised at an open, and what a segment is retired by; a close
without its checkpoint would have retired records by the mark, as a
store on disk does. The last row is for #10046, which is not built.
The model takes a memory graph through a power loss, as far as its
image, its log and its mark go; the design still says of no store
that it survives one (its section 2): a memory graph's schema, peer
files and vector segments are not flushed.

**What the retirement's model changed** (2026-12-29 and 2026-12-30,
before any code; the spec's section 17 and section 14, point 14):
three things, the last five rows. The design had a log that feeds
retired by what its slave was sent, a slave that is behind sent what
is left, and no word on when the log's start is written down. And the
model itself was looser than the engine in two places, which a hub's
log that retires showed: a pull's frontier may be a mark that no
record stands behind, after a power loss took the record, so a pull
is answered once all that the log has up to its frontier is on the
disk (`flush-feed` flushes all that is appended); and the mark's file
only moves on (`persist-highest-transaction-id`), so a second power
loss leaves a mark no older than the first did. Neither changes the
design or the code. The case "a mark that a power loss takes back"
has the second rule left out: an id is given again under a frontier
that a device has.

The cases named "broken" change the model and not the design: each
rule is seen to fail there. A case that must fail runs with one
worker: "a cut that fails: a commit" breaks two rules in the same
three steps, and with more workers TLC names either. `COVERAGE` prints
how often each step was taken. In the designed case, with 2
transactions, every step is, but `ApplyStopped`, which holding stops
off removes, `Redo`, `RedoFails`, `NoteLate` and `CutOff`, which
belong to other versions (as designed, a log goes no further than
what a connected slave has, so none is cut off), `Sync` and
`SyncFails`, which the `:strict` case takes, `Pull`, `PullAnswer` and
`Ack`, which the device's case takes in place of the slave's steps,
and `Checkpoint`, `CheckpointFails` and `Blackout`, which are a
memory graph's.

| Step | Code (a plain store on disk, #10077) |
|---|---|
| `TakeLock`, `Refuse` | `%commit`: the manager lock, then all it does before the append |
| `Record`, `RecordFails`, `Truncate`, `Seal` | `append-log-record`: `commit-log-append`, `%undo-append` |
| `Sync` | `commit-log-flush`, for `:strict` |
| `Apply` 1 to 4 | `apply-transaction`: the nodes, a view's rows, its totals, `persist-highest-transaction-id`, the mark |
| `Unlock`, `Return` | the lock released; `await-durable`: `commit-log-await` |
| `FlushStart`, `FlushDone` | `%flush-once`, `%flush-turn`, by a waiting commit or by `%flusher-loop` for `:relaxed` |
| `FlushFails`, `Rewrite`, `RewriteFails` | `%note-doubt`, `stop-store`, `%rewrite-unflushed` |
| `Recover` | as designed (#10045); now the application closes the store and opens it |
| `Open` to `Opened` | `open-store-log` (`open-commit-log`), `replay-commit-log` |
| `Connect`, `Feed` | `make-slave-session-handler`: `stream-log-records` up to the log's flushed id, `await-feed` (#10078) |
| `Take`, `SApply`, `SApplyFails`, `SReplay` | `receive-record`, `apply-received-record`; `replay-commit-log` at a slave's open |
| `Drop` | the connection ends, or the slave's process |
| `Pull`, `PullAnswer` | `serve-pull`, with `flush-feed` once it has its frontier |
| `Ack` | `peer-receive-push`, with `flush-feed` before the acknowledgement |
| `Checkpoint`, `CheckpointFails` | a memory graph's (#10079): `%write-memory-checkpoint`, with `commit-log-flush` before `write-memory-image` |
| `RetireNote`, `RetireCut` | `retire-log` (#10080): `log-retire-floor`, then `commit-log-retire`, from the log's thread, an open, a close and a memory graph's checkpoint. The note is the oldest segment's header that stays (`commit-log-starts-above`, `feed-starts-above`), which was flushed before the segment ahead of it could go |
| `Connect` of a slave below the note | `call-as-log-reader` in `make-slave-session-handler`: nothing is sent; the slave's `check-handshake-plist` signals `slave-behind-error` |
| `Open` of a memory graph, after `Kill` or `Blackout` | `%open-memory-graph-1`: the image, the mark raised to its position, `replay-commit-log` above `replay-floor` |

Where the code is narrower than the model: after a flush that failed,
every commit that was not flushed before it gets `commit-not-durable`,
also once the new segment holds its record, where the model lets such
a commit return. The feed is narrower in the same way: the flushed id
of a log in doubt does not move, so what was written again is sent,
shipped or acknowledged after the next open, where the model sends it
from the stopped store. And a slave whose apply failed is not opened
again by itself: its thread ends, and it stays stopped until its
application closes and opens it. And a strict commit whose flush fails has withdrawn
its plan: nothing of it is applied until the next open.

A memory graph's code is narrower too: it retires whole segments,
where the model lets any record at or below the image's position go;
and a store that has stopped writes no image, where the model has no
checkpoint of one at all. A master keeps every segment unless it is
given a size: by default the code is the case "retire: a log that
feeds keeps all". And where the model lets a log go as far as what a
connected slave has in its own log, the code goes by what the slave
was sent and keeps a size besides (`:log-keep-size`), since a master
is not told what arrived: with a size of 0 it is the case "retire: by
what was sent", and a slave that loses its connection then may be
behind, and says so.

Where it is neither row of the table: after an error in the apply the
store stops and stays so until the application closes it (the model's
"stop" without `Recover`), and the caller is told of the error (as in
"go on"). So nobody is let in to see part of a transaction, and the
error is still for a commit that the next open finishes: #10045.

Each step is atomic here and is not in the code: a kill inside one
hash-table split or one page is for the structures' own tests (#543,
#528), and the note of a failed flush is written in the step of the
failure. The model draws the id with the lock; the code draws it after
the plan (#10059). `HasRoom` is taken to come in the end. A power loss
ends the run: the store's own files after one are the second design's
(#10082), and so is a store that stays shut. In the cases that check
that something happens in the end, a close counts among the two faults:
a store that is closed for ever feeds nobody. A store on disk is taken
to keep what its log let go of. Not modelled: the old versions of a
node; of a memory graph, what a device pulled, an older engine's
`.txn` files, an image that cannot be written, and its stamp; segments
as such (any flushed record at or below the floor may go); of the
retirement, how much of its log a store keeps for a slave or a device
that is away, a device that is behind its hub's log and is sent its
whole scope, and a device's own log, which goes by what its hub
acknowledged; a slave's or a device's own disk, the steps inside a
slave's apply, a device's merge and its push from its own log (that
log is this one, and its push the feed of it), a reader beside an
append (one step here), and more than one slave or device.

The model as it was for the `.txn` files alone, with the cases of
#10029's design that the log has no use for (settling an older file,
keeping the file of a commit that is not whole), is at 2ec8636.

## TriedLock: a lock that hands itself to a starved sleeper

The design of #10063 (`tried-lock.lisp`;
`docs/superpowers/specs/2026-12-24-fair-tried-lock-design.md`): a lock
that threads try for before they sleep on it, and that is kept for a
sleeper once it has been passed more than its patience. The rules:
whoever is at a step under the lock is its one holder (`OneHolder`); a
reservation is for a thread that sleeps on the lock
(`ReservedIsQueued`); nobody runs under a lock that is kept for a
sleeper (`OnlyTheReserved`); a sleeper is passed at most its patience
and once more, and once for each sleeper ahead of it (`Bounded`, where
nobody leaves); a sleeper that stays gets the lock (`EveryoneGetsIt`);
no wake is lost (`NoLostWake`, and TLC's deadlock check); and a thread that stops
while it waits, in a debugger or a slow interrupt handler, holds
nobody up: the lock is not kept for it beyond a limit (the spec's
section 13).

```
TLA2TOOLS=/path/to/tla2tools.jar docs/tla/check-tried-lock.sh  # 40 minutes
TLA2TOOLS=... docs/tla/check-tried-lock.sh leave swallow  # the cases so named
TRACE=1 TLA2TOOLS=... docs/tla/check-tried-lock.sh 'swallows'
```

Three threads, a patience of 2; two of the threads may leave while
they wait, and when they have been woken and have not looked yet,
where a case says so; and any may stop wanting the lock. One thread
may stop while it waits, for a while or for good, where a case says
so. Time is not in the model: a stopped thread counts as over the
limit, and in two cases any thread may be.

| The design | TLC |
|---|---|
| **as designed**, nobody leaving, and two of three leaving | **holds** (320,597 and 484,539 states) |
| as designed: a sleeper that stays gets the lock, beside two that leave | holds |
| without the reservation | passed without bound; a sleeper starves |
| without the look at the reservation before the mutex is taken | a sleeper the lock is kept for is kept out for ever |
| without the look after it is taken | a thread runs under a lock kept for another |
| a sleeper that does not try again once it has joined the queue | a lost wake |
| a leaver that keeps its reservation | a reservation for a thread that is gone |
| a leaver that swallows its wake | a lost wake |
| a leaver that wakes the next only when it was woken or reserved itself | a lost wake: it was woken, and left before its look |
| **as designed**, one thread that may stop while it waits, and beside one that may leave | **holds** (1,998,334 and 2,353,229 states) |
| as designed: two threads beside one that is stopped for good | both get the lock |
| a reservation that does not lapse | one stopped thread holds up the others for ever |
| a reservation that may lapse though its thread is only slow | no rule breaks; a thread that lapses every time never gets the lock |
| a release that wakes the oldest sleeper, not the one the lock is kept for | a lost wake: the lock is kept for a sleeper nobody woke |

The model changed the design twice before any code was written: the
look before the take was not in it, and a leaver was to reserve the
lock for the next sleeper, which could put a reservation beside a
thread running under the lock. The review of the code changed both a
third time: the code let a woken sleeper be unwound before its look,
where the model let a thread leave only while it waited. With that
step in the model the rule "a leaver passes on what it was given" loses
a wake, so a leaver now wakes the next sleeper whatever it was given.
And the review of the lapse found a lost wake the model could not
see, because its sleeper saw a reservation without being woken: a
sleeper now sees one only when it looks.

**What this is not.** Three threads and one patience; the code's
interrupts-off sections are single steps here. Not modelled: a
sleeper's own look after 50 ms, but where the lock is kept for a
stopped thread and every other thread may be asleep; a take from an
interrupt handler of a sleeping thread, code that takes the mutex in the plain way, a thread
that holds the lock and takes it again, and the limit on how many
threads try at a time.
