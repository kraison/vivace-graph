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
(`docs/superpowers/specs/2026-12-24-atomic-commit-design.md`). Bad
data, a time limit, a lack of room, a fault of the disk and a kill may
strike at any step, any number of times. The rules: whoever is let in
finds every transaction whole (`Whole`); a plain read comes only upon
what took effect (`SeenIsDone`); an error means that nothing happened
(`ErrorMeansNothing`) and a return that it did (`OkMeansDone`); a
slave has every transaction up to its highest, and no other
(`SlaveWhole`); an id is given again only when nothing has it
(`FreshIds`); without a fault of the machine the store never stops
(`NeverStuck`); and a store that is not open, opens (`ComesBack`).

```
TLA2TOOLS=... docs/tla/check-commit.sh 2            # every case
TLA2TOOLS=... docs/tla/check-commit.sh 3 designed   # by label
SLAVE=FALSE TLA2TOOLS=... docs/tla/check-commit.sh 4 'every cause'
TRACE=1 TLA2TOOLS=... docs/tla/check-commit.sh 2 'now: a kill'
COVERAGE=1 TLA2TOOLS=... docs/tla/check-commit.sh 2 'every cause'
```

| Version of the design | TLC, 3 transactions |
|---|---|
| **the code now**, with bad data, a time limit, no room or a fault | part of a transaction is seen |
| the code now, with a kill | a view's total counts it twice (#10039) |
| repaired, with an error for the caller | the error is for a commit that takes effect |
| done again in the open store | a connected slave misses it |
| **as designed, every cause** | passes, in 1,033,904 states |
| as designed, and it opens again | passes, with 2 transactions and at most two faults or kills |
| without the plan, the room first, or holding stops off | the store stops |
| without finishing a name that cannot be withdrawn | an error for a commit that takes effect |
| without keeping the log file of a commit that is not whole | part of it is left |
| without settling an older file first | an older value over a newer one |
| without setting totals | a total counts a transaction twice |
| without setting a failing view aside | the store never opens again |
| without a mark on the disk for such a view | rows are missing from it |

The cases named "broken" change the model and not the design: the
rules that hold in every case above are seen to fail there.
`COVERAGE` prints how often each step was taken. In the designed case
every step is, but `ApplyStopped`, which holding stops off removes, and
`DropOwed`, `Redo` and `RedoFails`, which belong to the other versions.

| Step | Code, now or as designed |
|---|---|
| `TakeLock`, `Refuse` | `%commit`: the manager lock, then all it does before `finalize-tx-persistence` |
| `Name`, `Send` | `finalize-tx-persistence`: the rename, and `log-transaction` |
| `Withdraw`, `WithdrawFails` | `withdraw-transaction-file` |
| `Apply` 1 to 4 | `apply-transaction`: the nodes, a view's rows, its totals, `persist-highest-transaction-id` |
| `Cast` | `replicate-transaction` |
| `Mark`, `MarkOlder`, `Tidy` | `%flag-transaction-file`; as designed; `delete-left-files` and `discard-transaction-file` |
| `Recover` | as designed |
| `Open` to `Opened` | `%open-graph-1`: `recover-transactions` |
| `Connect`, `Deliver` | `SlaveCatchup.tla`, in one step; `apply-replicated-transaction` |

Each step is atomic here and is not in the code: a kill inside one
hash-table split or one page is for the structures' own tests (#543,
#528). The model draws the id with the lock; the code draws it after the
plan (#10059), so a transaction that is refused before then has none.
`HasRoom` is taken to come in the end, and `Recover` waits for
nobody. Not modelled: a power loss, the old versions of a node, what a
slave or a peer does inside its own apply, a store with no log file.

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
| **as designed**, nobody leaving, and two of three leaving | **holds** (164,165 and 266,959 states) |
| as designed: a sleeper that stays gets the lock, beside two that leave | holds |
| without the reservation | passed without bound; a sleeper starves |
| without the look at the reservation before the mutex is taken | a sleeper the lock is kept for is kept out for ever |
| without the look after it is taken | a thread runs under a lock kept for another |
| a sleeper that does not try again once it has joined the queue | a lost wake |
| a leaver that keeps its reservation | a reservation for a thread that is gone |
| a leaver that swallows its wake | a lost wake |
| a leaver that wakes the next only when it was woken or reserved itself | a lost wake: it was woken, and left before its look |
| **as designed**, one thread that may stop while it waits, and beside one that may leave | **holds** (1,221,856 and 1,461,023 states) |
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
