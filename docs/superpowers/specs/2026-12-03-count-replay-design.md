# Count indexes after a replayed transaction: design

**Issue:** kraison/vivace-graph#521, its count half (the spatial half
is built: `%graph-may-hold-geometry-p`). **Amends:** ruling R8 of
`2026-09-08-count-index-design.md`. **Prior decisions:** #361 (the
count index), #520 (index roots are reopened before the log is
replayed), #518 (an open may recover on the caller's word).
**Date:** 2026-12-03. **Status:** approved by Kevin 2026-12-03, with
the boot check (C7) added on his word and C8 with it; built the same
day (section 8 says what the building changed).

## 0. Problem

A count is not idempotent: replaying a write that was already counted
doubles it. So R8 has a replay count nothing and mark the maps stale,
and the open then rebuilds every count map by scanning every node of
every owner class, once per declaration. On a store of 940,000 claims
that is 1,208 seconds for one replayed transaction (#521).

The scan is there because the open cannot tell which of a replayed
transaction's count steps reached the maps before the process died.
This design records that, so the replay can finish the job exactly and
the scan is kept for the cases where nothing was recorded.

## 1. What a crash leaves

From `%commit` (`transactions.lisp`): under the manager lock a commit
renames its `.txn` file into place, runs `apply-transaction` (the count
pass is its seventh step), and releases the lock; the file is deleted
just after. One commit applies at a time and in id order. So when a
process dies:

- every `.txn` file but the newest belongs to a transaction whose
  apply, count pass included, had finished;
- the newest may have died before its count pass, inside it, or after.

Only the middle case is ambiguous, and only for the keys that one
transaction touches. A replay cannot recompute those changes from the
log alone once the heap holds the new version:
`deserialize-tx-write-vector` gives a logged old node the heap
addresses of the store's present node, which by then is the new one.

## 2. Rulings

| # | Ruling | Why |
|---|--------|-----|
| C1 | The counts are planned and recorded first, then set. As the first step of `apply-transaction`, before any write reaches the heap, the transaction's writes are folded into one net change per key, each key's present pair is read, and the pair it must hold afterwards is computed. That plan is written to a per-graph **count journal**. The count pass, in its present place, sets each key to its planned pair. | Setting a key to a recorded value can be repeated; adding to it cannot. Recorded before the heap changes, the plan never has to be recomputed from a store that is part-way through the transaction. |
| C2 | The journal is one record, overwritten by each commit: a valid byte, the transaction id, and the list of (map, key, all, current). The valid byte is cleared first and set last. A plan too large for the record is written as "too large" with its id. | A single byte store cannot be torn by a killed process, so a half-written record reads as none. One record is enough: §1 says only the newest transaction can be in doubt. |
| C3 | A replay settles each transaction from the journal. Not the newest file, or older than the journal's id: counted, do nothing. Equal to the journal's id: set every planned pair again. The newest file and newer than the journal's id, or the journal reads as none: nothing of it reached the store, so the replay is its first apply and plans, records and sets as a commit does. | The journal is written before the heap, so a transaction it does not name was not applied at all, and its old nodes are still the store's. |
| C4 | The scan stays for what the journal cannot answer: no journal file (a store last written by an older engine), a "too large" record for the transaction in doubt, a machine that has booted since the journal was written (C7), and every graph with a peer role. | A peer's re-pull applies writes twice outside the commit path (R8's second case); nothing here covers it, so it keeps R8 whole. |
| C5 | The count roots are reopened before the log is replayed, as the unique and ordered roots are since #520. | The replay now writes the maps, so they must be open. |
| C6 | The journal is trusted across a process death only. A killed process leaves every byte it stored, in order, in the kernel's page cache. An operating system that dies leaves whichever pages it had written back, in no order, so the journal and the maps may disagree. | The engine as a whole promises a committed write across a process crash, not a power loss (`system-clock.lisp`, the comment at its flush). Making it hold across a power loss is #522. |
| C7 | The journal's header holds the **boot identity** of the machine that last finished opening the store. A recovering open reads it first: the same as the machine's now, the journal is trusted (C3); different, or unreadable on either side, the counts are rebuilt by scan. The header is rewritten only when the open's recovery is complete. | Today a log file that survives a power loss gets a scan, which makes the counts agree with whatever nodes survived. Without this check the journal would be believed there and the counts could be silently off. With it no case is worse than today. |
| C8 | A scan that is owed is recorded in the journal's header before the replay consumes the first log file, and cleared when the scan completes; an open scans whenever it is set, log files or none. On a graph with a peer role the header carries only this. | The open decides to scan from the presence of `.txn` files, and the replay deletes them before the scan runs. A second kill in between leaves, today, an open that reopens the old maps as they were. |

R8 then reads: a counter is never re-applied; a crash-recovery replay
settles it from the count journal (this design), and a device re-pull
marks the maps stale as before.

## 3. Mechanism

**The plan.** For each write and each applicable declaration with a
built map, the deltas are the ones the three methods of
`apply-tx-write-to-count-indexes` compute today, from the write's old
and new node. They are summed per (map, key) in a table; a key whose
net change is zero in both counters is dropped. A declaration with no
built map marks the graph stale, as today. CURRENT-P is called on the
same two node objects as today, earlier in the apply.

**The journal.** A small memory-mapped file in the graph directory,
`count-journal.dat`, on every on-disk graph with a count declaration:
a header (the boot identity, the scan-owed byte) and the one record.
Fixed size; a plan that does not fit is recorded as "too large". A
commit of one claim under six declarations plans about fifteen keys.

**The boot identity.** Read once at open, never on the commit path:
on Linux the file `/proc/sys/kernel/random/boot_id`; on macOS the
`kern.bootsessionuuid` sysctl (read on macOS 27.2). Anywhere else, or
when the read fails, there is none, and none never matches. A store
copied to another machine, or one whose machine was restarted without
a clean close, is scanned: the safe direction.

**Setting.** A key is set without relying on the pair found there:
remove when the planned `all` is zero, else write the planned pair.
At commit the present pair was just read by the plan; at replay it may
be a value the crash interrupted.

**Replay.** `recover-transactions` reads the journal once, then for
each file in id order applies C3. A replay that plans afresh writes
the journal first, so a second crash during recovery is the same case
again. A planned entry whose map is not open at replay (its
declaration changed) is skipped: the open builds that map by scan
afterwards.

**Other writers.** A memory graph keeps its maps in RAM and replays
its whole journal at every open; unchanged. A slave applied the
master's stream and had no log of its own to replay; since the commit
log (#10078) it appends each record to its own log, and its open
replays what is above its mark, so its apply records its plan here
first, as a commit does.

## 4. What it costs

Per commit on a graph with count declarations: one small table, one
record written to mapped memory, no system call. Against that, a key
touched by several writes of one transaction is now read and written
once, not once per write.

**Measured before the code changes, and after** (on one host): commits per
second of single-claim writes, and of a 1,000-claim transaction, on a
store with the claim family's count declarations. A loss above the
run-to-run spread is reported before the unit is called done.

## 5. Testing

- **Every stopping point.** A transaction of several writes whose
  keys overlap is committed with the count pass stopped after the
  journal's valid byte is cleared, after it is set, and after each of
  the n key sets in turn. Each store is reopened with `:recover`, and
  every count map must equal what a scan of the nodes builds.
- **Before and after:** stopped after the file is renamed and before
  the journal is written; after the heap apply and before the count
  pass; after the count pass and before the file is deleted.
- **A second crash:** the recovery's own pass stopped at each point,
  then recovered again.
- **Two files:** an older, finished transaction's file beside the
  newest one; the older is not counted twice.
- **The scan cases of C4:** no journal file; a "too large" record; a
  graph with a peer role; a header whose boot identity is another's,
  and one with none. Each rebuilds as today.
- **A scan interrupted (C8):** the recovery stopped after the replay
  has deleted the log files and before the scan completes; the next
  open, with no log file, scans.
- **The header is written last:** a recovery stopped part-way leaves
  the old boot identity in place.
- **Not re-scanned:** a recovering open of a journalled store does not
  call `rebuild-count-indexes`.
- Each test is checked by removing the line it protects.

## 6. Acceptance

On the store of #521, an open that replays one transaction takes about
what a clean open takes, and the counts it answers equal a scan's.

## 7. Out of scope

- A committed write that survives a power loss (#522): fsync on the
  commit path, for the log and the mapped files.
- One walk per class for the scan that remains (#521, part 2): worth
  doing only if C4's cases turn out to matter.
- The stale flag a device re-pull leaves in memory, and what a crash
  after a re-pull leaves on disk: R8's existing behaviour.
- A store written by an older engine after this one has journalled
  it: the older engine does not keep the journal.
- Snapshot-consistent counts (R1 of the count design).

## 8. As built

`count-journal.lisp`, with the two hooks in `apply-transaction` and
the two in `open-graph`. What the building added to the rulings:

- **C9, a half-spliced key is the skip list's to finish.** The
  on-disk skip list links a node and then marks it whole, or marks it
  removed and then unlinks it; a kill between the two leaves a key
  that the next add or remove, of it or of a key beside it, waits on
  for ever (#527). Before the journal the count maps were built
  afresh after any replay and could not be reached; with it they can.
  The journal does not guard against this itself: a first guard that
  looked only at the key being set let a marked neighbour hang the
  replay. #527 fixes it in the skip list, for every index, and lands
  with this.
- **C10, skip lists only.** The journal is believed only where every
  count map is a skip list. The B+ tree backend rewrites whole pages;
  a store on it records its plan and is rebuilt by scan after a
  replay, as before.
- **Commits, and what a slave receives.** A restore's applies count as
  they did; a commit of the store's own, a record a slave takes from
  its master (#10078), and the replay of the log use the journal.
- **Any failure of the journal is a scan:** a header of another
  format, a record that does not read back, a recorded pair that
  cannot be set. Each records the owed scan first (C8).
- **No zero-change filter.** The plan keeps a key whose net change is
  zero: setting it to the pair it holds is harmless, and no test could
  tell the filter from its absence.
- **The journal is made at open** for every on-disk graph with a
  count declaration, peers included (they use its owed-scan byte),
  and at a commit's first use otherwise. The record is 1 MiB less the
  header; a one-claim commit under three declarations writes about
  330 bytes.
- **A declaration with no map costs its own scan only.** A replay
  that plans for one marks the graph stale, as a commit does; the
  open then builds that map from the replayed nodes and clears the
  mark, where the first build rebuilt every map.

**What it costs, measured** (section 4; `bench-count-commits`, small
scale, seven alternating runs of the engine before and after on one
host, its load between 13.6 and 17.2 throughout; medians, operations
a second):

| | Before | After | |
|---|---|---|---|
| Claims, one to a transaction | 403 | 411 | +2.0% |
| Retracts, one to a transaction | 306 | 308 | +0.7% |
| Claims in transactions of 1,000 | 379 | 410 | +8.2% |

The first two are inside the run-to-run spread (363 to 488, and 254
to 324). The third is not: every run after is at or above the median
before, a key touched by many writes of one transaction being read
and written once.

**Found on the way:** #524. An open that replayed a delete over a
heap its writes had reached never returned: the heap was collected
before the replay. Fixed on the same branch, since the tests here
replay a delete.

