# A tried lock that does not starve a sleeper

GH #10063, after #10056. Designed 2026-12-24 with Kevin: his are the
decisions of section 1. Approved and built that day on the branch
`manager-lock-10056`; section 11 is what the measurements changed.

## 0. The problem

The transaction manager's lock is tried before a sleep (#10056): a
thread woken from a sleep on it runs cold, and is then the thread that
holds it. Measured on the production host, 16 writers (#10063):

| | Commits a second | 99th centile wait | Longest wait |
|---|---|---|---|
| the plain lock | 1,500 | 16 ms | 28 to 44 ms |
| two threads may try | 1,700 | 57 ms | about 200 ms |
| all may try | 5,100 | 6.5 ms | about 390 ms, in five runs of six |

Trying is worth 3.4 times the commits, and it lengthens the worst
wait five- to tenfold. The cause is one: **a thread that has gone to
sleep on the lock is passed again and again by threads that are
trying.** SBCL's mutex lets a running thread take the lock that a
woken sleeper is about to take, and trying makes that the usual case.
On a machine without free cores, with all trying, one writer made 6
commits in four seconds beside one that made 511.

## 1. Decided

By Kevin on 2026-12-24:

1. **The fair lock is built now**, in place of shipping a limit of two
   or trying switched off.
2. **Its shape: trying, with a bound on starvation.** Threads try as
   now, and a running thread may still take the lock ahead of a
   sleeper; a thread that has been passed too often is handed the
   lock. Not a strict queue, which waits for a sleeping thread at
   every hand-over.
3. **With an eye toward a commit queue with one leader** when the new
   log comes (#10051). Not designed here.

## 2. What a caller can rely on

- **Whoever holds the lock holds it alone**, and a thread that holds
  it takes it again without waiting, as now.
- **No thread waits for ever.** A thread asleep on the lock that has
  been passed `*lock-patience*` times is next: nobody else takes the
  lock before it does.
- **A thread that leaves while it waits** (a time limit, an interrupt,
  a thread's end) holds nothing up: if the lock was being kept for it,
  it is kept for the next sleeper that is owed it, or freed.
- The lock stays an SBCL mutex underneath, so `holding-mutex-p` and
  a plain recursive take of that mutex mean what they did.
- CCL, ECL and LispWorks keep the plain lock.

**The measure it is built to** (section 7): on each of the three
machines, with 4 and 16 writers, the longest wait of a writer and of a
reader is no more than twice the plain lock's in the same run, and the
commits a second are within a tenth of what the same setting gives on
`manager-lock-10056` today.

## 3. How

Three things are added to a `tried-lock`: a count of **turns** (each
time a thread that did not hold the lock runs under it), a **queue**
of the takes asleep on it, oldest first, and a **reservation**: the
one sleeping take, if any, that the lock is being kept for. An entry
of the queue is one take, not one thread.

**A thread that wants the lock:**

1. Holds it already: goes on.
2. **Looks at the reservation, and leaves the mutex alone while the
   lock is kept for another** (changed by the model, section 6: without
   this, threads that take the mutex only to let it go could keep the
   sleeper it is kept for out for ever). Otherwise it takes the mutex
   if it is free, without waiting. **Having it, it looks again**: if
   the lock was reserved for another in between, it lets go at once,
   runs nothing, and counts for no turn. So once a reservation is
   made, no thread but the one it is for runs under the lock.
3. May try (`*lock-triers*`, as now): repeats step 2 up to
   `*lock-tries*` times.
4. Goes to sleep: joins the queue's end with the turn count of that
   moment, **then does step 2 once more**, and only then waits to be
   woken. Woken, it does step 2 again, keeping its place and its turn
   count for as long as it is in the queue. It leaves the queue when
   it has the lock.

**A thread that lets go of the lock** (its outermost take), when the
queue is not empty, **before it frees the mutex**:

- If nothing is reserved and the oldest sleeper has been passed
  **more than** its patience (turns now, less turns when it joined),
  the lock is reserved for it.

Then it frees the mutex, and wakes the oldest sleeper, reserved or
not. A sleeper woken without a reservation competes like anyone and
mostly loses to a thread that is trying; that is what its patience
counts.

**The sleeper the lock is reserved for** takes the mutex and waits in
it if it must (a thread at step 2 may hold it for the moment it takes
to see the reservation). Having it, it clears the reservation and
leaves the queue.

**A sleeper that leaves without the lock** leaves the queue. If the
lock was reserved for it, the reservation goes; and it wakes the next
oldest sleeper, whatever it had been given itself (first: only if it
had been woken or held the reservation; section 12). It reserves
nothing for that one (changed by the model:
another thread may be running under the lock just then, and a
reservation made beside it would break the rule of step 2). The next
thread that lets go makes the reservation, if that sleeper is owed
it.

**Why no wake is lost.** A sleeper joins the queue first and tries the
mutex after; a thread that lets go frees the mutex first and looks at
the queue after. So whichever comes second sees the other: the
sleeper finds the mutex free, or the releasing thread finds the
sleeper. As a guard beside that, and for code that takes the mutex in
the plain way (below), a sleeper that has not been woken for 50 ms
tries again by itself. The model (section 6) has no such timer: there
the rule above must be enough.

**What the bound is.** At each release the oldest sleeper is looked
at, so sleepers that are owed the lock get it one after another with
nobody between. A sleeper is passed at most its patience, plus one
turn for each sleeper older than it.

- **`*lock-patience*`** is 2 (4 as first designed: section 11): a
  sleeper's patience is that many times the threads waiting (trying
  or asleep) when it joined, and at least 8. In turns, not in time: a lock held for 200 us by 16 threads
  makes everyone wait 3 ms with no starvation at all, so a bound in
  time (Go's is 1 ms) would have this lock handing over at every
  turn, which is the plain lock again.
- **The queue and the reservation have a lock of their own**, held for
  a few instructions and never while a thread waits. A release looks
  at the queue only when a counter says it is not empty.
- **The same thread, from an interrupt.** A take made by a handler
  that interrupted a sleeping take of the same thread is a take of its
  own. A reservation for any take of its own thread does not stop it,
  and it leaves that reservation as it is: the outer take is still
  owed the lock when the handler has returned.
- **`*lock-triers*` and `*lock-tries*` stay**, exported, with the same
  meaning. With no starvation to fear, the default limit is raised
  only on the numbers (section 7); finding it without a setting is
  still #10063's other half.
- **`graph-stats`** gains `:manager-lock-handed`: how often the lock
  was reserved for a sleeper.

## 4. Why the mutex stays

Handing a lock to a chosen thread usually means the lock is one's own
word of memory and the queue its only way in. Here the mutex is kept
and the reservation only says who may run under it next. That keeps
`holding-mutex-p` true of whoever holds the lock, which the engine's
tests ask, and it keeps the plain arm on the other Lisps.

**The engine itself takes this mutex through `call-with-tried-lock`
and no other way** (checked: three places, all in
`transactions.lisp`). Code that takes the mutex in the plain way, as
one test of the rules suite does to see that it is free, is outside
the rule: it does not look at the reservation, counts for no turn, and
its release wakes nobody. A sleeper's own 50 ms look is what makes
that harmless; such code should not hold the mutex for long.

## 5. Interrupts

As in #10056's lock, and for the same reason: whatever is counted or
queued is undone on every way out, with interrupts off round the
bookkeeping and on while the thread waits.

- A sleeper waits on a semaphore of its own, so a wake that comes
  just before it sleeps is not lost.
- Its place in the queue is taken inside `without-interrupts` together
  with the flag that says it is in; the way out removes it, and passes
  on a wake or a reservation it was given, inside one
  `without-interrupts`.
- A time limit that runs out while a reserved sleeper waits in the
  mutex is the case the model is for (section 6).

## 6. Checked with TLA+

`docs/tla/TriedLock.tla`, before the code: three threads that take and
release the lock for ever, each of which may try, sleep and be woken;
two of them may leave at any step while they wait, and each may stop
wanting the lock. `docs/tla/check-tried-lock.sh` runs it: 19 cases by
the end (sections 12 and 13), up to 7 million states. Checked:

- two threads never hold the lock together;
- a reservation is always for a thread in the queue, and is gone once
  that thread has the lock or has left;
- if the lock is free and a thread sleeps, some thread has been woken
  or holds a reservation (no lost wake);
- once a reservation is made, no thread but the one it is for runs
  under the lock until it is cleared;
- a sleeper is passed at most its patience and one turn for each
  sleeper older than it before it has the lock, unless it leaves;
- with fair scheduling, every thread that keeps wanting the lock gets
  it.

And, as in the commit's model, each rule broken on purpose once, to
see that the model can fail: no reservation; no look at the
reservation before the mutex is taken, and none after; a sleeper that
tries before it joins the queue; a leaver that keeps its reservation;
a leaver that swallows its wake; a leaver that wakes the next only
when it was woken itself. Each is found.

The model changed the design twice before any code: the look before
the take, and a leaver that passes on a wake and no reservation
(section 3).

Not modelled: the 50 ms look, a take from an interrupt handler, and
code that takes the mutex in the plain way.

## 7. Tests and measurements

1. The tests of `tests/tried-lock-tests.lisp` stay and hold: exclusion,
   recursion, every way out, the limits, the counts.
2. **A sleeper is handed the lock**: threads that try for ever and one
   that may only sleep; it has the lock within its patience and two
   turns, counted in turns, not in time; `:manager-lock-handed` grows.
3. **A reserved lock is not taken by a thread that tries**, and is by
   the one it is for.
   And: a thread that takes the mutex in the plain way and lets go
   while another sleeps does not leave it asleep for more than the
   50 ms look; a take from an interrupt handler, of a thread that
   sleeps on the lock and has it reserved, gets the lock and leaves
   the reservation.
4. **A sleeper that leaves passes on what it was given**: a time
   limit on the sleeper while the lock is reserved for it, and while
   it has been woken without one; the next sleeper gets the lock, and
   the queue, the reservation and the counts are as if the leaver had
   never been.
5. **Mutation**, one process each: every line of the hand-over and of
   the way out.
6. **Repeated under load**, as #10056's tests were: no red in 50 runs
   at load above 30.
7. **The numbers.** `bench-commit-writers` and `spike/lock-waits.lisp`
   on the production host, `linux-i7-1` and `linux-xen-1`: the plain
   lock, and the fair lock with 2 and with 16 trying, by turns. The
   measure of section 2 decides whether it lands, and the default of
   `*lock-triers*`.

## 8. Not in this design

- **A lock that finds its own limit of trying threads** (when each
  keeps its core): #10063's other half.
- **The commit queue with one leader**: with the log (#10051).
- **Fairness among threads that are trying.** They compete by chance;
  measured, their 99th centile was better than the plain lock's.
- **The other Lisps.**

## 9. Approaches not chosen

- **A strict queue** (each waiter a number, the lock always to the
  next): everyone waits for a sleeping thread at every hand-over, the
  cost #10056 set out to remove.
- **Go's rule as it is** (a waiter of more than 1 ms puts the lock in
  a hand-over mode for all): with this lock's hold times a wait of
  3 ms is the ordinary case, so it would stay in that mode.
- **A lock word of our own with a queue as its only way in**: the
  usual way to hand over. It gives up the SBCL mutex, and with it the
  plain recursive takes and `holding-mutex-p` of code and tests that
  use the mutex directly (section 4).
- **Ship a limit of two, or trying off**: Kevin, 2026-12-24.

## 10. Choices to check

Mine, for Kevin to confirm or change:

1. Patience is counted in turns: 4 times the waiting threads, at
   least 16. (Changed to 2 and 8 by the measurements: section 11.)
2. The measure of section 2: the longest wait within twice the plain
   lock's, the rate within a tenth of today's branch.
3. A sleeper woken without a reservation competes and may lose; only
   the reservation is a promise.
4. The default of `*lock-triers*` is chosen from section 7's numbers,
   and is brought to Kevin with them.
5. A thread looks at the reservation after it has the mutex and lets
   go if the lock is not for it, so that a reservation is exact. That
   costs a take and a release of a free mutex, only while something is
   reserved.
6. A sleeper looks again by itself after 50 ms: a guard, and what
   makes a plain take of the mutex by other code harmless.

## 11. What the measurements changed

Measured on the three machines on 2026-12-24 (#10063 has the tables;
`tests/perf/lock-waits.lisp` is the harness).

- **Patience is 2 times the waiting threads, at least 8** (Kevin,
  2026-12-24). With two threads trying, they keep the lock between
  them until a sleeper's patience is used up, so most sleepers wait
  all of it: the 99th centile wait is the patience. At 4 it was 19.5
  ms with 16 writers on the production host, 2.3 times the 8.3 ms of
  the lock with nobody trying; at 2 it is 11.5 ms. With a patience of
  2 and two trying, section 2's measure is met on all three machines.
- **Sixteen trying does not meet it on a machine without free cores**:
  a sleeper that is handed the lock waits for a processor while the
  others spin, and the longest wait was 37 to 89 ms against 11. It
  stays a setting for a machine that has the cores, where it made 2.5
  times the commits with a 99th centile below the plain lock's.
- **With `*lock-tries*` or `*lock-triers*` at 0 a thread still sleeps
  in this lock's queue**, oldest woken first. That is not the lock as
  it was before #10056, which slept in SBCL's mutex, and it is what
  "the plain lock" means in the tables of #10063. It has to be so: a
  thread that binds `*lock-tries*` to 0 beside threads that try is
  only kept from starving by the queue. Measured against the lock as
  it was (`LOCK_PLAIN=1`), with 16 writers, on the two machines where
  that was run: the same commits a second or more, and a 99th centile
  of 3.4 ms against 7.1 (`linux-i7-1`) and 9.1 against 14.4
  (`linux-xen-1`).
- **A wait of 0.35 to 1.8 s in the first measurements was no lock's**:
  the default buffer pool's garbage collections (#10070).

## 12. What the review changed

The whole-branch review (2026-12-24, a fresh reviewer) found, and the
code now has:

- **No interrupt while a thread holds the queue's lock.** A sleeper
  cleared its woken flag with interrupts on; a handler that ran there
  and took the lock could not do the queue's bookkeeping when it let
  go, SBCL signalled, and the mutex stayed held for good (reproduced
  after 438 handler takes). Every use of the queue's lock goes through
  one macro, `with-lock-meta`, with interrupts off; and a release
  frees the mutex whatever its bookkeeping signals.
- **A leaver always wakes the next sleeper.** The code let a woken
  sleeper be unwound between clearing its flag and looking; it then
  had nothing to pass on, and the next sleeper waited for its own
  look. The model let a thread leave only while it waited. It now
  lets one leave before its look too, and finds the lost wake under
  the first rule (section 6).
- **`*lock-patience*` and its floor at NIL are 0**, as the other two
  settings.
- **A memory barrier** after a release and after a join, for the
  machines (ARM64) where a load after a store is not ordered against
  another thread's: each side must see the other's store. Not
  testable here; the 50 ms look covered it.

Stated, not changed: SBCL's deadlock detector no longer sees a thread
asleep on this lock, since it waits on a semaphore and not in the
mutex; a cycle of locks through the manager lock that used to signal
`thread-deadlock` now hangs.

## 13. A reservation that lapses

Decided by Kevin on 2026-12-24, after the review: **a reservation has
a time limit.** The details below are mine, for him to check.

**The problem.** The lock is kept for a sleeper that was passed too
often, and nobody else takes it until that sleeper has. A sleeper that
is stopped meanwhile, in the debugger or in a slow interrupt handler
that does not touch the lock, does not come for it, and every other
thread waits: two threads made 11,600 takes in half a second before,
and none during a 3 s handler in the sleeper. Before #10056 a thread
stopped while it waited in the mutex held nobody up.

**The rule.**

- A reservation is made at a time. A thread that looks at the
  reservation (section 3, step 2), finds the lock kept for another
  take, and finds that reservation older than `*lock-keep*` (seconds;
  NIL: no limit), withdraws it: the reservation **lapses**.
- A take whose reservation lapsed stays in the queue, but a release
  does not look at it: neither to wake it nor to keep the lock for it.
  The oldest sleeper for a release is the oldest that is not lapsed.
- The lapsed take is woken once, at the lapse. When its thread goes on
  again it looks, as any woken sleeper, and with that look it is an
  ordinary sleeper again, as old as it was: its patience is used up,
  so the next release keeps the lock for it.
- The sleeper the lock is kept for waits in the mutex for at most
  `*lock-keep*`, and then looks again; if it gets the mutex after its
  reservation lapsed and the lock is by then kept for another, it lets
  go (the look after the take, as for any thread).

**What it costs.** One pause of `*lock-keep*` for all, each time a
sleeper is handed the lock and does not come. A thread stopped for
good costs that once. A thread that is only slow (a machine with no
free processor) loses that turn and has the next: if it were slower
than the limit every time it would not get the lock by reservation at
all, only by its own looks. So "no thread waits for ever" holds for a
thread that comes for the lock within the limit; the model shows both
halves (a thread stopped for good holds nobody up; a thread that
lapses every time can starve).

**What stays.** A thread stopped while it holds the lock holds
everyone up, as with any lock.

**Checked** in `docs/tla/TriedLock.tla` before the code: threads that
may stop while they wait, for a while or for good, and the lapse as a
step of a thread that looks. `graph-stats` counts the lapses
(`:manager-lock-lapsed`).

**What the model and the measurements added.**

- **A lapse needs a thread that looks.** If every other thread is
  asleep on the lock, the first to look is a sleeper at its own look:
  the pause is then up to `*lock-look*` (50 ms) longer. That look was
  a guard; for this it carries weight, and the model has it for this
  case alone. Without it the model shows two threads asleep for ever
  beside one that is stopped.
- **A lapse wakes the lapsed take and nobody else.** The thread that
  looked goes on to take the lock, or another has it, and a release
  wakes the next sleeper. A wake of the next at the lapse, as first
  written, was caught by no test and is not in the model.
- **The limit is 10 ms.** With the default lock, 16 writers: an idle
  machine (`linux-i7-1`) withdrew no reservation at 5, 10 or 20 ms
  and one in twelve seconds at 2 ms; an overloaded one (`linux-xen-1`
  at load 27) none at 10 and 20 ms, 10 in eight seconds at 5 ms and
  over 200 at 2 ms. The commits a second and the waits were the same
  at every limit and with none.

**What the review of the lapse changed** (a second fresh reviewer, on
this section's code alone):

- **A release wakes the take the lock is kept for**, not the oldest.
  They were one and the same until a take could lapse: an older take
  whose lapse ended between a release's two looks at the queue was
  woken in place of the younger one the lock had just been kept for,
  which then slept on a free lock that nobody might take (reproduced:
  a stall after 15 to 118 lapses with the own look out of reach). The
  model did not see it, because its sleeper saw a reservation without
  being woken; it now sees one only when it looks, and finds this.
- **A lapse wakes the next sleeper as well** as the lapsed take: the
  thread that looked may be unwound or stopped before it takes the
  lock. (The wake removed above for want of a test; this is its
  test.)
- **A mutex let go unrun is a release**: a thread that took it and
  found the lock kept for another wakes as any release does.
- **`*lock-keep*` that is no real number is no limit**: an error in
  its arithmetic struck with the mutex held.
- The model has a rule of its own for a lost wake (`NoLostWake`):
  TLC's deadlock check cannot see a stall beside a stopped thread.

**Stated, not changed:**

- A stopped sleeper that was woken and is not yet owed the lock takes
  every release's wake until its patience is used up and its
  reservation has lapsed. Threads that try are not held up; sleepers
  behind it wait for their own looks meanwhile (47 ms a turn,
  measured, where nobody tries).
- A take made by an interrupt handler of a thread that already sleeps
  on the lock is woken by nobody but its own look: the wakes go to
  the outer take. The engine takes the lock from no handler.
- The limit is wall time on a clock of 1 to 10 ms steps; a garbage
  collection longer than the limit withdraws a reservation.

## 14. Measured at the end

On the final commit (94e9e48), against the lock as it was before
#10056, on the three machines (`docs/perf-baselines.md`, #10063):
with the default, 16 writers have a shorter longest wait on all three
(16, 13 and 15 ms against 23, 18 and 28), a 99th centile of 10.5, 3.3
and 10.4 ms against 8.0, 7.7 and 13.9, and the same commits, 1.3 times
and 1.2 times. Section 2's measure is met on each. No reservation was
withdrawn in any run.
