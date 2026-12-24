# A tried lock that does not starve a sleeper

GH #10063, after #10056. Designed 2026-12-24 with Kevin: his are the
decisions of section 1. Not yet approved; nothing here is built. It
replaces the inside of `tried-lock.lisp` on the branch
`manager-lock-10056`, which is not merged.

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
time the lock is taken by a thread that did not hold it), a **queue**
of the threads asleep on it, oldest first, and a **reservation**: the
one sleeper, if any, that the lock is being kept for.

**A thread that wants the lock:**

1. Holds it already: goes on.
2. No reservation, or the reservation is its own: tries once. Got it:
   goes on.
3. May try (`*lock-triers*`, as now): tries up to `*lock-tries*` times.
   While the lock is reserved for another thread it does not take it,
   even if it is free.
4. Goes to sleep: joins the queue's end with the turn count of that
   moment, and waits to be woken. Woken, it goes back to step 2, and
   keeps its place and its turn count while it is in the queue.

**A thread that lets go of the lock**, when the queue is not empty:

- If the oldest sleeper has been passed more than `*lock-patience*`
  times (turns now, less turns when it joined) and nothing is
  reserved: the lock is **reserved** for it.
- It wakes the oldest sleeper either way. A sleeper woken without a
  reservation competes like anyone, and mostly loses to a thread that
  is trying; that is what its patience counts.

**A sleeper for whom the lock is reserved** takes the mutex and waits
in it if it must: only one thread can have got in ahead of it, one
that looked for a reservation just before it was made. Then it clears
the reservation and leaves the queue.

**A sleeper that leaves without the lock** leaves the queue. If the
lock was reserved for it, the reservation goes; and in either case, if
it had been woken, it wakes the next oldest sleeper in its place, with
a reservation if that one is owed it.

- **`*lock-patience*`**: 4 times the number of threads waiting when
  the sleeper joined, and at least 16. In turns, not in time: a lock
  held for 200 us by 16 threads makes everyone wait 3 ms with no
  starvation at all, so a bound in time (Go's is 1 ms) would have this
  lock handing over at every turn, which is the plain lock again.
- **The queue and the reservation have a lock of their own**, held for
  a few instructions and never while the main lock is waited for. A
  release looks at the queue only when a counter says it is not empty.
- **`*lock-triers*` and `*lock-tries*` stay**, exported, with the same
  meaning. With no starvation to fear, the default limit is raised
  only on the numbers (section 7); finding it without a setting is
  still #10063's other half.
- **`graph-stats`** gains `:manager-lock-handed`: how often the lock
  was reserved for a sleeper.

## 4. Why the mutex stays

Handing a lock to a chosen thread usually means the lock is one's own
word of memory and the queue its only way in. Here the mutex is kept
and the reservation only says who may take it next. That costs one
possible pass (the thread that looked before the reservation was
made), and it keeps everything that takes the same mutex in the plain
way correct, with no new owner bookkeeping: the engine's tests that
ask `holding-mutex-p`, and the plain arm on the other Lisps.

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
release the lock for ever, each of which may try, sleep, be woken, and
leave at any step while it waits; the reservation; the one late taker.
Checked:

- two threads never hold the lock together;
- a reservation is always for a thread in the queue, and is gone once
  that thread has the lock or has left;
- if the lock is free and a thread sleeps, some thread has been woken
  or holds a reservation (no lost wake);
- a sleeper is passed at most its patience and one more time before it
  has the lock, unless it leaves;
- with fair scheduling, every thread that keeps wanting the lock gets
  it.

And, as in the commit's model, each rule broken on purpose once, to
see that the model can fail: no reservation; a leaver that keeps its
reservation; a leaver that swallows its wake.

## 7. Tests and measurements

1. The tests of `tests/tried-lock-tests.lisp` stay and hold: exclusion,
   recursion, every way out, the limits, the counts.
2. **A sleeper is handed the lock**: threads that try for ever and one
   that may only sleep; it has the lock within its patience and two
   turns, counted in turns, not in time; `:manager-lock-handed` grows.
3. **A reserved lock is not taken by a thread that tries**, and is by
   the one it is for.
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
   least 16.
2. The measure of section 2: the longest wait within twice the plain
   lock's, the rate within a tenth of today's branch.
3. A sleeper woken without a reservation competes and may lose; only
   the reservation is a promise.
4. The default of `*lock-triers*` is chosen from section 7's numbers,
   and is brought to Kevin with them.
