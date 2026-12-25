----------------------------- MODULE TriedLock -----------------------------
(***************************************************************************)
(* A lock that is tried before a sleep, and that hands itself to a sleeper *)
(* who has been passed too often (#10063; tried-lock.lisp; the design is   *)
(* docs/superpowers/specs/2026-12-24-fair-tried-lock-design.md).           *)
(*                                                                         *)
(* The mutex is one variable, holder.  A thread looks at the reservation,  *)
(* takes the mutex when it is free and not kept for another, and having it *)
(* looks again: a lock reserved in between is let go at once.  A thread    *)
(* that does not get it either tries again or joins the queue and sleeps.  *)
(* A thread that lets go reserves the lock for the oldest sleeper when     *)
(* that one was passed more than Patience times, frees the mutex, and then *)
(* wakes the oldest sleeper.  The threads of Leavers                       *)
(* may leave while they wait (a time limit), and when they have been woken *)
(* and have not looked yet; the others show what a leaver does to a thread *)
(* that stays.  A thread may stop wanting the lock.  The threads of        *)
(* Stoppers may stop while they wait (a debugger, a slow interrupt         *)
(* handler), for a while or for good; a thread that looks withdraws the    *)
(* reservation of a stopped thread (it lapses), and the others go on.      *)
(*                                                                         *)
(* Each rule of the design is a constant, TRUE in the design; with one     *)
(* FALSE the checker must find what the rule is for (check-tried-lock.sh). *)
(*                                                                         *)
(* Not modelled: a sleeper's own look after 50 ms, but where the lock is   *)
(* kept for a stopped thread (every other thread may be asleep, and the    *)
(* lapse needs one that looks); a take from an                             *)
(* interrupt handler of a sleeping thread, code that takes the mutex in    *)
(* the plain way, a thread that holds the lock and takes it again, and how *)
(* many threads may try at a time.                                         *)
(***************************************************************************)
EXTENDS Naturals, Sequences, FiniteSets, TLC

CONSTANTS Threads, None, Patience,
          Leavers,                 \* the threads that may leave a wait
          MayStop,                 \* a thread may stop wanting the lock
          Reserve,                 \* the lock is kept for a starved sleeper
          LookBeforeTake,          \* a reserved lock is not even taken
          LookAfterTake,           \* and is let go when it was taken
          JoinThenTry,             \* a sleeper tries again once it joined
          LeaverDropsReservation,  \* a leaver's reservation goes with it
          LeaverPassesWake,        \* a leaver wakes the next in its place
          LeaverAlwaysWakes,       \* whether or not it was woken itself
          Stoppers,                \* the threads that may stop in a wait
          Resume,                  \* a stopped thread goes on again
          Lapse,                   \* a reservation not taken up is withdrawn
          LapseAnyone,             \* even that of a thread that is only slow
          WakeTheReserved          \* a release wakes the take it is kept for

MaxPassed == Patience + Cardinality(Threads) + 2

(* --algorithm TriedLock {
variables holder = None,
          queue = << >>,
          reserved = None,
          woken = [t \in Threads |-> FALSE],
          passed = [t \in Threads |-> 0],
          ahead = [t \in Threads |-> 0],
          lapsed = [t \in Threads |-> FALSE],
          stopped = [t \in Threads |-> FALSE];

define {
  InQueue(t) == \E i \in 1..Len(queue) : queue[i] = t
  Without(q, t) == SelectSeq(q, LAMBDA x : x # t)
  Cap(n) == IF n < MaxPassed THEN n + 1 ELSE n
  \* The sleepers a release looks at: not those whose reservation lapsed.
  Awake(q, l) == SelectSeq(q, LAMBDA x : ~l[x])
  \* Whom a release wakes: the sleeper the lock is kept for, r, which need
  \* not be the oldest once an older one's lapse is over; else the oldest.
  ToWake(q, l, r) == IF WakeTheReserved /\ r # None THEN r
                   ELSE IF Awake(q, l) # << >> THEN Head(Awake(q, l))
                   ELSE None
}

\* A thread that looks finds the lock kept for a sleeper that has not come
\* for it within the limit.  Time is not modelled: a stopped thread is
\* over the limit, and with LapseAnyone any thread may be.  The lapsed
\* sleeper is woken: it looks, when it goes on, and is a sleeper again.
\* So is the next one: the thread that looked may not go on to take.
macro MaybeLapse() {
  if (Lapse /\ reserved \notin {None, self}
      /\ (stopped[reserved] \/ LapseAnyone)) {
    either {
      with (r = reserved,
            nl = [lapsed EXCEPT ![reserved] = TRUE],
            n = ToWake(queue, nl, None)) {
        lapsed := nl;
        reserved := None;
        woken := [t \in Threads |->
                    IF t = r \/ t = n THEN TRUE ELSE woken[t]]
      }
    } or { await ~stopped[reserved] }
  }
}

fair process (thread \in Threads)
  variable saw = None;
{
 want:   while (TRUE) {
           either { await MayStop; goto Done } or { skip };
 peek:     MaybeLapse();
           saw := IF LookBeforeTake THEN reserved ELSE None;
 take1:    if (holder = None /\ saw \in {None, self}) {
             holder := self; saw := None;
 look1:      if (LookAfterTake /\ reserved \notin {None, self}) {
               holder := None; goto slr1
             } else { goto cs }
           };
 decide:   saw := None;
           either { goto peek } or { skip };
 join:     ahead[self] := Len(queue);
           queue := Append(queue, self);
           passed[self] := 0;
           woken[self] := FALSE;
           if (~JoinThenTry) { goto wait };
 peek2:    either { MaybeLapse();
                    saw := IF LookBeforeTake THEN reserved ELSE None }
           or { await self \in Leavers; goto leave };
 take2:    if (holder = None /\ saw \in {None, self}) {
             holder := self; saw := None;
 look2:      if (LookAfterTake /\ reserved \notin {None, self}) {
               holder := None; goto slr2
             } else {
               queue := Without(queue, self);
               passed[self] := 0; ahead[self] := 0; woken[self] := FALSE;
               lapsed[self] := FALSE;
               if (reserved = self) { reserved := None };
               goto cs
             }
           } else { saw := None };
 \* A sleeper sees that the lock is kept for it when it looks: after a
 \* wake, not while it sleeps.
 chk:      if (reserved = self) { goto mine };
 wait:     either {
             await woken[self];
             woken[self] := FALSE; lapsed[self] := FALSE;
             goto peek2
           } or { await self \in Leavers; goto leave }
             or { await self \in Stoppers; stopped[self] := TRUE;
                  goto paused }
             \* Its own look after a while: modelled where a lapse is due,
             \* which nobody else may be awake to see.
             or { await Lapse /\ reserved \notin {None, self}
                        /\ stopped[reserved];
                  goto peek2 };
 mine:     either {
             \* In the mutex.  After a lapse the lock may be free of any
             \* reservation, or kept for another: then it is not taken.
             await holder = None /\ reserved \in {None, self};
             holder := self;
             if (reserved = self) { reserved := None };
             queue := Without(queue, self);
             passed[self] := 0; ahead[self] := 0; woken[self] := FALSE;
             lapsed[self] := FALSE;
             goto cs
           } or { await reserved # self; lapsed[self] := FALSE; goto peek2 }
             or { await self \in Leavers; goto leave }
             or { await self \in Stoppers; stopped[self] := TRUE;
                  goto pausedm };
 leave:    with (owed = LeaverAlwaysWakes \/ woken[self]
                        \/ reserved = self,
                 rest = Without(queue, self),
                 n = ToWake(Without(queue, self), lapsed,
                          IF reserved = self THEN None ELSE reserved)) {
             queue := rest;
             passed[self] := 0; ahead[self] := 0;
             lapsed[self] := FALSE;
             if (reserved = self /\ LeaverDropsReservation) {
               reserved := None
             };
             woken := [t \in Threads |->
                         IF t = self THEN FALSE
                         ELSE IF owed /\ LeaverPassesWake /\ t = n THEN TRUE
                         ELSE woken[t]]
           };
           goto want;
 paused:   either { goto paused }
           or { await Resume; stopped[self] := FALSE; goto wait };
 pausedm:  either { goto pausedm }
           or { await Resume; stopped[self] := FALSE; goto mine };
 \* A mutex let go without a run under it is a release too: it wakes.
 slr1:     with (n = ToWake(queue, lapsed, reserved)) {
             if (n # None) { woken[n] := TRUE }
           };
           goto decide;
 slr2:     with (n = ToWake(queue, lapsed, reserved)) {
             if (n # None) { woken[n] := TRUE }
           };
           goto chk;
 cs:       passed := [t \in Threads |->
                        IF InQueue(t) /\ t # self THEN Cap(passed[t])
                        ELSE passed[t]];
 rel1:     with (aw = Awake(queue, lapsed)) {
             if (Reserve /\ aw # << >> /\ reserved = None
                 /\ passed[Head(aw)] > Patience) {
               reserved := Head(aw)
             }
           };
 rel2:     holder := None;
 rel3:     with (n = ToWake(queue, lapsed, reserved)) {
             if (n # None) { woken[n] := TRUE }
           }
         }
}
} *)
\* BEGIN TRANSLATION
VARIABLES holder, queue, reserved, woken, passed, ahead, lapsed, stopped, pc

(* define statement *)
InQueue(t) == \E i \in 1..Len(queue) : queue[i] = t
Without(q, t) == SelectSeq(q, LAMBDA x : x # t)
Cap(n) == IF n < MaxPassed THEN n + 1 ELSE n

Awake(q, l) == SelectSeq(q, LAMBDA x : ~l[x])


ToWake(q, l, r) == IF WakeTheReserved /\ r # None THEN r
                 ELSE IF Awake(q, l) # << >> THEN Head(Awake(q, l))
                 ELSE None

VARIABLE saw

vars == << holder, queue, reserved, woken, passed, ahead, lapsed, stopped, pc,
           saw >>

ProcSet == (Threads)

Init == (* Global variables *)
        /\ holder = None
        /\ queue = << >>
        /\ reserved = None
        /\ woken = [t \in Threads |-> FALSE]
        /\ passed = [t \in Threads |-> 0]
        /\ ahead = [t \in Threads |-> 0]
        /\ lapsed = [t \in Threads |-> FALSE]
        /\ stopped = [t \in Threads |-> FALSE]
        (* Process thread *)
        /\ saw = [self \in Threads |-> None]
        /\ pc = [self \in ProcSet |-> "want"]

want(self) == /\ pc[self] = "want"
              /\ \/ /\ MayStop
                    /\ pc' = [pc EXCEPT ![self] = "Done"]
                 \/ /\ TRUE
                    /\ pc' = [pc EXCEPT ![self] = "peek"]
              /\ UNCHANGED << holder, queue, reserved, woken, passed, ahead,
                              lapsed, stopped, saw >>

peek(self) == /\ pc[self] = "peek"
              /\ IF Lapse /\ reserved \notin {None, self}
                    /\ (stopped[reserved] \/ LapseAnyone)
                    THEN /\ \/ /\ LET r == reserved IN
                                    LET nl == [lapsed EXCEPT ![reserved] = TRUE] IN
                                      LET n == ToWake(queue, nl, None) IN
                                        /\ lapsed' = nl
                                        /\ reserved' = None
                                        /\ woken' = [t \in Threads |->
                                                       IF t = r \/ t = n THEN TRUE ELSE woken[t]]
                            \/ /\ ~stopped[reserved]
                               /\ UNCHANGED <<reserved, woken, lapsed>>
                    ELSE /\ TRUE
                         /\ UNCHANGED << reserved, woken, lapsed >>
              /\ saw' = [saw EXCEPT ![self] = IF LookBeforeTake THEN reserved' ELSE None]
              /\ pc' = [pc EXCEPT ![self] = "take1"]
              /\ UNCHANGED << holder, queue, passed, ahead, stopped >>

take1(self) == /\ pc[self] = "take1"
               /\ IF holder = None /\ saw[self] \in {None, self}
                     THEN /\ holder' = self
                          /\ saw' = [saw EXCEPT ![self] = None]
                          /\ pc' = [pc EXCEPT ![self] = "look1"]
                     ELSE /\ pc' = [pc EXCEPT ![self] = "decide"]
                          /\ UNCHANGED << holder, saw >>
               /\ UNCHANGED << queue, reserved, woken, passed, ahead, lapsed,
                               stopped >>

look1(self) == /\ pc[self] = "look1"
               /\ IF LookAfterTake /\ reserved \notin {None, self}
                     THEN /\ holder' = None
                          /\ pc' = [pc EXCEPT ![self] = "slr1"]
                     ELSE /\ pc' = [pc EXCEPT ![self] = "cs"]
                          /\ UNCHANGED holder
               /\ UNCHANGED << queue, reserved, woken, passed, ahead, lapsed,
                               stopped, saw >>

decide(self) == /\ pc[self] = "decide"
                /\ saw' = [saw EXCEPT ![self] = None]
                /\ \/ /\ pc' = [pc EXCEPT ![self] = "peek"]
                   \/ /\ TRUE
                      /\ pc' = [pc EXCEPT ![self] = "join"]
                /\ UNCHANGED << holder, queue, reserved, woken, passed, ahead,
                                lapsed, stopped >>

join(self) == /\ pc[self] = "join"
              /\ ahead' = [ahead EXCEPT ![self] = Len(queue)]
              /\ queue' = Append(queue, self)
              /\ passed' = [passed EXCEPT ![self] = 0]
              /\ woken' = [woken EXCEPT ![self] = FALSE]
              /\ IF ~JoinThenTry
                    THEN /\ pc' = [pc EXCEPT ![self] = "wait"]
                    ELSE /\ pc' = [pc EXCEPT ![self] = "peek2"]
              /\ UNCHANGED << holder, reserved, lapsed, stopped, saw >>

peek2(self) == /\ pc[self] = "peek2"
               /\ \/ /\ IF Lapse /\ reserved \notin {None, self}
                           /\ (stopped[reserved] \/ LapseAnyone)
                           THEN /\ \/ /\ LET r == reserved IN
                                           LET nl == [lapsed EXCEPT ![reserved] = TRUE] IN
                                             LET n == ToWake(queue, nl, None) IN
                                               /\ lapsed' = nl
                                               /\ reserved' = None
                                               /\ woken' = [t \in Threads |->
                                                              IF t = r \/ t = n THEN TRUE ELSE woken[t]]
                                   \/ /\ ~stopped[reserved]
                                      /\ UNCHANGED <<reserved, woken, lapsed>>
                           ELSE /\ TRUE
                                /\ UNCHANGED << reserved, woken, lapsed >>
                     /\ saw' = [saw EXCEPT ![self] = IF LookBeforeTake THEN reserved' ELSE None]
                     /\ pc' = [pc EXCEPT ![self] = "take2"]
                  \/ /\ self \in Leavers
                     /\ pc' = [pc EXCEPT ![self] = "leave"]
                     /\ UNCHANGED <<reserved, woken, lapsed, saw>>
               /\ UNCHANGED << holder, queue, passed, ahead, stopped >>

take2(self) == /\ pc[self] = "take2"
               /\ IF holder = None /\ saw[self] \in {None, self}
                     THEN /\ holder' = self
                          /\ saw' = [saw EXCEPT ![self] = None]
                          /\ pc' = [pc EXCEPT ![self] = "look2"]
                     ELSE /\ saw' = [saw EXCEPT ![self] = None]
                          /\ pc' = [pc EXCEPT ![self] = "chk"]
                          /\ UNCHANGED holder
               /\ UNCHANGED << queue, reserved, woken, passed, ahead, lapsed,
                               stopped >>

look2(self) == /\ pc[self] = "look2"
               /\ IF LookAfterTake /\ reserved \notin {None, self}
                     THEN /\ holder' = None
                          /\ pc' = [pc EXCEPT ![self] = "slr2"]
                          /\ UNCHANGED << queue, reserved, woken, passed,
                                          ahead, lapsed >>
                     ELSE /\ queue' = Without(queue, self)
                          /\ passed' = [passed EXCEPT ![self] = 0]
                          /\ ahead' = [ahead EXCEPT ![self] = 0]
                          /\ woken' = [woken EXCEPT ![self] = FALSE]
                          /\ lapsed' = [lapsed EXCEPT ![self] = FALSE]
                          /\ IF reserved = self
                                THEN /\ reserved' = None
                                ELSE /\ TRUE
                                     /\ UNCHANGED reserved
                          /\ pc' = [pc EXCEPT ![self] = "cs"]
                          /\ UNCHANGED holder
               /\ UNCHANGED << stopped, saw >>

chk(self) == /\ pc[self] = "chk"
             /\ IF reserved = self
                   THEN /\ pc' = [pc EXCEPT ![self] = "mine"]
                   ELSE /\ pc' = [pc EXCEPT ![self] = "wait"]
             /\ UNCHANGED << holder, queue, reserved, woken, passed, ahead,
                             lapsed, stopped, saw >>

wait(self) == /\ pc[self] = "wait"
              /\ \/ /\ woken[self]
                    /\ woken' = [woken EXCEPT ![self] = FALSE]
                    /\ lapsed' = [lapsed EXCEPT ![self] = FALSE]
                    /\ pc' = [pc EXCEPT ![self] = "peek2"]
                    /\ UNCHANGED stopped
                 \/ /\ self \in Leavers
                    /\ pc' = [pc EXCEPT ![self] = "leave"]
                    /\ UNCHANGED <<woken, lapsed, stopped>>
                 \/ /\ self \in Stoppers
                    /\ stopped' = [stopped EXCEPT ![self] = TRUE]
                    /\ pc' = [pc EXCEPT ![self] = "paused"]
                    /\ UNCHANGED <<woken, lapsed>>
                 \/ /\ Lapse /\ reserved \notin {None, self}
                       /\ stopped[reserved]
                    /\ pc' = [pc EXCEPT ![self] = "peek2"]
                    /\ UNCHANGED <<woken, lapsed, stopped>>
              /\ UNCHANGED << holder, queue, reserved, passed, ahead, saw >>

mine(self) == /\ pc[self] = "mine"
              /\ \/ /\ holder = None /\ reserved \in {None, self}
                    /\ holder' = self
                    /\ IF reserved = self
                          THEN /\ reserved' = None
                          ELSE /\ TRUE
                               /\ UNCHANGED reserved
                    /\ queue' = Without(queue, self)
                    /\ passed' = [passed EXCEPT ![self] = 0]
                    /\ ahead' = [ahead EXCEPT ![self] = 0]
                    /\ woken' = [woken EXCEPT ![self] = FALSE]
                    /\ lapsed' = [lapsed EXCEPT ![self] = FALSE]
                    /\ pc' = [pc EXCEPT ![self] = "cs"]
                    /\ UNCHANGED stopped
                 \/ /\ reserved # self
                    /\ lapsed' = [lapsed EXCEPT ![self] = FALSE]
                    /\ pc' = [pc EXCEPT ![self] = "peek2"]
                    /\ UNCHANGED <<holder, queue, reserved, woken, passed, ahead, stopped>>
                 \/ /\ self \in Leavers
                    /\ pc' = [pc EXCEPT ![self] = "leave"]
                    /\ UNCHANGED <<holder, queue, reserved, woken, passed, ahead, lapsed, stopped>>
                 \/ /\ self \in Stoppers
                    /\ stopped' = [stopped EXCEPT ![self] = TRUE]
                    /\ pc' = [pc EXCEPT ![self] = "pausedm"]
                    /\ UNCHANGED <<holder, queue, reserved, woken, passed, ahead, lapsed>>
              /\ saw' = saw

leave(self) == /\ pc[self] = "leave"
               /\ LET owed == LeaverAlwaysWakes \/ woken[self]
                              \/ reserved = self IN
                    LET rest == Without(queue, self) IN
                      LET n == ToWake(Without(queue, self), lapsed,
                                    IF reserved = self THEN None ELSE reserved) IN
                        /\ queue' = rest
                        /\ passed' = [passed EXCEPT ![self] = 0]
                        /\ ahead' = [ahead EXCEPT ![self] = 0]
                        /\ lapsed' = [lapsed EXCEPT ![self] = FALSE]
                        /\ IF reserved = self /\ LeaverDropsReservation
                              THEN /\ reserved' = None
                              ELSE /\ TRUE
                                   /\ UNCHANGED reserved
                        /\ woken' = [t \in Threads |->
                                       IF t = self THEN FALSE
                                       ELSE IF owed /\ LeaverPassesWake /\ t = n THEN TRUE
                                       ELSE woken[t]]
               /\ pc' = [pc EXCEPT ![self] = "want"]
               /\ UNCHANGED << holder, stopped, saw >>

paused(self) == /\ pc[self] = "paused"
                /\ \/ /\ pc' = [pc EXCEPT ![self] = "paused"]
                      /\ UNCHANGED stopped
                   \/ /\ Resume
                      /\ stopped' = [stopped EXCEPT ![self] = FALSE]
                      /\ pc' = [pc EXCEPT ![self] = "wait"]
                /\ UNCHANGED << holder, queue, reserved, woken, passed, ahead,
                                lapsed, saw >>

pausedm(self) == /\ pc[self] = "pausedm"
                 /\ \/ /\ pc' = [pc EXCEPT ![self] = "pausedm"]
                       /\ UNCHANGED stopped
                    \/ /\ Resume
                       /\ stopped' = [stopped EXCEPT ![self] = FALSE]
                       /\ pc' = [pc EXCEPT ![self] = "mine"]
                 /\ UNCHANGED << holder, queue, reserved, woken, passed, ahead,
                                 lapsed, saw >>

slr1(self) == /\ pc[self] = "slr1"
              /\ LET n == ToWake(queue, lapsed, reserved) IN
                   IF n # None
                      THEN /\ woken' = [woken EXCEPT ![n] = TRUE]
                      ELSE /\ TRUE
                           /\ woken' = woken
              /\ pc' = [pc EXCEPT ![self] = "decide"]
              /\ UNCHANGED << holder, queue, reserved, passed, ahead, lapsed,
                              stopped, saw >>

slr2(self) == /\ pc[self] = "slr2"
              /\ LET n == ToWake(queue, lapsed, reserved) IN
                   IF n # None
                      THEN /\ woken' = [woken EXCEPT ![n] = TRUE]
                      ELSE /\ TRUE
                           /\ woken' = woken
              /\ pc' = [pc EXCEPT ![self] = "chk"]
              /\ UNCHANGED << holder, queue, reserved, passed, ahead, lapsed,
                              stopped, saw >>

cs(self) == /\ pc[self] = "cs"
            /\ passed' = [t \in Threads |->
                            IF InQueue(t) /\ t # self THEN Cap(passed[t])
                            ELSE passed[t]]
            /\ pc' = [pc EXCEPT ![self] = "rel1"]
            /\ UNCHANGED << holder, queue, reserved, woken, ahead, lapsed,
                            stopped, saw >>

rel1(self) == /\ pc[self] = "rel1"
              /\ LET aw == Awake(queue, lapsed) IN
                   IF Reserve /\ aw # << >> /\ reserved = None
                      /\ passed[Head(aw)] > Patience
                      THEN /\ reserved' = Head(aw)
                      ELSE /\ TRUE
                           /\ UNCHANGED reserved
              /\ pc' = [pc EXCEPT ![self] = "rel2"]
              /\ UNCHANGED << holder, queue, woken, passed, ahead, lapsed,
                              stopped, saw >>

rel2(self) == /\ pc[self] = "rel2"
              /\ holder' = None
              /\ pc' = [pc EXCEPT ![self] = "rel3"]
              /\ UNCHANGED << queue, reserved, woken, passed, ahead, lapsed,
                              stopped, saw >>

rel3(self) == /\ pc[self] = "rel3"
              /\ LET n == ToWake(queue, lapsed, reserved) IN
                   IF n # None
                      THEN /\ woken' = [woken EXCEPT ![n] = TRUE]
                      ELSE /\ TRUE
                           /\ woken' = woken
              /\ pc' = [pc EXCEPT ![self] = "want"]
              /\ UNCHANGED << holder, queue, reserved, passed, ahead, lapsed,
                              stopped, saw >>

thread(self) == want(self) \/ peek(self) \/ take1(self) \/ look1(self)
                   \/ decide(self) \/ join(self) \/ peek2(self)
                   \/ take2(self) \/ look2(self) \/ chk(self) \/ wait(self)
                   \/ mine(self) \/ leave(self) \/ paused(self)
                   \/ pausedm(self) \/ slr1(self) \/ slr2(self) \/ cs(self)
                   \/ rel1(self) \/ rel2(self) \/ rel3(self)

(* Allow infinite stuttering to prevent deadlock on termination. *)
Terminating == /\ \A self \in ProcSet: pc[self] = "Done"
               /\ UNCHANGED vars

Next == (\E self \in Threads: thread(self))
           \/ Terminating

Spec == /\ Init /\ [][Next]_vars
        /\ \A self \in Threads : WF_vars(thread(self))

Termination == <>(\A self \in ProcSet: pc[self] = "Done")

\* END TRANSLATION

(***************************************************************************)
(* The rules.                                                              *)
(***************************************************************************)
Holding == {"look1", "look2", "cs", "rel1", "rel2"}

\* Whoever is at a step that holds the mutex is its holder: one at a time.
OneHolder == \A t \in Threads : pc[t] \in Holding => holder = t

\* A reservation is for a thread that sleeps on the lock, and whose last
\* reservation did not lapse without its looking since.
ReservedIsQueued == reserved # None =>
                      InQueue(reserved) /\ ~lapsed[reserved]

\* Only a sleeper's reservation lapses.
LapsedIsQueued == \A t \in Threads : lapsed[t] => InQueue(t)

\* No thread runs under a lock that is kept for a sleeper.
OnlyTheReserved == \A t \in Threads : pc[t] = "cs" => reserved = None

\* A sleeper is passed at most Patience and once more, and once for each
\* sleeper that was ahead of it.  Checked where nobody leaves: a leaver
\* gives its turn back to chance.
Bounded == \A t \in Threads :
             InQueue(t) => passed[t] <= Patience + 1 + ahead[t]

\* A thread that sleeps on the lock, and does not leave or stop, gets it.
EveryoneGetsIt == \A t \in Threads \ (Leavers \cup Stoppers) :
                    (pc[t] = "wait") ~> (pc[t] = "cs")

\* No lost wake.  When no thread is at a step it can take by itself
\* (all asleep, stopped or done) and one sleeps, then a sleeper has been
\* woken or may leave, or a lapse is due that a sleeper's own look sees,
\* or a stopped thread goes on.  TLC's own deadlock check does not see a
\* stall beside a stopped thread, which can always stay stopped.
Idle(t) == pc[t] \in {"wait", "paused", "pausedm", "Done"}
NoLostWake ==
  (\A t \in Threads : Idle(t)) =>
    \/ \A t \in Threads : pc[t] # "wait"
    \/ \E t \in Threads : pc[t] = "wait" /\ (woken[t] \/ t \in Leavers)
    \/ Lapse /\ reserved # None /\ stopped[reserved]
    \/ Resume /\ \E t \in Threads : pc[t] \in {"paused", "pausedm"}

\* A lost wake shows as a deadlock too: a sleeper, a free lock, and nobody left
\* to let go of it.  TLC looks for that when MayStop is TRUE.
=============================================================================
