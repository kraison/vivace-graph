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
(* that stays.  A thread may stop wanting the lock.                        *)
(*                                                                         *)
(* Each rule of the design is a constant, TRUE in the design; with one     *)
(* FALSE the checker must find what the rule is for (check-tried-lock.sh). *)
(*                                                                         *)
(* Not modelled: a sleeper's own look after 50 ms, a take from an          *)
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
          LeaverAlwaysWakes        \* whether or not it was woken itself

MaxPassed == Patience + Cardinality(Threads) + 2

(* --algorithm TriedLock {
variables holder = None,
          queue = << >>,
          reserved = None,
          woken = [t \in Threads |-> FALSE],
          passed = [t \in Threads |-> 0],
          ahead = [t \in Threads |-> 0];

define {
  InQueue(t) == \E i \in 1..Len(queue) : queue[i] = t
  Without(q, t) == SelectSeq(q, LAMBDA x : x # t)
  Cap(n) == IF n < MaxPassed THEN n + 1 ELSE n
}

fair process (thread \in Threads)
  variable saw = None;
{
 want:   while (TRUE) {
           either { await MayStop; goto Done } or { skip };
 peek:     saw := IF LookBeforeTake THEN reserved ELSE None;
 take1:    if (holder = None /\ saw \in {None, self}) {
             holder := self; saw := None;
 look1:      if (LookAfterTake /\ reserved \notin {None, self}) {
               holder := None; goto decide
             } else { goto cs }
           };
 decide:   saw := None;
           either { goto peek } or { skip };
 join:     ahead[self] := Len(queue);
           queue := Append(queue, self);
           passed[self] := 0;
           woken[self] := FALSE;
           if (~JoinThenTry) { goto wait };
 peek2:    either { saw := IF LookBeforeTake THEN reserved ELSE None }
           or { await self \in Leavers; goto leave };
 take2:    if (holder = None /\ saw \in {None, self}) {
             holder := self; saw := None;
 look2:      if (LookAfterTake /\ reserved \notin {None, self}) {
               holder := None; goto wait
             } else {
               queue := Without(queue, self);
               passed[self] := 0; ahead[self] := 0; woken[self] := FALSE;
               if (reserved = self) { reserved := None };
               goto cs
             }
           } else { saw := None };
 wait:     either {
             await woken[self] \/ reserved = self;
             if (reserved = self) { goto mine }
             else { woken[self] := FALSE; goto peek2 }
           } or { await self \in Leavers; goto leave };
 mine:     either {
             await holder = None;
             holder := self;
             reserved := None;
             queue := Without(queue, self);
             passed[self] := 0; ahead[self] := 0; woken[self] := FALSE;
             goto cs
           } or { await self \in Leavers; goto leave };
 leave:    with (owed = LeaverAlwaysWakes \/ woken[self]
                        \/ reserved = self,
                 rest = Without(queue, self)) {
             queue := rest;
             passed[self] := 0; ahead[self] := 0;
             if (reserved = self /\ LeaverDropsReservation) {
               reserved := None
             };
             woken := [t \in Threads |->
                         IF t = self THEN FALSE
                         ELSE IF owed /\ LeaverPassesWake /\ rest # << >>
                                 /\ t = Head(rest) THEN TRUE
                         ELSE woken[t]]
           };
           goto want;
 cs:       passed := [t \in Threads |->
                        IF InQueue(t) /\ t # self THEN Cap(passed[t])
                        ELSE passed[t]];
 rel1:     if (Reserve /\ queue # << >> /\ reserved = None
               /\ passed[Head(queue)] > Patience) {
             reserved := Head(queue)
           };
 rel2:     holder := None;
 rel3:     if (queue # << >>) { woken[Head(queue)] := TRUE }
         }
}
} *)
\* BEGIN TRANSLATION
VARIABLES holder, queue, reserved, woken, passed, ahead, pc

(* define statement *)
InQueue(t) == \E i \in 1..Len(queue) : queue[i] = t
Without(q, t) == SelectSeq(q, LAMBDA x : x # t)
Cap(n) == IF n < MaxPassed THEN n + 1 ELSE n

VARIABLE saw

vars == << holder, queue, reserved, woken, passed, ahead, pc, saw >>

ProcSet == (Threads)

Init == (* Global variables *)
        /\ holder = None
        /\ queue = << >>
        /\ reserved = None
        /\ woken = [t \in Threads |-> FALSE]
        /\ passed = [t \in Threads |-> 0]
        /\ ahead = [t \in Threads |-> 0]
        (* Process thread *)
        /\ saw = [self \in Threads |-> None]
        /\ pc = [self \in ProcSet |-> "want"]

want(self) == /\ pc[self] = "want"
              /\ \/ /\ MayStop
                    /\ pc' = [pc EXCEPT ![self] = "Done"]
                 \/ /\ TRUE
                    /\ pc' = [pc EXCEPT ![self] = "peek"]
              /\ UNCHANGED << holder, queue, reserved, woken, passed, ahead, 
                              saw >>

peek(self) == /\ pc[self] = "peek"
              /\ saw' = [saw EXCEPT ![self] = IF LookBeforeTake THEN reserved ELSE None]
              /\ pc' = [pc EXCEPT ![self] = "take1"]
              /\ UNCHANGED << holder, queue, reserved, woken, passed, ahead >>

take1(self) == /\ pc[self] = "take1"
               /\ IF holder = None /\ saw[self] \in {None, self}
                     THEN /\ holder' = self
                          /\ saw' = [saw EXCEPT ![self] = None]
                          /\ pc' = [pc EXCEPT ![self] = "look1"]
                     ELSE /\ pc' = [pc EXCEPT ![self] = "decide"]
                          /\ UNCHANGED << holder, saw >>
               /\ UNCHANGED << queue, reserved, woken, passed, ahead >>

look1(self) == /\ pc[self] = "look1"
               /\ IF LookAfterTake /\ reserved \notin {None, self}
                     THEN /\ holder' = None
                          /\ pc' = [pc EXCEPT ![self] = "decide"]
                     ELSE /\ pc' = [pc EXCEPT ![self] = "cs"]
                          /\ UNCHANGED holder
               /\ UNCHANGED << queue, reserved, woken, passed, ahead, saw >>

decide(self) == /\ pc[self] = "decide"
                /\ saw' = [saw EXCEPT ![self] = None]
                /\ \/ /\ pc' = [pc EXCEPT ![self] = "peek"]
                   \/ /\ TRUE
                      /\ pc' = [pc EXCEPT ![self] = "join"]
                /\ UNCHANGED << holder, queue, reserved, woken, passed, ahead >>

join(self) == /\ pc[self] = "join"
              /\ ahead' = [ahead EXCEPT ![self] = Len(queue)]
              /\ queue' = Append(queue, self)
              /\ passed' = [passed EXCEPT ![self] = 0]
              /\ woken' = [woken EXCEPT ![self] = FALSE]
              /\ IF ~JoinThenTry
                    THEN /\ pc' = [pc EXCEPT ![self] = "wait"]
                    ELSE /\ pc' = [pc EXCEPT ![self] = "peek2"]
              /\ UNCHANGED << holder, reserved, saw >>

peek2(self) == /\ pc[self] = "peek2"
               /\ \/ /\ saw' = [saw EXCEPT ![self] = IF LookBeforeTake THEN reserved ELSE None]
                     /\ pc' = [pc EXCEPT ![self] = "take2"]
                  \/ /\ self \in Leavers
                     /\ pc' = [pc EXCEPT ![self] = "leave"]
                     /\ saw' = saw
               /\ UNCHANGED << holder, queue, reserved, woken, passed, ahead >>

take2(self) == /\ pc[self] = "take2"
               /\ IF holder = None /\ saw[self] \in {None, self}
                     THEN /\ holder' = self
                          /\ saw' = [saw EXCEPT ![self] = None]
                          /\ pc' = [pc EXCEPT ![self] = "look2"]
                     ELSE /\ saw' = [saw EXCEPT ![self] = None]
                          /\ pc' = [pc EXCEPT ![self] = "wait"]
                          /\ UNCHANGED holder
               /\ UNCHANGED << queue, reserved, woken, passed, ahead >>

look2(self) == /\ pc[self] = "look2"
               /\ IF LookAfterTake /\ reserved \notin {None, self}
                     THEN /\ holder' = None
                          /\ pc' = [pc EXCEPT ![self] = "wait"]
                          /\ UNCHANGED << queue, reserved, woken, passed, 
                                          ahead >>
                     ELSE /\ queue' = Without(queue, self)
                          /\ passed' = [passed EXCEPT ![self] = 0]
                          /\ ahead' = [ahead EXCEPT ![self] = 0]
                          /\ woken' = [woken EXCEPT ![self] = FALSE]
                          /\ IF reserved = self
                                THEN /\ reserved' = None
                                ELSE /\ TRUE
                                     /\ UNCHANGED reserved
                          /\ pc' = [pc EXCEPT ![self] = "cs"]
                          /\ UNCHANGED holder
               /\ saw' = saw

wait(self) == /\ pc[self] = "wait"
              /\ \/ /\ woken[self] \/ reserved = self
                    /\ IF reserved = self
                          THEN /\ pc' = [pc EXCEPT ![self] = "mine"]
                               /\ woken' = woken
                          ELSE /\ woken' = [woken EXCEPT ![self] = FALSE]
                               /\ pc' = [pc EXCEPT ![self] = "peek2"]
                 \/ /\ self \in Leavers
                    /\ pc' = [pc EXCEPT ![self] = "leave"]
                    /\ woken' = woken
              /\ UNCHANGED << holder, queue, reserved, passed, ahead, saw >>

mine(self) == /\ pc[self] = "mine"
              /\ \/ /\ holder = None
                    /\ holder' = self
                    /\ reserved' = None
                    /\ queue' = Without(queue, self)
                    /\ passed' = [passed EXCEPT ![self] = 0]
                    /\ ahead' = [ahead EXCEPT ![self] = 0]
                    /\ woken' = [woken EXCEPT ![self] = FALSE]
                    /\ pc' = [pc EXCEPT ![self] = "cs"]
                 \/ /\ self \in Leavers
                    /\ pc' = [pc EXCEPT ![self] = "leave"]
                    /\ UNCHANGED <<holder, queue, reserved, woken, passed, ahead>>
              /\ saw' = saw

leave(self) == /\ pc[self] = "leave"
               /\ LET owed == LeaverAlwaysWakes \/ woken[self]
                              \/ reserved = self IN
                    LET rest == Without(queue, self) IN
                      /\ queue' = rest
                      /\ passed' = [passed EXCEPT ![self] = 0]
                      /\ ahead' = [ahead EXCEPT ![self] = 0]
                      /\ IF reserved = self /\ LeaverDropsReservation
                            THEN /\ reserved' = None
                            ELSE /\ TRUE
                                 /\ UNCHANGED reserved
                      /\ woken' = [t \in Threads |->
                                     IF t = self THEN FALSE
                                     ELSE IF owed /\ LeaverPassesWake /\ rest # << >>
                                             /\ t = Head(rest) THEN TRUE
                                     ELSE woken[t]]
               /\ pc' = [pc EXCEPT ![self] = "want"]
               /\ UNCHANGED << holder, saw >>

cs(self) == /\ pc[self] = "cs"
            /\ passed' = [t \in Threads |->
                            IF InQueue(t) /\ t # self THEN Cap(passed[t])
                            ELSE passed[t]]
            /\ pc' = [pc EXCEPT ![self] = "rel1"]
            /\ UNCHANGED << holder, queue, reserved, woken, ahead, saw >>

rel1(self) == /\ pc[self] = "rel1"
              /\ IF Reserve /\ queue # << >> /\ reserved = None
                    /\ passed[Head(queue)] > Patience
                    THEN /\ reserved' = Head(queue)
                    ELSE /\ TRUE
                         /\ UNCHANGED reserved
              /\ pc' = [pc EXCEPT ![self] = "rel2"]
              /\ UNCHANGED << holder, queue, woken, passed, ahead, saw >>

rel2(self) == /\ pc[self] = "rel2"
              /\ holder' = None
              /\ pc' = [pc EXCEPT ![self] = "rel3"]
              /\ UNCHANGED << queue, reserved, woken, passed, ahead, saw >>

rel3(self) == /\ pc[self] = "rel3"
              /\ IF queue # << >>
                    THEN /\ woken' = [woken EXCEPT ![Head(queue)] = TRUE]
                    ELSE /\ TRUE
                         /\ woken' = woken
              /\ pc' = [pc EXCEPT ![self] = "want"]
              /\ UNCHANGED << holder, queue, reserved, passed, ahead, saw >>

thread(self) == want(self) \/ peek(self) \/ take1(self) \/ look1(self)
                   \/ decide(self) \/ join(self) \/ peek2(self)
                   \/ take2(self) \/ look2(self) \/ wait(self)
                   \/ mine(self) \/ leave(self) \/ cs(self) \/ rel1(self)
                   \/ rel2(self) \/ rel3(self)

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

\* A reservation is for a thread that sleeps on the lock.
ReservedIsQueued == reserved # None => InQueue(reserved)

\* No thread runs under a lock that is kept for a sleeper.
OnlyTheReserved == \A t \in Threads : pc[t] = "cs" => reserved = None

\* A sleeper is passed at most Patience and once more, and once for each
\* sleeper that was ahead of it.  Checked where nobody leaves: a leaver
\* gives its turn back to chance.
Bounded == \A t \in Threads :
             InQueue(t) => passed[t] <= Patience + 1 + ahead[t]

\* A thread that sleeps on the lock, and does not leave, gets it.
EveryoneGetsIt == \A t \in Threads \ Leavers :
                    (pc[t] = "wait") ~> (pc[t] = "cs")

\* A lost wake shows as a deadlock: a sleeper, a free lock, and nobody left
\* to let go of it.  TLC looks for that when MayStop is TRUE.
=============================================================================
