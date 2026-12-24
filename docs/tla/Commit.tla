------------------------------- MODULE Commit -------------------------------
(***************************************************************************)
(* One store's commits: what a transaction leaves behind when something    *)
(* stops it part way (#10029).                                             *)
(*                                                                         *)
(* A transaction writes four places, one step each: a node, a view's row,  *)
(* the view's total, and the highest id applied.  Every transaction writes *)
(* the same node, so each place shows which transaction wrote it last.     *)
(* Its log file is named before the first of them, and marked after the    *)
(* last.                                                                   *)
(*                                                                         *)
(* What can go wrong is a set, Causes:                                     *)
(*  - "data": the application's code fails on a transaction's data, and    *)
(*    fails again each time it is run on it;                               *)
(*  - "code": that code may be another at the next open;                   *)
(*  - "stop": a time limit, or the end of the thread, at any step;         *)
(*  - "room": a file that must grow, or be opened, cannot for a while;     *)
(*  - "fault": any step on the disk fails, for no reason known before;     *)
(*  - "kill": the process ends, between any two steps.                     *)
(*                                                                         *)
(* Not modelled: a power loss that loses writes the system had accepted,   *)
(* a slave's or a peer's apply, a store with no log file.                  *)
(***************************************************************************)
EXTENDS Naturals, FiniteSets, TLC

CONSTANTS
  Clients,      \* the threads that commit
  MaxTx,        \* the ids there are
  Causes,
  Limit,        \* faults and kills in one run; 0: any number
  \* The design:
  PlanFirst,    \* run the application's code before the file is named
  RoomFirst,    \* take the room, and open the files, before it is named
  HoldStops,    \* hold time limits off from there to the mark
  OnFailure,    \* "go on"; "repair": answer with an error, admit nobody
                \* and do it again; "finish": the same, and answer "ok"
  UndoOrFinish, \* a file that is named and cannot be withdrawn counts
                \* as a commit
  MarkedFirst,  \* no commit while an older file is unmarked
  SetTotals,    \* a total is set, not added to
  SetAside      \* an open sets aside a view whose code fails

VARIABLES
  node, row, times, highest,   \* times[t]: how often t is in the total
  aside,        \* is the view set aside?
  file,         \* the log files: none, named or marked
  sent,         \* what the replication log holds, so a slave can have it
  store,        \* open, stuck, dead or replay
  lock,         \* who holds the manager lock, or "-"
  pc, cur,      \* where each client is, and the id it has
  at,           \* the next step of the apply, the redo or the replay
  owed,         \* the transaction a stuck store or a replay is to finish
  next,         \* the next id
  bad, short, hits,
  done,         \* the transactions that took effect
  ans           \* what each caller was told

places == <<node, row, times, highest, aside>>
files  == <<file, sent>>
env    == <<bad, short, hits>>
vars   == <<places, files, store, lock, pc, cur, at, owed, next, env,
            done, ans>>

Tx == 1..MaxTx
Max(S) == IF S = {} THEN 0 ELSE CHOOSE x \in S : \A y \in S : y <= x
Min(S) == CHOOSE x \in S : \A y \in S : x <= y
Named == {t \in Tx : file[t] = "named"}
Can(cause) == cause \in Causes
Hit == /\ Limit = 0 \/ hits < Limit
       /\ hits' = IF Limit = 0 THEN 0 ELSE hits + 1
Fault == Can("fault") /\ Hit

Init ==
  /\ node = 0 /\ row = 0 /\ times = [t \in Tx |-> 0] /\ highest = 0
  /\ aside = FALSE
  /\ file = [t \in Tx |-> "none"] /\ sent = {}
  /\ store = "open" /\ lock = "-"
  /\ pc = [c \in Clients |-> "idle"] /\ cur = [c \in Clients |-> 0]
  /\ at = 0 /\ owed = 0 /\ next = 1
  /\ bad \in IF Can("data") THEN SUBSET Tx ELSE {{}}
  /\ short = FALSE /\ hits = 0
  /\ done = {} /\ ans = [t \in Tx |-> "none"]

----------------------------------------------------------------------------
\* The four steps of an apply, a redo and a replay.
Write(i, t) ==
  /\ node' = IF i = 1 THEN t ELSE node
  /\ row' = IF i = 2 /\ ~aside THEN t ELSE row
  /\ times' = IF i = 3 /\ ~aside
              THEN [times EXCEPT ![t] =
                      IF SetTotals \/ @ = 0 THEN 1 ELSE 2]
              ELSE times
  /\ highest' = IF i = 4 /\ t > highest THEN t ELSE highest
  /\ UNCHANGED aside

CodeFails(t) == t \in bad /\ ~aside

\* A step that cannot be done now.  Room taken first is there.
CannotDo(i, t) == \/ i = 2 /\ CodeFails(t)
                  \/ short /\ ~RoomFirst

----------------------------------------------------------------------------
\* A commit, under the manager lock from TakeLock to Unlock.  An id that
\* was refused can be given again after a restart (FreshIds: nothing has
\* it), and is then another transaction's.
TakeLock(c) ==
  /\ pc[c] = "idle" /\ store = "open" /\ lock = "-" /\ next <= MaxTx
  /\ lock' = c
  /\ pc' = [pc EXCEPT ![c] = "check"]
  /\ cur' = [cur EXCEPT ![c] = next]
  /\ next' = next + 1
  /\ ans' = [ans EXCEPT ![next] = "none"]
  /\ UNCHANGED <<places, files, store, at, owed, env, done>>

Answer(c, a) ==
  /\ ans' = [ans EXCEPT ![cur[c]] = a]
  /\ lock' = "-"
  /\ pc' = [pc EXCEPT ![c] = "idle"]
  /\ cur' = [cur EXCEPT ![c] = 0]

\* Nothing is named yet: any failure, and a stop, refuses the commit.
Refuse(c) ==
  /\ pc[c] = "check"
  /\ \/ PlanFirst /\ CodeFails(cur[c]) /\ UNCHANGED hits
     \/ RoomFirst /\ short /\ UNCHANGED hits
     \/ MarkedFirst /\ Named # {} /\ Fault
     \/ Can("stop") /\ UNCHANGED hits
     \/ Fault
  /\ Answer(c, "error")
  /\ UNCHANGED <<places, files, store, at, owed, next, bad, short, done>>

MarkOlder(c) ==
  /\ pc[c] = "check" /\ MarkedFirst /\ Named # {}
  /\ file' = [t \in Tx |-> IF t \in Named THEN "marked" ELSE file[t]]
  /\ UNCHANGED <<places, sent, store, lock, pc, cur, at, owed, next, env,
                 done, ans>>

Name(c) ==
  /\ pc[c] = "check"
  /\ PlanFirst => ~CodeFails(cur[c])
  /\ RoomFirst => ~short
  /\ MarkedFirst => Named = {}
  /\ file' = [file EXCEPT ![cur[c]] = "named"]
  /\ pc' = [pc EXCEPT ![c] = "send"]
  /\ UNCHANGED <<places, sent, store, lock, cur, at, owed, next, env,
                 done, ans>>

\* The append to the replication log: the last step that can refuse.
Send(c) ==
  /\ pc[c] = "send"
  /\ sent' = sent \cup {cur[c]}
  /\ done' = done \cup {cur[c]}
  /\ pc' = [pc EXCEPT ![c] = "apply"]
  /\ at' = 1
  /\ UNCHANGED <<places, file, store, lock, cur, owed, next, env, ans>>

\* It failed, and the name is taken back.
Withdraw(c) ==
  /\ pc[c] = "send"
  /\ \/ Fault
     \/ Can("stop") /\ ~HoldStops /\ UNCHANGED hits
  /\ file' = [file EXCEPT ![cur[c]] = "none"]
  /\ Answer(c, "error")
  /\ UNCHANGED <<places, sent, store, at, owed, next, bad, short, done>>

\* It failed, and the name cannot be taken back either.
WithdrawFails(c) ==
  /\ pc[c] = "send" /\ Fault
  /\ IF UndoOrFinish
     THEN /\ store' = "stuck" /\ owed' = cur[c] /\ at' = 0
          /\ done' = done \cup {cur[c]}
          /\ Answer(c, "ok")
     ELSE /\ Answer(c, "error")
          /\ UNCHANGED <<store, owed, at, done>>
  /\ UNCHANGED <<places, files, next, bad, short>>

Apply(c) ==
  /\ pc[c] = "apply" /\ ~CannotDo(at, cur[c])
  /\ Write(at, cur[c])
  /\ IF at = 4 THEN pc' = [pc EXCEPT ![c] = "mark"] /\ at' = 0
               ELSE at' = at + 1 /\ UNCHANGED pc
  /\ UNCHANGED <<files, store, lock, cur, owed, next, env, done, ans>>

Leave(c, a) ==
  /\ IF OnFailure = "go on"
     THEN UNCHANGED <<store, owed>>
     ELSE store' = "stuck" /\ owed' = cur[c]
  /\ at' = 0
  /\ Answer(c, IF a = "error" /\ OnFailure = "finish" THEN "ok" ELSE a)

ApplyFails(c) ==
  /\ pc[c] = "apply"
  /\ \/ CannotDo(at, cur[c]) /\ UNCHANGED hits
     \/ Fault
  /\ Leave(c, "error")
  /\ UNCHANGED <<places, files, next, bad, short, done>>

ApplyStopped(c) ==
  /\ pc[c] = "apply" /\ Can("stop") /\ ~HoldStops
  /\ Leave(c, "stopped")
  /\ UNCHANGED <<places, files, next, env, done>>

Mark(c) ==
  /\ pc[c] = "mark"
  /\ \/ file' = [file EXCEPT ![cur[c]] = "marked"] /\ UNCHANGED hits
     \/ UNCHANGED file /\ Fault
  /\ pc' = [pc EXCEPT ![c] = "unlock"]
  /\ UNCHANGED <<places, sent, store, lock, cur, at, owed, next, bad,
                 short, done, ans>>

\* A stop that was held off is let through here.
Unlock(c) ==
  /\ pc[c] = "unlock"
  /\ \E a \in {"ok"} \cup (IF Can("stop") THEN {"stopped"} ELSE {}) :
       Answer(c, a)
  /\ UNCHANGED <<places, files, store, at, owed, next, env, done>>

\* The files that are finished with go, some time after the lock.
Tidy ==
  /\ store = "open"
  /\ \E t \in Tx :
       /\ file[t] = "marked" \/ (file[t] = "named" /\ ans[t] = "ok")
       /\ file' = [file EXCEPT ![t] = "none"]
  /\ UNCHANGED <<places, sent, store, lock, pc, cur, at, owed, next, env,
                 done, ans>>

----------------------------------------------------------------------------
\* A stuck store admits nobody; it does what it owes again, from the top.
Redo ==
  /\ store = "stuck"
  /\ IF at = 0
     THEN /\ sent' = sent \cup {owed} /\ at' = 1
          /\ UNCHANGED <<places, file, store, owed>>
     ELSE /\ ~CannotDo(at, owed)
          /\ Write(at, owed)
          /\ IF at = 4
             THEN /\ store' = "open" /\ owed' = 0 /\ at' = 0
                  /\ file' = [file EXCEPT ![owed] = "marked"]
             ELSE at' = at + 1 /\ UNCHANGED <<store, owed, file>>
          /\ UNCHANGED sent
  /\ UNCHANGED <<lock, pc, cur, next, env, done, ans>>

RedoFails ==
  /\ store = "stuck" /\ at > 0 /\ Fault
  /\ at' = 0
  /\ UNCHANGED <<places, files, store, lock, pc, cur, owed, next, bad,
                 short, done, ans>>

----------------------------------------------------------------------------
End ==
  /\ store' = "dead" /\ lock' = "-"
  /\ pc' = [c \in Clients |-> "idle"] /\ cur' = [c \in Clients |-> 0]
  /\ at' = 0 /\ owed' = 0
  /\ UNCHANGED <<places, files, next, bad, short, done, ans>>

Kill == Can("kill") /\ store # "dead" /\ Hit /\ End

Close == store \in {"open", "stuck"} /\ lock = "-" /\ End /\ UNCHANGED hits

Open ==
  /\ store = "dead"
  /\ store' = "replay" /\ at' = 0
  /\ owed' = IF Named = {} THEN 0 ELSE Min(Named)
  /\ bad' \in IF Can("code") THEN SUBSET Tx ELSE {bad}
  /\ UNCHANGED <<places, files, lock, pc, cur, next, short, hits, done,
                 ans>>

\* The replay: every unmarked file, the oldest first; the replication
\* log gets what it lacks before (#551).
Replay ==
  /\ store = "replay" /\ owed # 0 /\ ~short
  /\ IF at = 0
     THEN /\ sent' = sent \cup {owed} /\ done' = done \cup {owed}
          /\ at' = 1
          /\ UNCHANGED <<places, file, owed>>
     ELSE IF at = 2 /\ CodeFails(owed)
     THEN /\ SetAside
          /\ aside' = TRUE /\ at' = 3
          /\ UNCHANGED <<node, row, times, highest, files, owed, done>>
     ELSE /\ Write(at, owed)
          /\ IF at = 4
             THEN /\ file' = [file EXCEPT ![owed] = "none"]
                  /\ owed' = IF Named = {owed} THEN 0
                             ELSE Min(Named \ {owed})
                  /\ at' = 0
             ELSE at' = at + 1 /\ UNCHANGED <<file, owed>>
          /\ UNCHANGED <<sent, done>>
  /\ UNCHANGED <<store, lock, pc, cur, next, env, ans>>

ReplayFails ==
  /\ store = "replay" /\ owed # 0
  /\ \/ at = 2 /\ CodeFails(owed) /\ ~SetAside /\ UNCHANGED hits
     \/ Fault
  /\ End

Opened ==
  /\ store = "replay" /\ owed = 0
  /\ store' = "open"
  /\ next' = 1 + Max({highest} \cup {t \in Tx : file[t] # "none"})
  /\ UNCHANGED <<places, files, lock, pc, cur, at, owed, env, done, ans>>

\* The view is built again from the nodes, once its code works on them.
Rebuild ==
  /\ aside /\ store = "open" /\ lock = "-" /\ bad \cap done = {}
  /\ aside' = FALSE /\ row' = node
  /\ times' = [t \in Tx |-> IF t \in done THEN 1 ELSE 0]
  /\ UNCHANGED <<node, highest, files, store, lock, pc, cur, at, owed,
                 next, env, done, ans>>

RunsShort == /\ Can("room") /\ ~short /\ short' = TRUE
             /\ UNCHANGED <<places, files, store, lock, pc, cur, at, owed,
                            next, bad, hits, done, ans>>
HasRoom == /\ short /\ short' = FALSE
           /\ UNCHANGED <<places, files, store, lock, pc, cur, at, owed,
                          next, bad, hits, done, ans>>

----------------------------------------------------------------------------
Commit(c) == \/ MarkOlder(c) \/ Name(c) \/ Send(c) \/ Apply(c)
             \/ Mark(c) \/ Unlock(c)
Trouble(c) == \/ Refuse(c) \/ Withdraw(c) \/ WithdrawFails(c)
              \/ ApplyFails(c) \/ ApplyStopped(c)

Next == \/ \E c \in Clients : TakeLock(c) \/ Commit(c) \/ Trouble(c)
        \/ Tidy \/ Redo \/ RedoFails \/ Kill \/ Close \/ Open \/ Replay
        \/ ReplayFails \/ Opened \/ Rebuild \/ RunsShort \/ HasRoom

Spec == Init /\ [][Next]_vars
Fair == /\ \A c \in Clients : WF_vars(Commit(c) \/ Trouble(c))
        /\ SF_vars(Redo) /\ WF_vars(Open) /\ SF_vars(Replay)
        /\ WF_vars(Opened) /\ WF_vars(HasRoom)
FairSpec == Spec /\ Fair

----------------------------------------------------------------------------
\* Whoever is let in finds every transaction whole: those that took
\* effect, in order, and nothing of any other.
Whole ==
  store = "open" /\ lock = "-" =>
    /\ node = Max(done)
    /\ highest = Max(done)
    /\ ~aside => /\ row = Max(done)
                 /\ \A t \in Tx : times[t] = IF t \in done THEN 1 ELSE 0

\* At any moment, what a read with no transaction can come upon: only
\* what took effect.  (It can come upon part of it, as it always could.)
SeenIsDone == {node, row, highest} \ {0} \subseteq done

\* An error says that nothing happened, and that nothing will.
ErrorMeansNothing == \A t \in Tx : ans[t] = "error" => t \notin done
OkMeansDone == \A t \in Tx : ans[t] = "ok" => t \in done

\* No slave can have what its master has refused.
SlaveAgrees == \A t \in sent : ans[t] # "error"

\* An id is not given twice.
FreshIds == store = "open" /\ lock = "-" =>
              \A t \in Tx : t >= next => /\ t \notin done \cup sent
                                         /\ file[t] = "none"

\* For runs without "fault": nothing else stops the store.
NeverStuck == store # "stuck"

\* A store that is not open, opens.
ComesBack == store # "open" ~> store = "open"

Same == Permutations(Clients)
=============================================================================
