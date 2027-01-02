------------------------------- MODULE Commit -------------------------------
(***************************************************************************)
(* One store's commits: what a transaction leaves behind when something    *)
(* stops it part way (#10029), with one log for the store that is flushed  *)
(* before a commit returns (#10085).                                       *)
(*                                                                         *)
(* A transaction writes four places, one step each: a node, a view's row,  *)
(* the view's total, and the highest id applied, which is the mark a       *)
(* replay goes by.  Every transaction writes the same node, so each place  *)
(* shows which transaction wrote it last.  Its record is appended to the   *)
(* log before the first of them; the commit takes effect there.            *)
(*                                                                         *)
(* The log is kept three times: as the system has it, which a killed       *)
(* process leaves; as the disk has it, which a power loss leaves; and how  *)
(* far the engine takes it to be on the disk.  A commit has a level:       *)
(* "strict" is flushed under the lock and before its apply, "flushed"      *)
(* after the lock and before it returns, by a flush that others share,     *)
(* "relaxed" some time later.                                              *)
(*                                                                         *)
(* What can go wrong is a set, Causes:                                     *)
(*  - "data": the application's code fails on a transaction's data, and    *)
(*    fails again each time it is run on it;                               *)
(*  - "code": that code may be another at the next open;                   *)
(*  - "stop": a time limit, or the end of the thread, at any step;         *)
(*  - "room": a file that must grow, or be opened, cannot for a while;     *)
(*  - "fault": a step on the store's files fails, for no reason known      *)
(*    before;                                                              *)
(*  - "log": an append to the log, a cut of it or a flush fails;           *)
(*  - "kill": the process ends, between any two steps;                     *)
(*  - "power": the machine loses power, and the log is what the disk had.  *)
(*                                                                         *)
(* The feed (#10078).  Beside the store is a slave, or a device, or        *)
(* nothing.  A slave is sent the log's records above the id it gave, up    *)
(* to the flushed position; it appends each to a log of its own, applies   *)
(* it and advances its mark, and an open of it applies its log's records   *)
(* above that mark.  A device pulls the store's state as a reader finds    *)
(* it, and is told when an op it pushed was taken, which is a commit of    *)
(* the store's like any other.  Both come after a flush of the log.        *)
(*                                                                         *)
(* A memory graph (#10079).  Its places are gone with the process, but    *)
(* the mark, which is a file.  A checkpoint writes them all to an image    *)
(* that takes the old one's place whole, with the highest id applied as    *)
(* its position; an open reads the image and applies the log's records     *)
(* above that position.  Records at or below the image's position are      *)
(* retired.  A power loss leaves the image, what the disk had of the log,  *)
(* and the mark as it was at some time before.                             *)
(*                                                                         *)
(* Retiring (#10080).  A log lets go of its first records once the         *)
(* store's files, or its image, hold them.  One that feeds notes first,    *)
(* in a file, how far it goes, and goes no further than what the slave     *)
(* that is connected has.  A slave below the note is refused: it is to     *)
(* be made again.  A store on disk is taken to keep what its log let go    *)
(* of.                                                                     *)
(*                                                                         *)
(* Checkpoints of a store on disk (#10120).  With DiskCkpt a checkpoint    *)
(* puts a copy of the places on the disk, whole, with the store's writers  *)
(* held, and the log is kept above it.  A power loss then leaves the       *)
(* places torn, the disk's log and the checkpoint: an open puts the        *)
(* checkpoint's places back, in two steps that a kill or a power loss can  *)
(* part, and replays the log above it.  A change of the files that no log  *)
(* record says is counted, and no restore is made from a checkpoint that   *)
(* is older than one.  Without a checkpoint the store is lost, as before.  *)
(*                                                                         *)
(* Not modelled: a store on disk after a power loss that has no checkpoint *)
(* (#10122), which files a power loss tears, the steps                     *)
(* inside one structure, the old versions of a node; the slave's or the    *)
(* device's own disk (their log is this one's code), the steps inside a    *)
(* slave's apply, a device's merge, what a device pulled, the ops a hub    *)
(* streams to a device, how much of its log a store keeps for a slave      *)
(* that is away, and more than one of either.                              *)
(***************************************************************************)
EXTENDS Naturals, FiniteSets, Sequences, TLC

CONSTANTS
  Clients,      \* the threads that commit
  MaxTx,        \* the ids there are
  Causes,
  Limit,        \* faults, kills and power losses in a run; 0: any number
  Slave,        \* what is fed: "none", a "slave" or a "device"
  Levels,       \* the levels a commit may have
  \* The design:
  PlanFirst,    \* run the application's code before the record is appended
  RoomFirst,    \* take the room, and open the files, before it is
  HoldStops,    \* hold time limits off from there to the release
  OnFailure,    \* of an apply: "go on"; "repair": answer with an error,
                \* admit nobody and do it again in the open store; "again":
                \* the same, and answer "ok"; "stop": answer "ok", admit
                \* nobody, and open the store anew, as after a kill
  SetTotals,    \* a total is set, not added to
  SetAside,     \* an open sets aside a view whose code fails: "no",
                \* "memory", or "disk" for a mark that outlives a kill
  UndoFails,    \* a record that cannot be cut off again: "go on" with an
                \* error; stop the store and answer "ok"; or "unsure"
  SealUndo,     \* a cut is flushed before its commit is refused
  FlushTo,      \* how far a flush counts: to what was "appended" when it
                \* began, to what was "written" then, a record that failed
                \* too, or to what is appended when it has "ended"
  FlushAtOpen,  \* an open flushes the log it found
  SlaveStops,   \* a slave whose apply failed takes no more until an open
  PullFlush,    \* a pull is answered once the log is flushed to its frontier
  AckFlush,     \* an op is flushed before its device is told it was taken
  Memory,       \* the store is a memory graph
  ReplayFrom,   \* its open applies the records above its "image"'s
                \* position, or above the "mark"
  SealImage,    \* a checkpoint flushes the log before it writes the image
  RetireBy,     \* records go at or below the "image"'s position, or at or
                \* below the highest id "applied"
  PastImage,    \* an open puts the mark at the image's position at least
  ImageAside,   \* an image says whether the view was set aside
  RetireFed,    \* a log that feeds lets go of "no" record; of those
                \* "applied"; of those "sent" to the slave that is
                \* connected; or of those that slave "has" in its log
  Behind,       \* a slave below what the log kept is "fed" what is
                \* left, or "refused"
  NoteFirst,    \* the store notes how far its log goes before it cuts
  NoteKept,     \* and the note is a file: an open finds it
  DiskCkpt,     \* a store on disk takes checkpoints, and an open after a
                \* power loss restores the last (#10120)
  KeepAbove,    \* its log is kept above its checkpoint
  CountChecked  \* no restore from a checkpoint that is older than a
                \* change without a log record

VARIABLES
  node, row, times, highest,   \* times[t]: how often t is in the total
  aside,        \* is the view set aside?
  log,          \* the log as the system has it: ids, and 0 for a piece
  disk,         \* the log as the disk has it
  flushed,      \* how many records the engine takes to be on the disk
  snap,         \* what the flush under way began with; <<>>: none
  seg,          \* how many records the earlier segments hold
  img,          \* a memory graph's image on the disk: the places, its
                \* position, and the transactions it holds
  base,         \* the highest id that was retired from the log
  note,         \* how far the store says its log was retired
  lagged,       \* it went on while the slave was away (for a rule)
  low,          \* the least the mark's file holds: what a power loss left
  ck,           \* a store on disk has a whole checkpoint, which img holds
  gen,          \* the changes without a log record that its files hold
  ckgen,        \* and that its checkpoint holds
  undone,       \* a restore undid one of them (for a rule)
  lvl,          \* each transaction's level
  has, top,     \* what the slave has applied, and its mark
  slog, sat,    \* the slave's own log, and the record it is applying
  sst,          \* the slave: up, or down until its open has replayed
  link, mail,   \* is it connected, and what is on its way
  sent,         \* the last id the store sent on this connection
  pull,         \* the frontier of the pull being served; {}: none
  dev,          \* the highest frontier a device has
  told,         \* the commits a device was told were taken
  store,        \* open; stuck; doubt: stuck, a flush failed; dead; replay;
                \* halted: its log may be behind its data, and it says so
                \* on the disk; lost: the power went
  lock,         \* who holds the manager lock, or "-"
  pc, cur,      \* where each client is, and the id it has
  at,           \* the next step of the apply, the redo or the replay
  owed,         \* the transaction a stuck store or a replay is to finish
  next,         \* the next id
  bad, short, hits,
  done,         \* the transactions that took effect
  ans           \* what each caller was told

places == <<node, row, times, highest, aside>>
logs   == <<log, disk, flushed, snap, seg>>
image  == <<img, base, note, lagged, low, ck, gen, ckgen, undone>>
count  == <<ck, gen, ckgen, undone>>
mine   == <<has, top, slog, sat, sst>>   \* the slave's own store
wire   == <<link, mail, sent>>
peer   == <<pull, dev, told>>
slave  == <<mine, wire, peer>>
env    == <<bad, short, hits>>
who    == <<lock, pc, cur, ans>>
vars   == <<places, logs, lvl, image, slave, store, who, at, owed, next, env,
           done>>

Tx == 1..MaxTx
Max(S) == IF S = {} THEN 0 ELSE CHOOSE x \in S : \A y \in S : y <= x
Min(S) == CHOOSE x \in S : \A y \in S : x <= y
Range(s) == {s[i] : i \in DOMAIN s}
Ids(s) == Range(s) \ {0}
IsPrefix(s, t) == Len(s) <= Len(t) /\ s = SubSeq(t, 1, Len(s))
\* What a reader takes: up to the first record that is not whole.
Cut(s) == IF 0 \in Range(s)
          THEN SubSeq(s, 1, Min({i \in DOMAIN s : s[i] = 0}) - 1)
          ELSE s
Can(cause) == cause \in Causes
Hit == /\ Limit = 0 \/ hits < Limit
       /\ hits' = IF Limit = 0 THEN 0 ELSE hits + 1
Fault == Can("fault") /\ Hit
LogFault == Can("log") /\ Hit

\* A record whose append failed is the last, and is not counted.
Appended == Len(log) - IF \E c \in Clients : pc[c] = "undo" THEN 1 ELSE 0
Flushed(t) == t <= base \/ \E i \in DOMAIN log : i <= flushed /\ log[i] = t
\* All that the log has up to t: a pull's cursor may name no record, as a
\* mark does that outlived its own in a power loss.
FlushedTo(t) == \A i \in DOMAIN log : log[i] <= t => i <= flushed
Waiting == {c \in Clients : pc[c] = "wait"}

\* What the disk has after a flush of the last segment, s being the log
\* it began with.
OnDisk(d, s) ==
  IF IsPrefix(s, d) THEN d
  ELSE SubSeq(d, 1, IF Len(d) < seg THEN Len(d) ELSE seg)
       \o SubSeq(s, seg + 1, Len(s))

Init ==
  /\ node = 0 /\ row = 0 /\ times = [t \in Tx |-> 0] /\ highest = 0
  /\ aside = FALSE
  /\ log = <<>> /\ disk = <<>> /\ flushed = 0 /\ snap = <<>> /\ seg = 0
  /\ lvl = [t \in Tx |-> CHOOSE l \in Levels : TRUE]
  /\ img = [node |-> 0, row |-> 0, times |-> [t \in Tx |-> 0],
            aside |-> FALSE, pos |-> 0, txs |-> {}]
  /\ base = 0 /\ note = 0 /\ lagged = FALSE /\ low = 0
  /\ ck = FALSE /\ gen = 0 /\ ckgen = 0 /\ undone = FALSE
  /\ has = {} /\ top = 0 /\ slog = <<>> /\ sat = 0 /\ sst = "up"
  /\ link = FALSE /\ mail = <<>> /\ sent = 0
  /\ pull = {} /\ dev = 0 /\ told = {}
  /\ store = "open" /\ lock = "-"
  /\ pc = [c \in Clients |-> "idle"] /\ cur = [c \in Clients |-> 0]
  /\ at = 0 /\ owed = 0 /\ next = 1
  /\ bad \in IF Can("data") THEN SUBSET Tx ELSE {{}}
  /\ short = FALSE /\ hits = 0
  /\ done = {} /\ ans = [t \in Tx |-> "none"]

----------------------------------------------------------------------------
\* The four steps of an apply, a redo and a replay.  The mark is the last.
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

\* Each client of S has its answer, and the lock is free of it.
Tell(S, a) ==
  /\ ans' = [t \in Tx |-> IF \E c \in S : cur[c] = t THEN a ELSE ans[t]]
  /\ pc' = [c \in Clients |-> IF c \in S THEN "idle" ELSE pc[c]]
  /\ cur' = [c \in Clients |-> IF c \in S THEN 0 ELSE cur[c]]
  /\ lock' = IF lock \in S THEN "-" ELSE lock

\* The lock is released.  The caller is answered once its level is met;
\* st is what the store is then.
Finish(c, st) ==
  IF lvl[cur[c]] = "relaxed" \/ Flushed(cur[c])
  THEN Tell({c}, "ok")
  ELSE IF st = "doubt"
  THEN Tell({c}, "unsure")
  ELSE /\ lock' = "-" /\ pc' = [pc EXCEPT ![c] = "wait"]
       /\ UNCHANGED <<cur, ans>>

\* A flush failed.  The store stops, the flush is not tried again, and
\* whoever waited for one is told that its commit is not known to last.
Doubt(S) == /\ store' = "doubt" /\ snap' = <<>>
            /\ Tell(Waiting \cup S, "unsure")

----------------------------------------------------------------------------
\* A commit, under the manager lock from TakeLock to its release.  An id
\* that was refused can be given again after a restart (FreshIds: nothing
\* has it), and is then another transaction's.
TakeLock(c) ==
  /\ pc[c] = "idle" /\ store = "open" /\ lock = "-" /\ next <= MaxTx
  /\ lock' = c
  /\ pc' = [pc EXCEPT ![c] = "check"]
  /\ cur' = [cur EXCEPT ![c] = next]
  /\ next' = next + 1
  /\ ans' = [ans EXCEPT ![next] = "none"]
  /\ \E l \in Levels : lvl' = [lvl EXCEPT ![next] = l]
  /\ UNCHANGED <<places, logs, image, slave, store, at, owed, env, done>>

\* Nothing is appended yet: any failure, and a stop, refuses the commit.
Refuse(c) ==
  /\ pc[c] = "check"
  /\ \/ PlanFirst /\ CodeFails(cur[c]) /\ UNCHANGED hits
     \/ RoomFirst /\ short /\ UNCHANGED hits
     \/ Can("stop") /\ UNCHANGED hits
     \/ store # "open" /\ UNCHANGED hits
     \/ Fault
  /\ Tell({c}, "error")
  /\ UNCHANGED <<places, logs, lvl, image, slave, store, at, owed, next, bad,
                 short, done>>

Ready(c) == /\ pc[c] = "check" /\ store = "open"
            /\ PlanFirst => ~CodeFails(cur[c])
            /\ RoomFirst => ~short

\* The append: the commit takes effect.
Record(c) ==
  /\ Ready(c)
  /\ log' = Append(log, cur[c])
  /\ done' = done \cup {cur[c]}
  /\ IF lvl[cur[c]] = "strict"
     THEN pc' = [pc EXCEPT ![c] = "sync"] /\ UNCHANGED at
     ELSE pc' = [pc EXCEPT ![c] = "apply"] /\ at' = 1
  /\ UNCHANGED <<places, disk, flushed, snap, seg, lvl, image, slave, store,
                 lock, cur, ans, owed, next, env>>

\* It failed, and left a piece of the record, or all of it.
RecordFails(c) ==
  /\ Ready(c)
  /\ \/ LogFault
     \/ short /\ ~RoomFirst /\ UNCHANGED hits
  /\ \E piece \in {0, cur[c]} : log' = Append(log, piece)
  /\ pc' = [pc EXCEPT ![c] = "undo"]
  /\ UNCHANGED <<places, disk, flushed, snap, seg, lvl, image, slave, store,
                 lock, cur, ans, at, owed, next, bad, short, done>>

\* The system writes to the disk when it likes.  A power loss says how
\* far it came; before that it matters for a record that is to be cut off.
WroteIt ==
  /\ \E c \in Clients : pc[c] = "undo"
  /\ disk # log /\ disk' = log
  /\ UNCHANGED <<places, log, flushed, snap, seg, lvl, image, slave, store,
                 who, at, owed, next, env, done>>

\* The log is cut back to where the record began.
Truncate(c) ==
  /\ pc[c] = "undo"
  /\ log' = SubSeq(log, 1, Len(log) - 1)
  /\ IF SealUndo
     THEN pc' = [pc EXCEPT ![c] = "seal"] /\ UNCHANGED <<lock, cur, ans>>
     ELSE Tell({c}, "error")
  /\ UNCHANGED <<places, disk, flushed, snap, seg, lvl, image, slave, store,
                 at, owed, next, env, done>>

\* It cannot be cut.  A whole record is a commit from here on.
TruncateFails(c) ==
  /\ pc[c] = "undo" /\ LogFault
  /\ IF UndoFails = "go on"
     THEN Tell({c}, "error") /\ UNCHANGED <<store, done>>
     ELSE /\ store' = IF store = "doubt" THEN "doubt" ELSE "stuck"
          /\ done' = IF log[Len(log)] = cur[c] THEN done \cup {cur[c]}
                     ELSE done
          /\ Tell({c}, UndoFails)
  /\ UNCHANGED <<places, logs, lvl, image, slave, at, owed, next, bad, short>>

\* The cut is flushed, and the commit refused.
Seal(c) ==
  /\ pc[c] = "seal" /\ store = "open"
  /\ disk' = IF IsPrefix(log, disk) THEN log ELSE OnDisk(disk, log)
  /\ flushed' = Len(log)
  /\ Tell({c}, "error")
  /\ UNCHANGED <<places, log, snap, seg, lvl, image, slave, store, at, owed,
                 next, env, done>>

SealFails(c) ==
  /\ pc[c] = "seal"
  /\ \/ LogFault
     \/ store = "doubt" /\ UNCHANGED hits
  /\ Doubt({c})
  /\ UNCHANGED <<places, log, disk, flushed, seg, lvl, image, slave, at, owed,
                 next, bad, short, done>>

\* A strict commit is flushed under the lock, with all before it.
Sync(c) ==
  /\ pc[c] = "sync" /\ store = "open"
  /\ disk' = OnDisk(disk, log)
  /\ flushed' = Len(log)
  /\ pc' = [pc EXCEPT ![c] = "apply"] /\ at' = 1
  /\ UNCHANGED <<places, log, snap, seg, lvl, image, slave, store, lock, cur,
                 ans, owed, next, env, done>>

SyncFails(c) ==
  /\ pc[c] = "sync"
  /\ \/ LogFault
     \/ store = "doubt" /\ UNCHANGED hits
  /\ Doubt({c})
  /\ UNCHANGED <<places, log, disk, flushed, seg, lvl, image, slave, at, owed,
                 next, bad, short, done>>

Apply(c) ==
  /\ pc[c] = "apply" /\ ~CannotDo(at, cur[c])
  /\ Write(at, cur[c])
  /\ IF at = 4 THEN pc' = [pc EXCEPT ![c] = "unlock"] /\ at' = 0
               ELSE at' = at + 1 /\ UNCHANGED pc
  /\ UNCHANGED <<logs, lvl, image, slave, store, lock, cur, ans, owed, next,
                 env, done>>

Leave(c, a) ==
  LET st == IF OnFailure = "go on" THEN store
            ELSE IF store = "doubt" THEN "doubt" ELSE "stuck"
  IN /\ store' = st
     /\ owed' = IF OnFailure = "go on" THEN owed ELSE cur[c]
     /\ at' = 0
     /\ IF a = "error" /\ OnFailure \in {"again", "stop"}
        THEN Finish(c, st)
        ELSE Tell({c}, a)

ApplyFails(c) ==
  /\ \/ pc[c] = "apply" /\ CannotDo(at, cur[c]) /\ UNCHANGED hits
     \/ pc[c] \in {"apply", "unlock"} /\ Fault
  /\ Leave(c, "error")
  /\ UNCHANGED <<places, logs, lvl, image, slave, next, bad, short, done>>

ApplyStopped(c) ==
  /\ pc[c] \in {"sync", "apply", "unlock"} /\ Can("stop") /\ ~HoldStops
  /\ Leave(c, "stopped")
  /\ UNCHANGED <<places, logs, lvl, image, slave, next, env, done>>

\* A stop that was held off is let through here.
Unlock(c) ==
  /\ pc[c] = "unlock"
  /\ \/ Can("stop") /\ Tell({c}, "stopped")
     \/ Finish(c, store)
  /\ UNCHANGED <<places, logs, lvl, image, slave, store, at, owed, next, env,
                 done>>

\* After the lock: a flush has passed the record.
Return(c) ==
  /\ pc[c] = "wait" /\ Flushed(cur[c])
  /\ Tell({c}, "ok")
  /\ UNCHANGED <<places, logs, lvl, image, slave, store, at, owed, next, env,
                 done>>

WaitStopped(c) ==
  /\ pc[c] = "wait" /\ Can("stop")
  /\ Tell({c}, "stopped")
  /\ UNCHANGED <<places, logs, lvl, image, slave, store, at, owed, next, env,
                 done>>

----------------------------------------------------------------------------
\* The flush that commits share, and that the store's own thread makes
\* for the relaxed ones.  One at a time.
FlushStart ==
  /\ store \in {"open", "stuck"} /\ snap = <<>>
  /\ LET goal == IF FlushTo = "written" THEN Len(log) ELSE Appended
     IN goal > flushed /\ snap' = SubSeq(log, 1, goal)
  /\ UNCHANGED <<places, log, disk, flushed, seg, lvl, image, slave, store,
                 who, at, owed, next, env, done>>

FlushDone ==
  /\ snap # <<>>
  /\ disk' = OnDisk(disk, snap)
  /\ flushed' = IF FlushTo = "ended" THEN Appended
                ELSE IF Len(snap) > flushed THEN Len(snap) ELSE flushed
  /\ snap' = <<>>
  /\ UNCHANGED <<places, log, seg, lvl, image, slave, store, who, at, owed,
                 next, env, done>>

FlushFails ==
  /\ snap # <<>> /\ LogFault
  /\ Doubt({})
  /\ UNCHANGED <<places, log, disk, flushed, seg, lvl, image, slave, at, owed,
                 next, bad, short, done>>

\* The stopped store writes what is not flushed to a new segment, which
\* says where the one before it ends, and flushes that.
Rewrite ==
  /\ store = "doubt" /\ lock = "-"
  /\ store' = "stuck"
  /\ disk' = log /\ flushed' = Len(log)
  /\ seg' = IF flushed < Len(log) THEN flushed ELSE Len(log)
  /\ UNCHANGED <<places, log, snap, lvl, image, slave, who, at, owed, next,
                 env, done>>

----------------------------------------------------------------------------
\* A stuck store admits nobody.  In place, it does what it owes again,
\* from the top.
InPlace == OnFailure \in {"repair", "again"}
Redo ==
  /\ store = "stuck" /\ InPlace /\ owed # 0 /\ lock = "-"
  /\ IF at = 0
     THEN at' = 1 /\ UNCHANGED <<places, store, owed>>
     ELSE /\ ~CannotDo(at, owed)
          /\ Write(at, owed)
          /\ IF at = 4
             THEN store' = "open" /\ owed' = 0 /\ at' = 0
             ELSE at' = at + 1 /\ UNCHANGED <<store, owed>>
  /\ UNCHANGED <<logs, lvl, image, slave, who, next, env, done>>

RedoFails ==
  /\ store = "stuck" /\ InPlace /\ owed # 0 /\ lock = "-" /\ Fault
  /\ at' = 0
  /\ UNCHANGED <<places, logs, lvl, image, slave, store, who, owed, next, bad,
                 short, done>>

----------------------------------------------------------------------------
\* The process is gone, or the store is given up: s is what it is then.
\* A memory graph's places go with it, but the mark.
Halt(s) ==
  /\ store' = s /\ lock' = "-"
  /\ pc' = [c \in Clients |-> "idle"] /\ cur' = [c \in Clients |-> 0]
  /\ at' = 0 /\ owed' = 0
  /\ aside' = (aside /\ SetAside = "disk")
  /\ node' = IF Memory THEN 0 ELSE node
  /\ row' = IF Memory THEN 0 ELSE row
  /\ times' = IF Memory THEN [t \in Tx |-> 0] ELSE times
  /\ link' = FALSE /\ mail' = <<>> /\ sent' = 0 /\ pull' = {}
  /\ snap' = <<>> /\ flushed' = 0
  /\ UNCHANGED <<seg, lvl, img, base, note, lagged, count, mine, dev, told,
                 next, bad, short>>

End(s) == Halt(s) /\ UNCHANGED <<highest, low, done, ans>>

Quiet == lock = "-" /\ \A c \in Clients : pc[c] = "idle"

\* What a power loss leaves: what the disk had, or more of the log.
Left ==
  LET both == {k \in 0..Len(log) : k <= Len(disk)
                 /\ SubSeq(disk, 1, k) = SubSeq(log, 1, k)}
  IN {disk} \cup {SubSeq(log, 1, k) : k \in Max(both)..Len(log)}

\* A store whose flush failed says so on the disk, before anything else.
\* Killed before its new segment is there, it stays shut: the system may
\* have let go of what it held of the log.
\* Not of a store that waits for its restore: RestoreCut is that kill.
Kill ==
  /\ Can("kill") /\ Hit
  /\ store \notin {"dead", "lost", "halted", "torn", "restored"}
  /\ IF store = "doubt"
     THEN /\ \E s \in Left : log' = Cut(s)
          /\ End("halted") /\ UNCHANGED disk
     ELSE End("dead") /\ UNCHANGED <<log, disk>>

PowerLoss ==
  /\ ~Memory /\ ~(DiskCkpt /\ ck) /\ Can("power") /\ store # "lost" /\ Hit
  /\ \E s \in Left : log' = Cut(s) /\ disk' = Cut(s)
  /\ End("lost")

\* With a checkpoint, a store on disk is opened again after one.  Its
\* places are torn: nobody reads them before an open has put the
\* checkpoint's in their place.  What is left of the commits is the
\* disk's log and the checkpoint; one that is in neither did not happen.
Torn ==
  /\ ~Memory /\ DiskCkpt /\ ck /\ Can("power") /\ store # "lost" /\ Hit
  /\ \E s \in Left :
       LET l == Cut(s)
           kept == {t \in done : t \in Ids(l) \cup img.txs}
       IN /\ log' = l /\ disk' = l
          /\ done' = kept
          /\ ans' = [t \in Tx |->
                      IF t \in done \ kept /\ ans[t] = "ok"
                         /\ lvl[t] = "relaxed"
                      THEN "none" ELSE ans[t]]
  /\ store' = "torn" /\ lock' = "-"
  /\ pc' = [c \in Clients |-> "idle"] /\ cur' = [c \in Clients |-> 0]
  /\ at' = 0 /\ owed' = 0
  /\ node' = 0 /\ row' = 0 /\ times' = [t \in Tx |-> 0] /\ highest' = 0
  /\ aside' = FALSE
  /\ link' = FALSE /\ mail' = <<>> /\ sent' = 0 /\ pull' = {}
  /\ snap' = <<>> /\ flushed' = 0
  /\ UNCHANGED <<seg, lvl, image, mine, dev, told, next, bad, short>>

\* The restore's first step: the checkpoint's places take the torn
\* ones' place.  Not from a checkpoint the log does not reach back to,
\* nor from one that is older than a change without a record.
CanRestore == /\ base <= img.pos
              /\ CountChecked => ckgen = gen
RestoreFiles ==
  /\ store = "torn" /\ CanRestore
  /\ node' = img.node /\ row' = img.row /\ times' = img.times
  /\ aside' = img.aside /\ highest' = img.pos
  /\ undone' = (undone \/ ckgen # gen) /\ gen' = ckgen
  /\ store' = "restored"
  /\ UNCHANGED <<logs, lvl, img, base, note, lagged, low, ck, ckgen, slave,
                 who, at, owed, next, env, done>>

\* It cannot: the store is given up, as one without a checkpoint is.
RestoreRefused ==
  /\ store = "torn" /\ ~CanRestore
  /\ store' = "lost"
  /\ UNCHANGED <<places, logs, lvl, image, slave, who, at, owed, next, env,
                 done>>

\* Its second: the marker is written and the restore's note taken away.
\* From here it is the open after a kill.
RestoreDone ==
  /\ store = "restored"
  /\ store' = "dead"
  /\ UNCHANGED <<places, logs, lvl, image, slave, who, at, owed, next, env,
                 done>>

\* A kill or a power loss between the two: the note is there, and the
\* next open restores again.
RestoreCut ==
  /\ store = "restored" /\ (Can("kill") \/ Can("power")) /\ Hit
  /\ store' = "torn"
  /\ node' = 0 /\ row' = 0 /\ times' = [t \in Tx |-> 0] /\ highest' = 0
  /\ aside' = FALSE
  /\ UNCHANGED <<logs, lvl, image, slave, who, at, owed, next, bad, short,
                 done>>

\* A memory graph is opened again after one: from its image, what the
\* disk had of the log, and a mark that may be an older one, though none
\* older than a power loss left before: its file only moves on.  A commit
\* that is in neither did not happen; one that returned may be among
\* them only if it was relaxed (OkMeansDone).
Blackout ==
  /\ Memory /\ Can("power") /\ Hit
  /\ \E s \in Left, h \in low..highest :
       LET l == Cut(s)
           kept == {t \in done : t \in Ids(l) \cup img.txs}
       IN /\ log' = l /\ disk' = l
          /\ done' = kept
          /\ highest' = h /\ low' = h
          /\ ans' = [t \in Tx |->
                      IF t \in done \ kept /\ ans[t] = "ok"
                         /\ lvl[t] = "relaxed"
                      THEN "none" ELSE ans[t]]
  /\ Halt(IF store \in {"doubt", "halted"} THEN "halted" ELSE "dead")

\* A close flushes the log first.  Where the faults of a run are counted,
\* a close is too: a store that is closed for ever feeds nobody.
Close == /\ store \in {"open", "stuck"} /\ Quiet
         /\ snap = <<>> /\ flushed >= Len(log) /\ Hit
         /\ End("dead") /\ UNCHANGED <<log, disk>>

\* By itself, a stuck store lets go of its files, and is opened again.
Recover == /\ store = "stuck" /\ OnFailure = "stop" /\ Quiet
           /\ End("dead") /\ UNCHANGED <<log, disk, hits>>

\* The new segment cannot be written either.
RewriteFails == /\ store = "doubt" /\ lock = "-" /\ LogFault
                /\ End("halted") /\ UNCHANGED <<log, disk>>

\* An open cuts the log at its first record that is not whole, flushes
\* it, and begins a segment.  The replay is of the records above the
\* mark, in order.  A memory graph's places are its image's first, and
\* its replay is of the records above the image's position.
Open ==
  /\ store = "dead"
  /\ LET l == Cut(log)
         from == IF Memory /\ ReplayFrom = "image" THEN img.pos ELSE highest
         above == {t \in Ids(l) : t > from}
     IN /\ log' = l
        /\ \/ /\ store' = "replay"
              /\ disk' = IF FlushAtOpen THEN l ELSE disk
              /\ flushed' = Len(l) /\ seg' = Len(l)
              /\ owed' = Max({Min(above \cup {MaxTx + 1})} \ {MaxTx + 1})
              /\ at' = IF above = {} THEN 0 ELSE 1
              /\ IF Memory
                 THEN /\ node' = img.node /\ row' = img.row
                      /\ times' = img.times
                      /\ aside' = (aside \/ (ImageAside /\ img.aside))
                      /\ highest' = IF PastImage /\ img.pos > highest
                                    THEN img.pos ELSE highest
                 ELSE UNCHANGED places
              /\ UNCHANGED hits
           \/ /\ FlushAtOpen /\ disk # l /\ LogFault
              /\ store' = "halted"
              /\ UNCHANGED <<places, disk, flushed, seg, owed, at>>
  /\ bad' \in IF Can("code") THEN SUBSET Tx ELSE {bad}
  /\ note' = IF NoteKept THEN note ELSE 0
  /\ UNCHANGED <<snap, lvl, img, base, lagged, low, count, slave, who, next,
                 short, done>>

Replay ==
  /\ store = "replay" /\ owed # 0 /\ ~short
  /\ IF at = 2 /\ CodeFails(owed)
     THEN /\ SetAside # "no"
          /\ aside' = TRUE /\ at' = 3
          /\ UNCHANGED <<node, row, times, highest, owed, done>>
     ELSE /\ Write(at, owed)
          /\ done' = done \cup {owed}
          /\ IF at = 4
             THEN LET rest == {t \in Ids(log) : t > owed}
                  IN /\ owed' = Max({Min(rest \cup {MaxTx + 1})}
                                    \ {MaxTx + 1})
                     /\ at' = IF rest = {} THEN 0 ELSE 1
             ELSE at' = at + 1 /\ UNCHANGED owed
  /\ UNCHANGED <<logs, lvl, image, slave, store, who, next, env>>

ReplayFails ==
  /\ store = "replay" /\ owed # 0
  /\ \/ at = 2 /\ CodeFails(owed) /\ SetAside = "no" /\ UNCHANGED hits
     \/ Fault
  /\ End("dead") /\ UNCHANGED <<log, disk>>

Opened ==
  /\ store = "replay" /\ owed = 0
  /\ store' = "open"
  /\ next' = 1 + Max({highest} \cup Ids(log))
  /\ UNCHANGED <<places, logs, lvl, image, slave, who, at, owed, env, done>>

\* The view is built again from the nodes, once its code works on them.
Rebuild ==
  /\ aside /\ store = "open" /\ lock = "-" /\ bad \cap done = {}
  /\ aside' = FALSE /\ row' = node
  /\ times' = [t \in Tx |-> IF t \in done THEN 1 ELSE 0]
  /\ UNCHANGED <<node, highest, logs, lvl, image, slave, store, who, at, owed,
                 next, env, done>>

\* A memory graph's checkpoint, with the manager lock: the log is
\* flushed, then the image takes the old one's place, whole and on the
\* disk.  Its position is the highest id applied.
Checkpoint ==
  /\ Memory /\ store = "open" /\ lock = "-"
  /\ IF SealImage
     THEN disk' = OnDisk(disk, log) /\ flushed' = Len(log)
     ELSE UNCHANGED <<disk, flushed>>
  /\ img' = [node |-> node, row |-> row, times |-> times, aside |-> aside,
             pos |-> highest, txs |-> done]
  /\ UNCHANGED <<places, log, snap, seg, lvl, base, note, lagged, low, count,
                 slave, store, who, at, owed, next, env, done>>

\* A checkpoint of a store on disk, with its writers held: the log is
\* flushed, and a copy of the places is on the disk, whole.
DiskCheckpoint ==
  /\ ~Memory /\ DiskCkpt /\ store = "open" /\ lock = "-" /\ snap = <<>>
  /\ disk' = OnDisk(disk, log) /\ flushed' = Len(log)
  /\ img' = [node |-> node, row |-> row, times |-> times, aside |-> aside,
             pos |-> highest, txs |-> done]
  /\ ck' = TRUE /\ ckgen' = gen
  /\ UNCHANGED <<places, log, snap, seg, lvl, base, note, lagged, low, gen,
                 undone, slave, store, who, at, owed, next, env, done>>

\* A change of the files that no log record says: a view deleted, a
\* vector segment reset.  One in a run.
Unlogged ==
  /\ ~Memory /\ DiskCkpt /\ store = "open" /\ lock = "-" /\ gen = 0
  /\ gen' = 1
  /\ UNCHANGED <<places, logs, lvl, img, base, note, lagged, low, ck, ckgen,
                 undone, slave, store, who, at, owed, next, env, done>>

\* That flush fails: no image is written.
CheckpointFails ==
  /\ Memory /\ SealImage /\ store = "open" /\ lock = "-"
  /\ flushed < Len(log) /\ LogFault
  /\ Doubt({})
  /\ UNCHANGED <<places, log, disk, flushed, seg, lvl, image, slave, at, owed,
                 next, bad, short, done>>

\* The log's first records go: from a memory graph's, once an image on
\* the disk holds them; from a store's on disk, once they are applied.
\* A log that feeds goes by RetireFed: with a slave connected, no
\* further than what it was sent, or has.  Never beside a flush, and
\* only what is flushed: the segments before the last.
Lead(u) == Max({k \in 0..Len(log) :
                  \A i \in 1..k : log[i] # 0 /\ log[i] <= u})
Old(u) == IF Lead(u) < flushed THEN Lead(u) ELSE flushed
Tip == Max(Range(slog) \cup {top})
Own == IF Memory /\ RetireBy = "image" THEN img.pos
       ELSE IF ~Memory /\ DiskCkpt /\ KeepAbove /\ ck THEN img.pos
       ELSE highest
Floor == LET had == IF RetireFed = "sent" THEN sent ELSE Tip
         IN IF /\ Slave = "slave" /\ link
               /\ RetireFed \in {"sent", "has"} /\ had < Own
            THEN had ELSE Own
CanRetire == /\ store = "open" /\ lock = "-" /\ snap = <<>>
             /\ Slave = "none" \/ RetireFed # "no"
Away == Slave = "slave" /\ ~link

\* It notes first how far its log goes: a slave is held against that.
RetireNote ==
  /\ CanRetire /\ NoteFirst
  /\ LET k == Old(Floor)
     IN k > 0 /\ log[k] > note /\ note' = log[k]
  /\ lagged' = (lagged \/ Away)
  /\ UNCHANGED <<places, logs, lvl, img, base, low, count, slave, store, who,
                 at, owed, next, env, done>>

\* Then the records go: those the note has.
RetireCut ==
  /\ CanRetire
  /\ LET k == IF NoteFirst THEN Lead(note) ELSE Old(Floor)
         less(n) == IF n <= k THEN 0 ELSE n - k
     IN /\ k > 0
        /\ base' = log[k]
        /\ log' = SubSeq(log, k + 1, Len(log))
        /\ disk' = IF Len(disk) <= k THEN <<>>
                   ELSE SubSeq(disk, k + 1, Len(disk))
        /\ flushed' = less(flushed) /\ seg' = less(seg)
  /\ lagged' = (lagged \/ (~NoteFirst /\ Away))
  /\ UNCHANGED <<places, snap, lvl, img, note, low, count, slave, store, who,
                 at, owed, next, env, done>>

\* Without the note first, it follows the cut.
NoteLate ==
  /\ ~NoteFirst /\ store = "open" /\ note < base
  /\ note' = base
  /\ UNCHANGED <<places, logs, lvl, img, base, lagged, low, count, slave,
                 store, who, at, owed, next, env, done>>

\* The slave.  It gives the id of its mark, and is sent each record
\* above that once the engine takes the record to be on the disk.  One
\* whose mark is below the note would miss a record: it is refused.
Connect ==
  /\ Slave = "slave" /\ ~link /\ store = "open" /\ sst = "up" /\ sat = 0
  /\ Behind = "refused" => top >= note
  /\ link' = TRUE /\ mail' = <<>> /\ sent' = top
  /\ UNCHANGED <<places, logs, lvl, image, mine, peer, store, who, at, owed,
                 next, env, done>>

Feed ==
  /\ link /\ store \in {"open", "stuck"}
  /\ Behind = "refused" => sent >= note
  /\ LET ready == {i \in DOMAIN log : i <= flushed /\ log[i] > sent}
     IN /\ ready # {}
        /\ mail' = Append(mail, log[Min(ready)])
        /\ sent' = log[Min(ready)]
  /\ UNCHANGED <<places, logs, lvl, image, mine, link, peer, store, who, at,
                 owed, next, env, done>>

\* The log went on past a slave that is connected: it is sent no more.
CutOff ==
  /\ link /\ Behind = "refused" /\ sent < note
  /\ link' = FALSE /\ mail' = <<>> /\ sent' = 0
  /\ UNCHANGED <<places, logs, lvl, image, mine, peer, store, who, at, owed,
                 next, env, done>>

\* It appends the record to its own log,
Take ==
  /\ mail # <<>> /\ sst = "up" /\ sat = 0
  /\ mail' = Tail(mail)
  /\ slog' = Append(slog, Head(mail)) /\ sat' = Head(mail)
  /\ UNCHANGED <<places, logs, lvl, image, has, top, sst, link, sent, peer,
                 store, who, at, owed, next, env, done>>

\* applies it, and advances its mark.
SApply ==
  /\ sst = "up" /\ sat # 0
  /\ has' = has \cup {sat} /\ top' = sat /\ sat' = 0
  /\ UNCHANGED <<places, logs, lvl, image, slog, sst, wire, peer, store, who,
                 at, owed, next, env, done>>

\* Its apply fails.  Its mark is below a record of its log, so it takes
\* nothing more until it has been opened again.
SApplyFails ==
  /\ sst = "up" /\ sat # 0 /\ Fault
  /\ sat' = 0
  /\ IF SlaveStops
     THEN sst' = "down" /\ link' = FALSE /\ mail' = <<>> /\ sent' = 0
     ELSE UNCHANGED <<sst, wire>>
  /\ UNCHANGED <<places, logs, lvl, image, has, top, slog, peer, store, who,
                 at, owed, next, bad, short, done>>

\* The connection ends, or the slave's process does.
Drop ==
  /\ Can("kill") /\ Slave = "slave" /\ Hit
  /\ \/ link /\ UNCHANGED <<sat, sst>>
     \/ sst = "up" /\ sat' = 0 /\ sst' = "down"
  /\ link' = FALSE /\ mail' = <<>> /\ sent' = 0
  /\ UNCHANGED <<places, logs, lvl, image, has, top, slog, peer, store, who,
                 at, owed, next, bad, short, done>>

\* An open of the slave applies its log's records above its mark, in
\* order, before it connects.
SReplay ==
  /\ sst = "down"
  /\ LET above == {t \in Range(slog) : t > top}
     IN IF above = {}
        THEN sst' = "up" /\ UNCHANGED <<has, top>>
        ELSE /\ has' = has \cup {Min(above)} /\ top' = Min(above)
             /\ UNCHANGED sst
  /\ UNCHANGED <<places, logs, lvl, image, slog, sat, wire, peer, store, who,
                 at, owed, next, env, done>>

\* The device.  A pull ships the store's state as a reader finds it: the
\* highest id applied is its frontier.
Pull ==
  /\ Slave = "device" /\ store = "open" /\ pull = {}
  /\ pull' = {highest}
  /\ UNCHANGED <<places, logs, lvl, image, mine, wire, dev, told, store, who,
                 at, owed, next, env, done>>

\* It is answered once the log is flushed up to there.
PullAnswer ==
  /\ pull # {} /\ store \in {"open", "stuck"}
  /\ \E f \in pull : /\ PullFlush => FlushedTo(f)
                     /\ dev' = IF f > dev THEN f ELSE dev
  /\ pull' = {}
  /\ UNCHANGED <<places, logs, lvl, image, mine, wire, told, store, who, at,
                 owed, next, env, done>>

\* An op that a device pushed is a commit of the store's.  The device is
\* told that it was taken once that commit has returned, and is flushed.
Ack(t) ==
  /\ Slave = "device" /\ store \in {"open", "stuck"}
  /\ ans[t] = "ok" /\ t \notin told
  /\ AckFlush => Flushed(t)
  /\ told' = told \cup {t}
  /\ UNCHANGED <<places, logs, lvl, image, mine, wire, pull, dev, store, who,
                 at, owed, next, env, done>>

RunsShort == /\ Can("room") /\ ~short /\ short' = TRUE
             /\ UNCHANGED <<places, logs, lvl, image, slave, store, who, at,
                            owed, next, bad, hits, done>>
HasRoom == /\ short /\ short' = FALSE
           /\ UNCHANGED <<places, logs, lvl, image, slave, store, who, at,
                          owed, next, bad, hits, done>>

----------------------------------------------------------------------------
Commit(c) == \/ Record(c) \/ Truncate(c) \/ Seal(c) \/ Sync(c) \/ Apply(c)
             \/ Unlock(c) \/ Return(c)
Trouble(c) == \/ Refuse(c) \/ RecordFails(c) \/ TruncateFails(c)
              \/ SealFails(c) \/ SyncFails(c) \/ ApplyFails(c)
              \/ ApplyStopped(c) \/ WaitStopped(c)
Flush == FlushStart \/ FlushDone

Next == \/ \E c \in Clients : TakeLock(c) \/ Commit(c) \/ Trouble(c)
        \/ Flush \/ FlushFails \/ WroteIt \/ Rewrite \/ RewriteFails
        \/ Redo \/ RedoFails \/ Recover \/ Kill \/ PowerLoss \/ Blackout
        \/ Torn \/ RestoreFiles \/ RestoreRefused \/ RestoreDone
        \/ RestoreCut
        \/ Checkpoint \/ CheckpointFails \/ DiskCheckpoint \/ Unlogged
        \/ RetireNote \/ RetireCut \/ NoteLate
        \/ Close \/ Open \/ Replay \/ ReplayFails \/ Opened \/ Rebuild
        \/ Connect \/ Feed \/ CutOff \/ Take \/ SApply \/ SApplyFails
        \/ Drop
        \/ SReplay \/ Pull \/ PullAnswer \/ (\E t \in Tx : Ack(t))
        \/ RunsShort \/ HasRoom

Spec == Init /\ [][Next]_vars
Fair == /\ \A c \in Clients : WF_vars(Commit(c) \/ Trouble(c))
        /\ WF_vars(Flush) /\ WF_vars(Rewrite)
        /\ SF_vars(Redo) /\ WF_vars(Recover) /\ WF_vars(Open)
        /\ WF_vars(RestoreFiles \/ RestoreRefused) /\ SF_vars(RestoreDone)
        /\ SF_vars(Replay)
        /\ WF_vars(Opened) /\ WF_vars(HasRoom)
        /\ WF_vars(Connect) /\ WF_vars(Feed) /\ WF_vars(Take \/ SApply)
        /\ WF_vars(SReplay) /\ WF_vars(PullAnswer)
FairSpec == Spec /\ Fair

----------------------------------------------------------------------------
\* Whoever is let in finds every transaction whole: those that took
\* effect, in order, and nothing of any other.
\* A memory graph's mark may be past them after a power loss.
Whole ==
  store = "open" /\ lock = "-" =>
    /\ node = Max(done)
    /\ IF Memory THEN highest >= Max(done) ELSE highest = Max(done)
    /\ ~aside => /\ row = Max(done)
                 /\ \A t \in Tx : times[t] = IF t \in done THEN 1 ELSE 0

\* And the log holds those transactions, in order, and no other record:
\* all of them above the last that was retired.
LogWhole ==
  store = "open" /\ lock = "-" =>
    /\ Range(log) = {t \in done : t > base}
    /\ \A i, j \in DOMAIN log : i < j => log[i] < log[j]

\* At any moment, what a read with no transaction can come upon: only
\* what took effect.  (It can come upon part of it, as it always could.)
Seen == (IF Memory THEN {node, row} ELSE {node, row, highest}) \ {0}
SeenIsDone == Seen \subseteq done

\* What a power loss leaves of the commits: the disk's log, and the
\* image.  What the log of a store on disk let go of is taken to be in
\* the store's files (#10082).
\* With a checkpoint it is what the checkpoint holds, and no more.
Safe == Range(disk) \cup img.txs
          \cup IF Memory \/ (DiskCkpt /\ ck) THEN {}
               ELSE {t \in done : t <= base}

\* A strict commit is on the disk before anybody can read it.
StrictUnseen ==
  store # "lost" =>
    \A t \in Seen : lvl[t] = "strict" => t \in Safe

\* An error says that nothing happened, and that nothing will.
ErrorMeansNothing == \A t \in Tx : ans[t] = "error" => t \notin done
OkMeansDone == \A t \in Tx : ans[t] = "ok" => t \in done
\* Not after a power loss either.
RefusedStaysOut ==
  \A t \in Tx : ans[t] = "error" => t \notin Range(log) \cup Range(disk)

\* A commit that returned, strict or flushed, is on the disk.
Durable ==
  \A t \in Tx : ans[t] = "ok" /\ lvl[t] # "relaxed" => t \in Safe

\* The disk never has a commit without the ones before it, and neither
\* has the log that a power loss leaves.
Sound(s) == \A i \in DOMAIN s : \A u \in done :
              s[i] # 0 /\ base < u /\ u < s[i] =>
                \E j \in 1..(i - 1) : s[j] = u
NoGaps == Sound(disk) /\ (store = "lost" => Sound(log))

\* Nothing leaves the process before it is on the disk: no record, no
\* state that a pull ships, and no word that an op was taken.
NotSent == Range(mail) \cup Range(slog) \cup has \cup told
             \cup {t \in done : t <= dev} \subseteq Safe

\* A slave has every transaction up to its mark, and no other.
SlaveWhole == has = {t \in done : t <= top}

\* Its log holds every transaction up to its last, once and in order.
SlaveLogWhole ==
  /\ \A i, j \in DOMAIN slog : i < j => slog[i] < slog[j]
  /\ Range(slog) = {t \in done : t <= Max(Range(slog))}
  /\ has \subseteq Range(slog)

\* A slave is below what the log kept only when the log went on while
\* it was away: not for a record on its way, nor for a connection lost.
Reach == Max(Range(slog) \cup Range(mail) \cup {top})
NotLeftBehind == Slave = "slave" /\ Reach < note => lagged

\* The log of a store on disk reaches back to its checkpoint: a restore
\* from it is never refused for the log.
Reaches == ~Memory /\ DiskCkpt /\ ck => base <= img.pos

\* No restore undoes a change that no log record says.
NothingUndone == ~undone

\* An id is not given twice.
FreshIds == store = "open" /\ lock = "-" =>
              \A t \in Tx : t >= next => t \notin done \cup Range(log)

\* For runs without "fault" and "log": nothing else stops the store, and
\* nobody is left unsure.
NeverStuck == store \notin {"stuck", "doubt", "halted"}
AlwaysSure == \A t \in Tx : ans[t] # "unsure"

\* A store that is not open, opens, unless it is lost or halted; and a
\* commit that waits for its flush, returns.
Rest == {"open", "lost", "halted"}
ComesBack == store \notin Rest ~> store \in Rest
Returns == \A c \in Clients : pc[c] = "wait" ~> pc[c] # "wait"

\* Every commit reaches the slave in the end, unless the log went on
\* without it: then it is to be made again.  And a pull is answered.
Gone == store \in {"lost", "halted"}
Lost == Tip < note
CaughtUp == Slave = "slave" =>
              \A t \in Tx : t \in done ~> (t \in has \/ Gone \/ Lost)
Answered == pull # {} ~> pull = {}

Same == Permutations(Clients)
=============================================================================
