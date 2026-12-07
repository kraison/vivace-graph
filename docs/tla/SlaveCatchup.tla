---------------------------- MODULE SlaveCatchup ----------------------------
(***************************************************************************)
(* A slave catching up with its master, and staying caught up.             *)
(*                                                                         *)
(* Each label is one atomic step.  The choices that matter:                *)
(*  - an append to the replication log is NOT atomic to a reader of the    *)
(*    file (#547): the header packet, then a write packet in two halves;   *)
(*  - a session registers for broadcasts before it reads the log;          *)
(*  - a dropped connection loses any suffix of what was in flight;         *)
(*  - a master may be killed between any two of its steps, its recovery's  *)
(*    included.  It keeps its files: the log, the .txn file of a commit    *)
(*    not yet cleaned up, and the highest id it has applied.  Each open    *)
(*    starts a new log.                                                    *)
(*                                                                         *)
(* Not modelled: a killed slave process, several slaves, commits that      *)
(* overlap, the peer feed, and the slave's own log file.                   *)
(***************************************************************************)
EXTENDS Naturals, Sequences

CONSTANTS
  N,                 \* transactions the master commits
  MaxDrops,          \* connections the network may drop
  AppendInOneStep,   \* TRUE: pretend an append is atomic
  DropSecondCopy,    \* the slave skips an id it has applied (#504)
  SendWholeOnly,     \* the log reader sends whole transactions only (#547)
  ReconnectAtEnd,    \* the slave reconnects at an end between
                     \* transactions (#549)
  ReconnectOnError,  \* ... and at an end, or a bad packet, inside one
  MaxKills,          \* times the master may be killed
  LogRecovered       \* when a recovery logs a transaction the log lacks
                     \* (#551): "no", "first", or "last", after its
                     \* .txn file is gone

(* --algorithm SlaveCatchup
variables
  log = <<>>,            \* pieces on disk: <<tx, 1..3>>, or NewLog
  file = 0,              \* the .txn file on disk: its id, or 0
  held = 0,              \* the highest id the master has applied
  up = TRUE,             \* is the master open?
  killed = FALSE,        \* a kill its process has yet to see
  kills = 0,
  registered = FALSE,    \* is the session in the master's list?
  mail = <<>>,           \* the session's mailbox: transaction ids
  conn = "none",         \* none, asked, open, closed
  from = 0,              \* the highest id the slave sent at the handshake
  wire = <<>>,           \* packets in flight: <<tx, "h" or "w">>
  applied = <<>>,        \* what the slave has applied, in order
  slave = "up",
  drops = 0;

define
  Highest == IF applied = <<>> THEN 0 ELSE applied[Len(applied)]
  Packets(t) == << <<t, "h">>, <<t, "w">> >>
  NewLog == <<0, 0>>
  \* How much of t is at the end of the log.
  Logged(t) == IF log # <<>> /\ log[Len(log)][1] = t
               THEN log[Len(log)][2] ELSE 0
  WholeAt(p) == p + 2 <= Len(log) /\ log[p + 2] = <<log[p][1], 3>>
  \* Where the first id after f is, or will be.
  After(f) == CHOOSE p \in 1..(Len(log) + 1) :
                /\ \A q \in 1..(p - 1) : log[q][1] <= f
                /\ p <= Len(log) => log[p][1] > f
end define;

\* %commit under the manager lock: finalize-tx-persistence, then
\* apply-transaction with the broadcast after it.  Then the open of a
\* killed master.
fair process master = "master"
variable tx = 1;
begin
Commit:
  if killed then goto Recover;
  elsif tx > N then await killed; goto Recover;
  else file := tx;                  \* the rename
  end if;
Append1:
  if killed then goto Recover;
  elsif AppendInOneStep then
    log := log \o << <<tx, 1>>, <<tx, 2>>, <<tx, 3>> >>;
    goto Apply;
  else
    log := Append(log, <<tx, 1>>);
  end if;
Append2:
  if killed then goto Recover; else log := Append(log, <<tx, 2>>); end if;
Append3:
  if killed then goto Recover; else log := Append(log, <<tx, 3>>); end if;
Apply:
  if killed then goto Recover; else held := tx; end if;
Broadcast:
  if killed then goto Recover;
  elsif registered then mail := Append(mail, tx);
  end if;
Cleanup:
  if killed then goto Recover;
  else file := 0; tx := tx + 1; goto Commit;
  end if;

Recover:                            \* recover-transactions
  killed := FALSE;
  tx := file;
RecoverLog:
  if killed then goto Recover;
  elsif LogRecovered = "first" /\ tx # 0 /\ Logged(tx) < 3 then
    log := Append(log, <<tx, Logged(tx) + 1>>);
    goto RecoverLog;
  end if;
RecoverApply:
  if killed then goto Recover;
  elsif tx # 0 then held := tx;
  end if;
RecoverCleanup:
  if killed then goto Recover; else file := 0; end if;
RecoverLogLast:
  if killed then goto Recover;
  elsif LogRecovered = "last" /\ tx # 0 /\ Logged(tx) < 3 then
    log := Append(log, <<tx, Logged(tx) + 1>>);
    goto RecoverLogLast;
  end if;
Open:                               \* init-replication-log
  if killed then goto Recover;
  else
    log := Append(log, NewLog);
    tx := held + 1;
    up := TRUE;
    goto Commit;
  end if;
end process;

\* make-slave-session-handler.
fair process session = "session"
variable pos = 1;
begin
Accept:
  await conn = "asked" /\ up;
  conn := "open";
Register:                           \* add-slave-session
  registered := TRUE;
  mail := <<>>;
  pos := After(from);
ReadLog:                            \* stream-logged-transactions
  if conn # "open" then
    goto Close;
  elsif pos > Len(log) then         \* end of file
    goto Mailbox;
  elsif log[pos] = NewLog then
    pos := pos + 1;
    goto ReadLog;
  elsif SendWholeOnly then
    if WholeAt(pos) then
      wire := wire \o Packets(log[pos][1]);
      pos := pos + 3;
      goto ReadLog;
    elsif \E p \in pos..Len(log) : log[p] = NewLog then
      goto Close;                   \* a killed master's part: an error
    else
      goto Mailbox;
    end if;
  elsif log[pos][2] = 1 then        \* a header packet
    wire := Append(wire, <<log[pos][1], "h">>);
    pos := pos + 1;
    goto ReadLog;
  elsif pos + 1 <= Len(log) then    \* a whole write packet
    wire := Append(wire, <<log[pos][1], "w">>);
    pos := pos + 2;
    goto ReadLog;
  else                              \* half a packet: the read signals
    goto Close;
  end if;
Mailbox:
  await mail # <<>> \/ conn # "open";
  if conn = "open" then
    wire := wire \o Packets(Head(mail));
    mail := Tail(mail);
    goto Mailbox;
  end if;
Close:
  registered := FALSE;
  mail := <<>>;
  if conn = "open" then
    conn := "closed";
  end if;
  goto Accept;
end process;

\* slave-loop, stream-transaction-to-disk, apply-replicated-transaction.
fair process receiver = "receiver"
variable got = 0;
begin
Connect:
  from := Highest;
  wire := <<>>;
  conn := "asked";
Header:
  await wire # <<>> \/ conn = "closed";
  if wire = <<>> then
    if ReconnectAtEnd then goto Connect; else goto Die; end if;
  elsif Head(wire)[2] = "h" then
    got := Head(wire)[1];
    wire := Tail(wire);
  else
    goto Failed;
  end if;
Write:
  await wire # <<>> \/ conn = "closed";
  if wire # <<>> /\ Head(wire)[2] = "w" then
    wire := Tail(wire);
    if ~(DropSecondCopy /\ got <= Highest) then
      applied := Append(applied, got);
    end if;
    goto Header;
  end if;
Failed:
  if ReconnectOnError then
    conn := "closed";
    goto Connect;
  end if;
Die:
  slave := "dead";
end process;

\* Not fair: the network need not drop anything.
process network = "network"
begin
Drop:
  while drops < MaxDrops do
    await conn = "open";
    with k \in 0..Len(wire) do
      wire := SubSeq(wire, 1, k);
    end with;
    conn := "closed";
    drops := drops + 1;
  end while;
end process;

\* Not fair either.  The process's threads and sockets go at once; the
\* master's next step sees it.
process killer = "killer"
begin
Kill:
  while kills < MaxKills do
    await ~killed;
    killed := TRUE;
    kills := kills + 1;
    up := FALSE;
    registered := FALSE;
    mail := <<>>;
    if conn = "open" then
      with k \in 0..Len(wire) do
        wire := SubSeq(wire, 1, k);
      end with;
      conn := "closed";
    end if;
  end while;
end process;

end algorithm; *)
\* BEGIN TRANSLATION
VARIABLES log, file, held, up, killed, kills, registered, mail, conn, from, 
          wire, applied, slave, drops, pc

(* define statement *)
Highest == IF applied = <<>> THEN 0 ELSE applied[Len(applied)]
Packets(t) == << <<t, "h">>, <<t, "w">> >>
NewLog == <<0, 0>>

Logged(t) == IF log # <<>> /\ log[Len(log)][1] = t
             THEN log[Len(log)][2] ELSE 0
WholeAt(p) == p + 2 <= Len(log) /\ log[p + 2] = <<log[p][1], 3>>

After(f) == CHOOSE p \in 1..(Len(log) + 1) :
              /\ \A q \in 1..(p - 1) : log[q][1] <= f
              /\ p <= Len(log) => log[p][1] > f

VARIABLES tx, pos, got

vars == << log, file, held, up, killed, kills, registered, mail, conn, from, 
           wire, applied, slave, drops, pc, tx, pos, got >>

ProcSet == {"master"} \cup {"session"} \cup {"receiver"} \cup {"network"} \cup {"killer"}

Init == (* Global variables *)
        /\ log = <<>>
        /\ file = 0
        /\ held = 0
        /\ up = TRUE
        /\ killed = FALSE
        /\ kills = 0
        /\ registered = FALSE
        /\ mail = <<>>
        /\ conn = "none"
        /\ from = 0
        /\ wire = <<>>
        /\ applied = <<>>
        /\ slave = "up"
        /\ drops = 0
        (* Process master *)
        /\ tx = 1
        (* Process session *)
        /\ pos = 1
        (* Process receiver *)
        /\ got = 0
        /\ pc = [self \in ProcSet |-> CASE self = "master" -> "Commit"
                                        [] self = "session" -> "Accept"
                                        [] self = "receiver" -> "Connect"
                                        [] self = "network" -> "Drop"
                                        [] self = "killer" -> "Kill"]

Commit == /\ pc["master"] = "Commit"
          /\ IF killed
                THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                     /\ file' = file
                ELSE /\ IF tx > N
                           THEN /\ killed
                                /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                                /\ file' = file
                           ELSE /\ file' = tx
                                /\ pc' = [pc EXCEPT !["master"] = "Append1"]
          /\ UNCHANGED << log, held, up, killed, kills, registered, mail, conn, 
                          from, wire, applied, slave, drops, tx, pos, got >>

Append1 == /\ pc["master"] = "Append1"
           /\ IF killed
                 THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                      /\ log' = log
                 ELSE /\ IF AppendInOneStep
                            THEN /\ log' = log \o << <<tx, 1>>, <<tx, 2>>, <<tx, 3>> >>
                                 /\ pc' = [pc EXCEPT !["master"] = "Apply"]
                            ELSE /\ log' = Append(log, <<tx, 1>>)
                                 /\ pc' = [pc EXCEPT !["master"] = "Append2"]
           /\ UNCHANGED << file, held, up, killed, kills, registered, mail, 
                           conn, from, wire, applied, slave, drops, tx, pos, 
                           got >>

Append2 == /\ pc["master"] = "Append2"
           /\ IF killed
                 THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                      /\ log' = log
                 ELSE /\ log' = Append(log, <<tx, 2>>)
                      /\ pc' = [pc EXCEPT !["master"] = "Append3"]
           /\ UNCHANGED << file, held, up, killed, kills, registered, mail, 
                           conn, from, wire, applied, slave, drops, tx, pos, 
                           got >>

Append3 == /\ pc["master"] = "Append3"
           /\ IF killed
                 THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                      /\ log' = log
                 ELSE /\ log' = Append(log, <<tx, 3>>)
                      /\ pc' = [pc EXCEPT !["master"] = "Apply"]
           /\ UNCHANGED << file, held, up, killed, kills, registered, mail, 
                           conn, from, wire, applied, slave, drops, tx, pos, 
                           got >>

Apply == /\ pc["master"] = "Apply"
         /\ IF killed
               THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                    /\ held' = held
               ELSE /\ held' = tx
                    /\ pc' = [pc EXCEPT !["master"] = "Broadcast"]
         /\ UNCHANGED << log, file, up, killed, kills, registered, mail, conn, 
                         from, wire, applied, slave, drops, tx, pos, got >>

Broadcast == /\ pc["master"] = "Broadcast"
             /\ IF killed
                   THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                        /\ mail' = mail
                   ELSE /\ IF registered
                              THEN /\ mail' = Append(mail, tx)
                              ELSE /\ TRUE
                                   /\ mail' = mail
                        /\ pc' = [pc EXCEPT !["master"] = "Cleanup"]
             /\ UNCHANGED << log, file, held, up, killed, kills, registered, 
                             conn, from, wire, applied, slave, drops, tx, pos, 
                             got >>

Cleanup == /\ pc["master"] = "Cleanup"
           /\ IF killed
                 THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                      /\ UNCHANGED << file, tx >>
                 ELSE /\ file' = 0
                      /\ tx' = tx + 1
                      /\ pc' = [pc EXCEPT !["master"] = "Commit"]
           /\ UNCHANGED << log, held, up, killed, kills, registered, mail, 
                           conn, from, wire, applied, slave, drops, pos, got >>

Recover == /\ pc["master"] = "Recover"
           /\ killed' = FALSE
           /\ tx' = file
           /\ pc' = [pc EXCEPT !["master"] = "RecoverLog"]
           /\ UNCHANGED << log, file, held, up, kills, registered, mail, conn, 
                           from, wire, applied, slave, drops, pos, got >>

RecoverLog == /\ pc["master"] = "RecoverLog"
              /\ IF killed
                    THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                         /\ log' = log
                    ELSE /\ IF LogRecovered = "first" /\ tx # 0 /\ Logged(tx) < 3
                               THEN /\ log' = Append(log, <<tx, Logged(tx) + 1>>)
                                    /\ pc' = [pc EXCEPT !["master"] = "RecoverLog"]
                               ELSE /\ pc' = [pc EXCEPT !["master"] = "RecoverApply"]
                                    /\ log' = log
              /\ UNCHANGED << file, held, up, killed, kills, registered, mail, 
                              conn, from, wire, applied, slave, drops, tx, pos, 
                              got >>

RecoverApply == /\ pc["master"] = "RecoverApply"
                /\ IF killed
                      THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                           /\ held' = held
                      ELSE /\ IF tx # 0
                                 THEN /\ held' = tx
                                 ELSE /\ TRUE
                                      /\ held' = held
                           /\ pc' = [pc EXCEPT !["master"] = "RecoverCleanup"]
                /\ UNCHANGED << log, file, up, killed, kills, registered, mail, 
                                conn, from, wire, applied, slave, drops, tx, 
                                pos, got >>

RecoverCleanup == /\ pc["master"] = "RecoverCleanup"
                  /\ IF killed
                        THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                             /\ file' = file
                        ELSE /\ file' = 0
                             /\ pc' = [pc EXCEPT !["master"] = "RecoverLogLast"]
                  /\ UNCHANGED << log, held, up, killed, kills, registered, 
                                  mail, conn, from, wire, applied, slave, 
                                  drops, tx, pos, got >>

RecoverLogLast == /\ pc["master"] = "RecoverLogLast"
                  /\ IF killed
                        THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                             /\ log' = log
                        ELSE /\ IF LogRecovered = "last" /\ tx # 0 /\ Logged(tx) < 3
                                   THEN /\ log' = Append(log, <<tx, Logged(tx) + 1>>)
                                        /\ pc' = [pc EXCEPT !["master"] = "RecoverLogLast"]
                                   ELSE /\ pc' = [pc EXCEPT !["master"] = "Open"]
                                        /\ log' = log
                  /\ UNCHANGED << file, held, up, killed, kills, registered, 
                                  mail, conn, from, wire, applied, slave, 
                                  drops, tx, pos, got >>

Open == /\ pc["master"] = "Open"
        /\ IF killed
              THEN /\ pc' = [pc EXCEPT !["master"] = "Recover"]
                   /\ UNCHANGED << log, up, tx >>
              ELSE /\ log' = Append(log, NewLog)
                   /\ tx' = held + 1
                   /\ up' = TRUE
                   /\ pc' = [pc EXCEPT !["master"] = "Commit"]
        /\ UNCHANGED << file, held, killed, kills, registered, mail, conn, 
                        from, wire, applied, slave, drops, pos, got >>

master == Commit \/ Append1 \/ Append2 \/ Append3 \/ Apply \/ Broadcast
             \/ Cleanup \/ Recover \/ RecoverLog \/ RecoverApply
             \/ RecoverCleanup \/ RecoverLogLast \/ Open

Accept == /\ pc["session"] = "Accept"
          /\ conn = "asked" /\ up
          /\ conn' = "open"
          /\ pc' = [pc EXCEPT !["session"] = "Register"]
          /\ UNCHANGED << log, file, held, up, killed, kills, registered, mail, 
                          from, wire, applied, slave, drops, tx, pos, got >>

Register == /\ pc["session"] = "Register"
            /\ registered' = TRUE
            /\ mail' = <<>>
            /\ pos' = After(from)
            /\ pc' = [pc EXCEPT !["session"] = "ReadLog"]
            /\ UNCHANGED << log, file, held, up, killed, kills, conn, from, 
                            wire, applied, slave, drops, tx, got >>

ReadLog == /\ pc["session"] = "ReadLog"
           /\ IF conn # "open"
                 THEN /\ pc' = [pc EXCEPT !["session"] = "Close"]
                      /\ UNCHANGED << wire, pos >>
                 ELSE /\ IF pos > Len(log)
                            THEN /\ pc' = [pc EXCEPT !["session"] = "Mailbox"]
                                 /\ UNCHANGED << wire, pos >>
                            ELSE /\ IF log[pos] = NewLog
                                       THEN /\ pos' = pos + 1
                                            /\ pc' = [pc EXCEPT !["session"] = "ReadLog"]
                                            /\ wire' = wire
                                       ELSE /\ IF SendWholeOnly
                                                  THEN /\ IF WholeAt(pos)
                                                             THEN /\ wire' = wire \o Packets(log[pos][1])
                                                                  /\ pos' = pos + 3
                                                                  /\ pc' = [pc EXCEPT !["session"] = "ReadLog"]
                                                             ELSE /\ IF \E p \in pos..Len(log) : log[p] = NewLog
                                                                        THEN /\ pc' = [pc EXCEPT !["session"] = "Close"]
                                                                        ELSE /\ pc' = [pc EXCEPT !["session"] = "Mailbox"]
                                                                  /\ UNCHANGED << wire, 
                                                                                  pos >>
                                                  ELSE /\ IF log[pos][2] = 1
                                                             THEN /\ wire' = Append(wire, <<log[pos][1], "h">>)
                                                                  /\ pos' = pos + 1
                                                                  /\ pc' = [pc EXCEPT !["session"] = "ReadLog"]
                                                             ELSE /\ IF pos + 1 <= Len(log)
                                                                        THEN /\ wire' = Append(wire, <<log[pos][1], "w">>)
                                                                             /\ pos' = pos + 2
                                                                             /\ pc' = [pc EXCEPT !["session"] = "ReadLog"]
                                                                        ELSE /\ pc' = [pc EXCEPT !["session"] = "Close"]
                                                                             /\ UNCHANGED << wire, 
                                                                                             pos >>
           /\ UNCHANGED << log, file, held, up, killed, kills, registered, 
                           mail, conn, from, applied, slave, drops, tx, got >>

Mailbox == /\ pc["session"] = "Mailbox"
           /\ mail # <<>> \/ conn # "open"
           /\ IF conn = "open"
                 THEN /\ wire' = wire \o Packets(Head(mail))
                      /\ mail' = Tail(mail)
                      /\ pc' = [pc EXCEPT !["session"] = "Mailbox"]
                 ELSE /\ pc' = [pc EXCEPT !["session"] = "Close"]
                      /\ UNCHANGED << mail, wire >>
           /\ UNCHANGED << log, file, held, up, killed, kills, registered, 
                           conn, from, applied, slave, drops, tx, pos, got >>

Close == /\ pc["session"] = "Close"
         /\ registered' = FALSE
         /\ mail' = <<>>
         /\ IF conn = "open"
               THEN /\ conn' = "closed"
               ELSE /\ TRUE
                    /\ conn' = conn
         /\ pc' = [pc EXCEPT !["session"] = "Accept"]
         /\ UNCHANGED << log, file, held, up, killed, kills, from, wire, 
                         applied, slave, drops, tx, pos, got >>

session == Accept \/ Register \/ ReadLog \/ Mailbox \/ Close

Connect == /\ pc["receiver"] = "Connect"
           /\ from' = Highest
           /\ wire' = <<>>
           /\ conn' = "asked"
           /\ pc' = [pc EXCEPT !["receiver"] = "Header"]
           /\ UNCHANGED << log, file, held, up, killed, kills, registered, 
                           mail, applied, slave, drops, tx, pos, got >>

Header == /\ pc["receiver"] = "Header"
          /\ wire # <<>> \/ conn = "closed"
          /\ IF wire = <<>>
                THEN /\ IF ReconnectAtEnd
                           THEN /\ pc' = [pc EXCEPT !["receiver"] = "Connect"]
                           ELSE /\ pc' = [pc EXCEPT !["receiver"] = "Die"]
                     /\ UNCHANGED << wire, got >>
                ELSE /\ IF Head(wire)[2] = "h"
                           THEN /\ got' = Head(wire)[1]
                                /\ wire' = Tail(wire)
                                /\ pc' = [pc EXCEPT !["receiver"] = "Write"]
                           ELSE /\ pc' = [pc EXCEPT !["receiver"] = "Failed"]
                                /\ UNCHANGED << wire, got >>
          /\ UNCHANGED << log, file, held, up, killed, kills, registered, mail, 
                          conn, from, applied, slave, drops, tx, pos >>

Write == /\ pc["receiver"] = "Write"
         /\ wire # <<>> \/ conn = "closed"
         /\ IF wire # <<>> /\ Head(wire)[2] = "w"
               THEN /\ wire' = Tail(wire)
                    /\ IF ~(DropSecondCopy /\ got <= Highest)
                          THEN /\ applied' = Append(applied, got)
                          ELSE /\ TRUE
                               /\ UNCHANGED applied
                    /\ pc' = [pc EXCEPT !["receiver"] = "Header"]
               ELSE /\ pc' = [pc EXCEPT !["receiver"] = "Failed"]
                    /\ UNCHANGED << wire, applied >>
         /\ UNCHANGED << log, file, held, up, killed, kills, registered, mail, 
                         conn, from, slave, drops, tx, pos, got >>

Failed == /\ pc["receiver"] = "Failed"
          /\ IF ReconnectOnError
                THEN /\ conn' = "closed"
                     /\ pc' = [pc EXCEPT !["receiver"] = "Connect"]
                ELSE /\ pc' = [pc EXCEPT !["receiver"] = "Die"]
                     /\ conn' = conn
          /\ UNCHANGED << log, file, held, up, killed, kills, registered, mail, 
                          from, wire, applied, slave, drops, tx, pos, got >>

Die == /\ pc["receiver"] = "Die"
       /\ slave' = "dead"
       /\ pc' = [pc EXCEPT !["receiver"] = "Done"]
       /\ UNCHANGED << log, file, held, up, killed, kills, registered, mail, 
                       conn, from, wire, applied, drops, tx, pos, got >>

receiver == Connect \/ Header \/ Write \/ Failed \/ Die

Drop == /\ pc["network"] = "Drop"
        /\ IF drops < MaxDrops
              THEN /\ conn = "open"
                   /\ \E k \in 0..Len(wire):
                        wire' = SubSeq(wire, 1, k)
                   /\ conn' = "closed"
                   /\ drops' = drops + 1
                   /\ pc' = [pc EXCEPT !["network"] = "Drop"]
              ELSE /\ pc' = [pc EXCEPT !["network"] = "Done"]
                   /\ UNCHANGED << conn, wire, drops >>
        /\ UNCHANGED << log, file, held, up, killed, kills, registered, mail, 
                        from, applied, slave, tx, pos, got >>

network == Drop

Kill == /\ pc["killer"] = "Kill"
        /\ IF kills < MaxKills
              THEN /\ ~killed
                   /\ killed' = TRUE
                   /\ kills' = kills + 1
                   /\ up' = FALSE
                   /\ registered' = FALSE
                   /\ mail' = <<>>
                   /\ IF conn = "open"
                         THEN /\ \E k \in 0..Len(wire):
                                   wire' = SubSeq(wire, 1, k)
                              /\ conn' = "closed"
                         ELSE /\ TRUE
                              /\ UNCHANGED << conn, wire >>
                   /\ pc' = [pc EXCEPT !["killer"] = "Kill"]
              ELSE /\ pc' = [pc EXCEPT !["killer"] = "Done"]
                   /\ UNCHANGED << up, killed, kills, registered, mail, conn, 
                                   wire >>
        /\ UNCHANGED << log, file, held, from, applied, slave, drops, tx, pos, 
                        got >>

killer == Kill

(* Allow infinite stuttering to prevent deadlock on termination. *)
Terminating == /\ \A self \in ProcSet: pc[self] = "Done"
               /\ UNCHANGED vars

Next == master \/ session \/ receiver \/ network \/ killer
           \/ Terminating

Spec == /\ Init /\ [][Next]_vars
        /\ WF_vars(master)
        /\ WF_vars(session)
        /\ WF_vars(receiver)

Termination == <>(\A self \in ProcSet: pc[self] = "Done")

\* END TRANSLATION

\* Every transaction applied once, in order, with none skipped.
OnceInOrder == applied = [i \in 1..Len(applied) |-> i]

\* The slave holds nothing its master has not committed.
NotAhead == Highest <= IF file > held THEN file ELSE held

\* The receiving thread never ends.
SlaveAlive == slave = "up"

\* Every commit reaches the slave in the end.
CaughtUp == <>(Len(applied) >= N)
=============================================================================
