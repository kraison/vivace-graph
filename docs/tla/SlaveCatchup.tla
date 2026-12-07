---------------------------- MODULE SlaveCatchup ----------------------------
(***************************************************************************)
(* A slave catching up with its master, and staying caught up.             *)
(*                                                                         *)
(* Each label is one atomic step.  The choices that matter:                *)
(*  - an append to the replication log is NOT atomic to a reader of the    *)
(*    file (#547): the header packet, then a write packet in two halves;   *)
(*  - a session registers for broadcasts before it reads the log;          *)
(*  - a dropped connection loses any suffix of what was in flight.         *)
(*                                                                         *)
(* Not modelled: a killed master or slave process, several slaves, the     *)
(* peer feed, and the slave's own log file.                                *)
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
  ReconnectOnError   \* ... and at an end, or a bad packet, inside one

(* --algorithm SlaveCatchup
variables
  log = <<>>,            \* pieces on disk: <<tx, 1..3>>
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
end define;

\* %commit under the manager lock: finalize-tx-persistence, then the
\* broadcast after apply-transaction.
fair process master = "master"
variable tx = 1;
begin
Append1:
  while tx <= N do
    if AppendInOneStep then
      log := log \o << <<tx, 1>>, <<tx, 2>>, <<tx, 3>> >>;
    else
      log := Append(log, <<tx, 1>>);
Append2:
      log := Append(log, <<tx, 2>>);
Append3:
      log := Append(log, <<tx, 3>>);
    end if;
Broadcast:
    if registered then
      mail := Append(mail, tx);
    end if;
    tx := tx + 1;
  end while;
end process;

\* make-slave-session-handler.
fair process session = "session"
variable pos = 1;
begin
Accept:
  await conn = "asked";
  conn := "open";
Register:                           \* add-slave-session
  registered := TRUE;
  mail := <<>>;
  pos := 3 * from + 1;              \* the first piece of id from + 1
ReadLog:                            \* stream-logged-transactions
  if conn # "open" then
    goto Close;
  elsif pos > Len(log) then         \* end of file
    goto Mailbox;
  elsif SendWholeOnly then
    if pos + 2 <= Len(log) then
      wire := wire \o Packets(log[pos][1]);
      pos := pos + 3;
      goto ReadLog;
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

end algorithm; *)
\* BEGIN TRANSLATION
VARIABLES log, registered, mail, conn, from, wire, applied, slave, drops, pc

(* define statement *)
Highest == IF applied = <<>> THEN 0 ELSE applied[Len(applied)]
Packets(t) == << <<t, "h">>, <<t, "w">> >>

VARIABLES tx, pos, got

vars == << log, registered, mail, conn, from, wire, applied, slave, drops, pc, 
           tx, pos, got >>

ProcSet == {"master"} \cup {"session"} \cup {"receiver"} \cup {"network"}

Init == (* Global variables *)
        /\ log = <<>>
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
        /\ pc = [self \in ProcSet |-> CASE self = "master" -> "Append1"
                                        [] self = "session" -> "Accept"
                                        [] self = "receiver" -> "Connect"
                                        [] self = "network" -> "Drop"]

Append1 == /\ pc["master"] = "Append1"
           /\ IF tx <= N
                 THEN /\ IF AppendInOneStep
                            THEN /\ log' = log \o << <<tx, 1>>, <<tx, 2>>, <<tx, 3>> >>
                                 /\ pc' = [pc EXCEPT !["master"] = "Broadcast"]
                            ELSE /\ log' = Append(log, <<tx, 1>>)
                                 /\ pc' = [pc EXCEPT !["master"] = "Append2"]
                 ELSE /\ pc' = [pc EXCEPT !["master"] = "Done"]
                      /\ log' = log
           /\ UNCHANGED << registered, mail, conn, from, wire, applied, slave, 
                           drops, tx, pos, got >>

Broadcast == /\ pc["master"] = "Broadcast"
             /\ IF registered
                   THEN /\ mail' = Append(mail, tx)
                   ELSE /\ TRUE
                        /\ mail' = mail
             /\ tx' = tx + 1
             /\ pc' = [pc EXCEPT !["master"] = "Append1"]
             /\ UNCHANGED << log, registered, conn, from, wire, applied, slave, 
                             drops, pos, got >>

Append2 == /\ pc["master"] = "Append2"
           /\ log' = Append(log, <<tx, 2>>)
           /\ pc' = [pc EXCEPT !["master"] = "Append3"]
           /\ UNCHANGED << registered, mail, conn, from, wire, applied, slave, 
                           drops, tx, pos, got >>

Append3 == /\ pc["master"] = "Append3"
           /\ log' = Append(log, <<tx, 3>>)
           /\ pc' = [pc EXCEPT !["master"] = "Broadcast"]
           /\ UNCHANGED << registered, mail, conn, from, wire, applied, slave, 
                           drops, tx, pos, got >>

master == Append1 \/ Broadcast \/ Append2 \/ Append3

Accept == /\ pc["session"] = "Accept"
          /\ conn = "asked"
          /\ conn' = "open"
          /\ pc' = [pc EXCEPT !["session"] = "Register"]
          /\ UNCHANGED << log, registered, mail, from, wire, applied, slave, 
                          drops, tx, pos, got >>

Register == /\ pc["session"] = "Register"
            /\ registered' = TRUE
            /\ mail' = <<>>
            /\ pos' = 3 * from + 1
            /\ pc' = [pc EXCEPT !["session"] = "ReadLog"]
            /\ UNCHANGED << log, conn, from, wire, applied, slave, drops, tx, 
                            got >>

ReadLog == /\ pc["session"] = "ReadLog"
           /\ IF conn # "open"
                 THEN /\ pc' = [pc EXCEPT !["session"] = "Close"]
                      /\ UNCHANGED << wire, pos >>
                 ELSE /\ IF pos > Len(log)
                            THEN /\ pc' = [pc EXCEPT !["session"] = "Mailbox"]
                                 /\ UNCHANGED << wire, pos >>
                            ELSE /\ IF SendWholeOnly
                                       THEN /\ IF pos + 2 <= Len(log)
                                                  THEN /\ wire' = wire \o Packets(log[pos][1])
                                                       /\ pos' = pos + 3
                                                       /\ pc' = [pc EXCEPT !["session"] = "ReadLog"]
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
           /\ UNCHANGED << log, registered, mail, conn, from, applied, slave, 
                           drops, tx, got >>

Mailbox == /\ pc["session"] = "Mailbox"
           /\ mail # <<>> \/ conn # "open"
           /\ IF conn = "open"
                 THEN /\ wire' = wire \o Packets(Head(mail))
                      /\ mail' = Tail(mail)
                      /\ pc' = [pc EXCEPT !["session"] = "Mailbox"]
                 ELSE /\ pc' = [pc EXCEPT !["session"] = "Close"]
                      /\ UNCHANGED << mail, wire >>
           /\ UNCHANGED << log, registered, conn, from, applied, slave, drops, 
                           tx, pos, got >>

Close == /\ pc["session"] = "Close"
         /\ registered' = FALSE
         /\ mail' = <<>>
         /\ IF conn = "open"
               THEN /\ conn' = "closed"
               ELSE /\ TRUE
                    /\ conn' = conn
         /\ pc' = [pc EXCEPT !["session"] = "Accept"]
         /\ UNCHANGED << log, from, wire, applied, slave, drops, tx, pos, got >>

session == Accept \/ Register \/ ReadLog \/ Mailbox \/ Close

Connect == /\ pc["receiver"] = "Connect"
           /\ from' = Highest
           /\ wire' = <<>>
           /\ conn' = "asked"
           /\ pc' = [pc EXCEPT !["receiver"] = "Header"]
           /\ UNCHANGED << log, registered, mail, applied, slave, drops, tx, 
                           pos, got >>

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
          /\ UNCHANGED << log, registered, mail, conn, from, applied, slave, 
                          drops, tx, pos >>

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
         /\ UNCHANGED << log, registered, mail, conn, from, slave, drops, tx, 
                         pos, got >>

Failed == /\ pc["receiver"] = "Failed"
          /\ IF ReconnectOnError
                THEN /\ conn' = "closed"
                     /\ pc' = [pc EXCEPT !["receiver"] = "Connect"]
                ELSE /\ pc' = [pc EXCEPT !["receiver"] = "Die"]
                     /\ conn' = conn
          /\ UNCHANGED << log, registered, mail, from, wire, applied, slave, 
                          drops, tx, pos, got >>

Die == /\ pc["receiver"] = "Die"
       /\ slave' = "dead"
       /\ pc' = [pc EXCEPT !["receiver"] = "Done"]
       /\ UNCHANGED << log, registered, mail, conn, from, wire, applied, drops, 
                       tx, pos, got >>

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
        /\ UNCHANGED << log, registered, mail, from, applied, slave, tx, pos, 
                        got >>

network == Drop

(* Allow infinite stuttering to prevent deadlock on termination. *)
Terminating == /\ \A self \in ProcSet: pc[self] = "Done"
               /\ UNCHANGED vars

Next == master \/ session \/ receiver \/ network
           \/ Terminating

Spec == /\ Init /\ [][Next]_vars
        /\ WF_vars(master)
        /\ WF_vars(session)
        /\ WF_vars(receiver)

Termination == <>(\A self \in ProcSet: pc[self] = "Done")

\* END TRANSLATION

\* Every transaction applied once, in order, with none skipped.
OnceInOrder == applied = [i \in 1..Len(applied) |-> i]

\* The receiving thread never ends.
SlaveAlive == slave = "up"

\* Every commit reaches the slave in the end.
CaughtUp == <>(Len(applied) >= N)
=============================================================================
