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
TLA2TOOLS=/path/to/tla2tools.jar docs/tla/check.sh      # 1 minute
TLA2TOOLS=/path/to/tla2tools.jar docs/tla/check.sh 5    # 5 minutes
TRACE='with #547, one drop' TLA2TOOLS=... docs/tla/check.sh
```

Each line is one version of the design and what TLC found; the script
exits 1 when that is not what the case expects. `TRACE` prints the
steps to the violation of the case it names. After editing the
algorithm in a spec's comment, translate it again:
`java -cp tla2tools.jar pcal.trans -nocfg SlaveCatchup.tla`.

## SlaveCatchup: a slave catching up with its master

Three rules: every transaction is applied once and in order
(`OnceInOrder`), the slave's receiving thread never ends
(`SlaveAlive`), and every commit reaches the slave in the end
(`CaughtUp`).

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

The second row passes and the code was still wrong: an append is not
one step to a reader of the file. What counts as one step is the part
of a spec to review first.

| Step | Code |
|---|---|
| `Append1` to `Append3`, `Broadcast` | `%commit`: `finalize-tx-persistence`, then `apply-transaction :after`, under the manager lock |
| `Accept`, `Register`, `ReadLog`, `Mailbox`, `Close` | `make-slave-session-handler`, `stream-logged-transactions` |
| `Connect`, `Header`, `Write`, `Failed`, `Die` | `slave-loop`, `stream-transaction-to-disk`, `apply-replicated-transaction` |
| `Drop` | the network: any suffix of what was in flight is lost |

Not modelled: a killed master or slave process, more than one slave,
the peer feed, the slave's own transaction files.
