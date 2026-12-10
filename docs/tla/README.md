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
TLA2TOOLS=/path/to/tla2tools.jar docs/tla/check.sh 2    # 2 minutes
TLA2TOOLS=/path/to/tla2tools.jar docs/tla/check.sh      # 3: 6 minutes
TRACE='with #547, one drop' TLA2TOOLS=... docs/tla/check.sh
```

Each line is one version of the design and what TLC found; the script
exits 1 when that is not what the case expects. `TRACE` prints the
steps to the violation of the case it names. After editing the
algorithm in a spec's comment, translate it again:
`java -cp tla2tools.jar pcal.trans -nocfg SlaveCatchup.tla`.

## SlaveCatchup: a slave catching up with its master

Four rules: every transaction is applied once and in order
(`OnceInOrder`), the slave holds nothing its master has not committed
(`NotAhead`), the slave's receiving thread never ends (`SlaveAlive`),
and every commit reaches the slave in the end (`CaughtUp`).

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
| both fixes, a master killed once | a transaction is never sent (#551) |
| and a recovery that logs it once its file is gone, one kill | passes |
| the same, killed again in that recovery | a transaction is never sent |
| and a recovery that logs it first, two kills: **the code now** | passes |

The second row passes and the code was still wrong: an append is not
one step to a reader of the file. What counts as one step is the part
of a spec to review first.

The last row was also run with a dropped connection as well as the two
kills: it passes, in 2,693,134 states and about ten minutes.

| Step | Code |
|---|---|
| `Commit`, `Append1` to `Append3` | `%commit`, under the manager lock: `finalize-tx-persistence`, the rename and the append |
| `Apply`, `Broadcast`, `Cleanup` | `apply-transaction` and its `:after`; then `cleanup-transaction` |
| `Recover` to `RecoverCleanup` | `recover-transactions`: `log-recovered-transactions`, then the replay |
| `Open` | `init-replication-log`: each open starts a log |
| `Accept`, `Register`, `ReadLog`, `Mailbox`, `Close` | `make-slave-session-handler`, `stream-logged-transactions` |
| `Connect`, `Header`, `Write`, `Failed`, `Die` | `slave-loop`, `follow-master`, `receive-transaction`, `apply-replicated-transaction` |
| `Drop` | the network: any suffix of what was in flight is lost |
| `Kill` | the master's process ends; its files stay |

Not modelled: a killed slave process, more than one slave, commits that
overlap, the peer feed, the slave's own transaction files.
