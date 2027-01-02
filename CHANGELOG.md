# Changelog

All notable changes to VivaceGraph are recorded here.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html):
`MAJOR.MINOR.PATCH` — MAJOR for incompatible changes (including on-disk storage
format bumps), MINOR for backward-compatible features, PATCH for backward-compatible
fixes. The `## [Unreleased]` section accumulates changes on the `experiment` branch
between releases; cutting a release renames it to the new version and dates it.

## [Unreleased]

### Added

- **A device's store is restored from its checkpoint after a power
  loss, and then synced in full** (#10121). Units 1 to 3 left a
  device's store out: what a device pulled has no record in its log,
  so a checkpoint and the log above it do not hold all of it. An open
  as a device, on disk under `:if-not-closed :recover` and in memory,
  now restores the store as any other, replays the device's own ops
  (see "A device's replay reconciles" under Changed), and leaves two
  marks: `pull-pending.dat`, by which that open builds the views and
  indexes again from the nodes, and `resync-needed.dat`, by which the
  next `peer-sync` is a full resync that brings back what the device
  had pulled and purges what the hub no longer ships. The device's
  own ops that were not pushed survive. The mark stays through a clean
  close, and goes when a sync ends with nothing deferred. At that end
  the views and the vector segments are built once more
  (`finish-lost-pull-resync`): both leave out an edge whose end is not
  in the store, and nothing put such an edge back when its end was
  shipped again. A memory device that had lost a pull had the same gap.
  Commits wait for that rebuild; a view's function that signals in it
  is logged and leaves the mark. The unique and spatial indexes are not
  built again there (#10132).
  `compact-device` and `migrate-graph` carry the mark to the store they
  write: a device on disk had no such file before, and a compaction
  would have dropped it. A device's
  files opened in another role are not restored, as before; a restore
  that was cut is finished by whoever opens the store next, and that
  open marks a device's files too.

- **An open restores a store from its checkpoint after a power loss**
  (#10120). With `:if-not-closed :recover` from its caller,
  `open-graph` now looks before it reads a file of the store. When the
  store's marker is of another boot of the machine, or a flush of its
  commit log failed in an earlier boot, and the store has a whole
  checkpoint that its log reaches back to and can be read through
  above, the open replaces the
  store's files by the checkpoint's, replays the log above it, and
  signals `store-restored-warning` with the checkpoint's id and the
  number of records replayed. The restore notes itself in
  `checkpoints/restoring` first, so a power loss or a kill during it
  is met by the next open, which restores again. It leaves the log,
  the dumps, the checkpoint, and a store's conflicts, rejections,
  policy and migration record as they were, and asks for the room it
  needs before it touches anything (`disk-room-low-error`). A store
  whose checkpoint is older than a change without a log record
  refuses with `unlogged-change-error` (restarts `restore-anyway` and
  `trust-files`). A
  store with no checkpoint that can be used is opened as before, with
  `files-not-trusted-warning`; under `*refuse-untrusted-files*`, which
  is off until a store takes checkpoints by itself (#10122), it
  refuses with `no-whole-checkpoint-error` (restart `trust-files`). A
  device's store has an entry of its own below (#10121). An open that fails
  after its restore leaves a note, and the next open signals the
  warning. A store whose log was in doubt could not be opened at all
  before; after a restart it now can, when it has a checkpoint and the
  note of doubt could be written with its boot (not on a full disk).

- **`store-open-finding` says what an open of a store would find, by
  its files alone** (#10120): `:restoring` (a restore from a
  checkpoint was cut), `:log-in-doubt-now` and `:log-in-doubt` (a
  flush of the commit log failed, in this boot of the machine or an
  earlier one), `:power-loss`, `:killed` or `:clean`. The log's note
  of doubt now holds the boot it was written in; an older engine's,
  which is empty, reads as this boot's. A `make-graph` refuses a
  directory that holds the note of a restore that was cut.

- **`checkpoint-graph` takes a whole copy of a store's files while
  the store is in use** (#10119). The copy is the directory
  `checkpoints/<id>/` of the store, `<id>` the store's highest
  transaction id at the copy in 16 hex digits; it holds every file of
  the store outside `tx/`, `txn-log/`, `checkpoints/` and a hub's
  `disclosed/`, and a `transaction-id.dat` of its own. Writers wait at
  the store's gate while the files are copied; scans, lookups and
  transactions that only read go on. The copy is flushed to the disk
  before it is renamed into place, and the checkpoint before it is
  deleted after. `graph-checkpoint-id` answers the id of a store's
  whole checkpoint, which an open reads again; an open also clears
  what a checkpoint that was cut left behind. A checkpoint asked for
  when nothing was written since the last one of this open returns
  that one's id and copies nothing. It refuses a store that is
  closed, stopped or being detached (`store-not-accepting-error`), a
  call from inside a write of the same store
  (`checkpoint-inside-write-error`, which `close-graph` signals too
  from inside a write while a checkpoint is being taken), a store
  without a commit log,
  and a volume that is known to lack room for the copy and a tenth
  more (`disk-room-low-error`). **A store's commit log is kept above
  its checkpoint**, in every role and at an open and a close too: the
  records above it are what a restore goes on with. A plain store,
  which used to let go of its log up to what its files hold, now
  keeps what it wrote since its last checkpoint, without a bound
  until #10122 gives one; a newer checkpoint lets the log below it
  go. **Nothing restores from a checkpoint
  yet**: that is the next unit (#10120), and until a later one
  (#10122) no store takes a checkpoint unless its program calls this.
  Not run on Windows (#10127).
- **A store has a gate that its writers pass** (#10119, the second
  unit of the checkpoint work, #10082). A commit that has a record, a
  slave's apply, a device's pull, an index or a view built again, a
  count rebuild and a vector segment's reset each enter their store's
  gate before they take the transaction manager's lock
  (`store-gate.lisp`). A checkpoint closes the gate, so that it can
  copy the store's files with no writer in them while readers go on. A transaction that only read is not a writer:
  its commit still draws an id and writes the mark, and no longer
  writes a record of an empty plan to `count-journal.dat`. Past
  `*maximum-transaction-attempts*` a transaction enters the gate
  before it takes the lock, whether or not it writes. The writers
  that take no manager lock enter it too: a class or a view declared
  on an open store, `save-views`, `delete-view`, the index and
  segment rebuilds, `compact-vertices`, `compact-edges`, the
  migration record, a peer's conflict, rejection, clock, cursor and
  acknowledgement files. Three that run long pass it piece by piece,
  so that a checkpoint can come in between: `gc-heap` in runs of
  1,024 frees, `rebuild-vector-segment-batched` for each vector, and
  a dump's replay (`recreate-graph`) for each batch.
- **A store's marker knows the boot it was written in** (#10118, the
  first unit of the checkpoint work, #10082). `.dirty` now holds a
  second line, the machine's boot identity, and is flushed to the disk
  with its directory. `store-stop-kind` reads how a store was last
  left, from its files alone: `:clean`, `:killed` (a marker of this
  boot, or an older engine's without one), `:power-loss` (a marker of
  another boot, or a machine with no boot identity: the files may be
  torn) or `:log-in-doubt`. `store-closed-cleanly-p` answers as
  before. An older engine that opens the store writes a marker
  without the second line, which reads as `:killed`.
- **An open and a make write their marker first** (#10118). The
  marker is on the disk before a make creates a file and before an
  open rewrites `schema.dat` or builds an index again, where it used
  to follow them. An open that is refused or fails before it changed
  the store flushes the store's files, then deletes the marker it
  wrote; if that flush fails the marker stays. A recovering open
  keeps the marker it found until it has recovered, and then replaces
  it by a rename, so that an open that fails leaves what the marker
  said. An open of a folder that holds no store writes nothing there.
- **A clean close puts the whole store on the disk** (#10118). Before
  it takes the marker away, `close-graph` now flushes every file of
  the store's directory outside `tx/`, `txn-log/` and `checkpoints/`,
  then each directory, and the store's directory once more after the
  marker is gone. It used to flush the mapped tables and the log's
  records alone: the schema, the views, the index roots, the vector
  segments, the mark and a peer's files were left to the system, and
  a power loss soon after a close could leave a store that looked
  closed and was not whole. A flush that fails keeps the marker and
  signals `close-lost-writes-error`, as a failed flush of a table
  does. What the process cannot open is not the store's and is passed
  over: another user's file or folder, a pipe, a link that leads
  nowhere. `snapshot` flushes a dump before it gives it its name.
- **An open says when the machine went down** (#10118).
  `store-not-closed-cleanly-error` carries what the marker said
  (`store-not-closed-found`, `:killed` or `:power-loss`). For
  `:power-loss` its report no longer tells the operator to delete the
  marker, which would vouch for files that may be torn. Under
  `:if-not-closed :recover` such an open signals
  `files-not-trusted-warning` and goes on as after a killed process,
  as it did before without a word: no checkpoint exists to restore
  from yet. `open-memory-graph` warns the same way. A service that
  is killed at shutdown and started after the boot reads as
  `:power-loss` too: no file tells an orderly shutdown from a power
  cut.
- **The system directory's writes reach the disk** (#10118). The
  clock's ceiling, each line of the type registry, the store registry,
  the clock's journal and the schema manifest, and a restore's
  manifest are flushed before what they record is used; a file made
  there is flushed with its directory. Until now a power loss could
  take back the ceiling, and ids below it were then issued a second
  time. A ceiling or a registry line that cannot be flushed signals,
  and the id it guarded is not handed out, by that call or a later
  one, until a flush succeeds. The cost: one flush for each block of
  4,096 ids and at each open and close of the clock; one of the file
  and one of the directory for each new type or store name, and for
  each line of the clock's journal, which every open and make with a
  clock writes.
- **A commit is on the disk when it returns** (#10077, the second unit
  of #10085). A plain store on disk keeps one commit log,
  `tx/log-<number>.vgl`: a commit's record is appended under the commit
  lock, where the commit takes effect, and the log is flushed past it
  before `with-transaction` returns, by a flush that the commits
  waiting at that moment share. Three levels, `:durability` of
  `make-graph`, `open-graph` and `with-transaction`: `:strict` (on the
  disk before anybody can read it), `:flushed` (the default) and
  `:relaxed` (within `*log-flush-interval*`, 5 ms). A record that
  cannot be appended refuses the commit (`log-append-error`); a log
  that cannot be flushed stops the store, and a commit that was not on
  the disk signals `commit-not-durable`. So does an error in the
  writing after the append: a stopped store commits nothing until it
  is closed and opened, where it went on before with part of a
  transaction (#10045 has the rest). `open-graph` refuses a store
  whose log may be behind its data (`log-behind-data-error`) or is
  damaged before its last segment (`commit-log-damaged-error`). **No
  release yet says that a store survives a power loss**: the records
  are on the disk, and the checkpoints that bring a store back from
  them are #10082. The manual, chapter 5, "When a commit is on the
  disk"; `docs/commit-steps.md`.

- **Nothing leaves a store before it is on the disk** (#10078, the
  third unit of #10085). A master, a slave, a hub and a device on disk
  keep the commit log. A master's session sends from it, up to its
  flushed id; a hub flushes it before it answers a pull or acknowledges
  a push, and a device before it pushes. So a power loss leaves no
  slave or device with something that its master or hub has lost. A
  slave appends each transaction to its own log before it applies it,
  and its open finishes one that a kill cut; a `:strict` slave flushes
  first. A peer's commit is one record, with the op's identity and its
  field stamps: a peer that cannot record its own op stops, and its open
  finishes the commit, where later commits went ahead before and the
  next open applied the op over them (#10045). A store that has stopped
  ships nothing and takes nothing from a device. A store that a master,
  a hub or a device has opened keeps every segment of its log, in
  whatever role it is opened later (`tx/log-feeds`), until #10080.
  `open-graph` takes `:replication-filter`. The rules are checked by `docs/tla/Commit.tla`;
  the manual, chapters 5, 10 and 16.

- **A rule can make the thing it concludes about** (#649). `(thing-key
  PART...)` as the key of a rule head's subject or object spells the key
  from the body's values, and the run makes the node when the store has
  none, in the same transaction as the claim, through the function
  `register-thing-maker` holds for the namespace. Such a rule is refused
  when a claim goal in its body leads back to its own conclusions.
  `rule-report-made` counts the nodes made; a
  missing or failing maker refuses the run with the new tag
  `:thing-maker`, and so, instead of the class's own name, does a unique
  or value constraint of a class that is no claim's. Rules without
  `thing-key` behave as before. `docs/rules.md`, "Things a rule makes".
- **The store's migration** (#636): a store written before link
  claims, derivations as edges and producer edges is moved once, in
  place, before it serves. `def-store-migration` declares a step (its
  phase, its order, what it depends on, whether a store has work, and
  its batched run); each store keeps `migrations.sexp`, the steps it
  has had. `open-graph` refuses a store with work for a before-serving
  step (`store-migration-pending`) unless given
  `:if-migration-pending :migrate`, which copies the closed store to
  `:migration-backup` first, or `:open`; a store with nothing to move
  opens as before and writes nothing. `migrate-store` runs the rest.
  The engine's steps move a declared link relation's vertex claims to
  link claims (identity, every version's slots and stamps,
  retraction, and each version's commit epoch carried, so
  `claim-commit-epoch` and `:as-of-epoch` reads answer as before;
  `claim-moved-from` and `moved-claim` find a moved claim by its old
  id, and REST and the GUI redirect one), the rules layer's derivation
  records to edges, and the endpoint sweep. An end with no node stops
  the move before it writes (`migration-unresolved-ends`,
  `unresolved-link-ends`); an end that existed and is gone leaves its
  claim a vertex, as history. `drop-stored-slots` drops the stored
  value of a slot a class no longer declares. Manual, "Moving a store
  written before"; the porting guide, section 8.

- **The test runners work in Git Bash on Windows** (#10003, the port's
  first step). They share `tests/env.sh` for the source registry and the
  heap, which `GRAPH_DB_TEST_HEAP` sets (in MB; 16384 without it, 2048
  on Windows). On Windows `graph-db.asd` has Hunchentoot leave out
  OpenSSL, unless Hunchentoot is already loaded. `tests/windows.sh` runs
  the suites that pass there; `docs/windows.md` says what Windows needs.
  `win32.lisp` stands in for `posix.lisp` there: files, locks, renames,
  links, sparse files, random bytes and the boot identity so far. A
  rename waits up to a second for a program that holds the file.

- **Files are mapped, grown and flushed on Windows** (#10003,
  `win32-map.lisp`). `mmap.lisp` reaches the operating system through six
  operations, which `posix.lisp` has for Linux and macOS and
  `win32-map.lisp` for Windows. Nothing changes on Linux and macOS.

- **A store can be made, committed to, closed and opened again on
  Windows** (#10003), and moved to Linux and back while closed. The next
  open recovers what a killed process had committed (#10008). Shadows,
  swaps, restore, compaction and backup work there too (#10009). What is
  still to come: `docs/windows.md`.

- **Replication on Windows** (#10011). A slave there applies every
  transaction it is sent, also two that arrive together, and notices that
  its master has gone and connects again. It waits on the socket itself
  (`wait-for-socket`), since usocket's wait there misses what the stream
  has already read and never reports the end of a connection. A master
  or hub on a port that is taken is refused there, as on Linux, also when
  the other program listens on one address only.
  A slave that has left ends its session quietly, and a device tries again
  when its hub cannot be reached, as on Linux. TCP keep-alive is on there
  too, with the same times (`*replication-keepalive*`). On a disk that is
  almost full a slave writes nothing and asks its master again, and a
  device's `peer-sync` signals `disk-room-low-error`.
  `tests/replication-runs.sh` runs the four cross-process replication runs,
  also with one end on another host.

- **A copy of a store keeps its holes on Windows** (#10009): a shadow
  and a migration's backup of a new store take about 2 MB there, not its
  whole 12 GB. A copy to a disk without sparse files, a USB stick with
  exFAT for instance, is refused.
- **A commit is refused while the disk is almost full, on Windows**
  (#10008): `disk-room-low-error`, with less free than
  `*minimum-disk-room*` (256 MB) and twice the transaction's size; and an
  open that has transactions to replay. Nothing is changed. There a
  store's files have holes, and a write into one that the disk cannot
  take would stop a commit half applied. Linux and macOS do not check yet
  (#10031).

- **A flush on Windows goes in pieces of 64 MB** and is tried again while
  NTFS's own journal is full, error 1502 (#10008). A guess at what keeps
  clear of the crash of 2026-12-23, when five images flushed at once.

- **The rest of the engine's suites run on Windows**, with the algorithms
  (#10010). What failed there was the tests' own: fixtures that left their
  system clock open, and an old store's archive with a file Windows cannot
  delete. The clean-up of old test folders went through a
  link or a junction there and deleted what it led to; now it stops at one.
  `tests/windows.sh` takes whole test systems too (`graph-db/rules-test`),
  and works in a folder whose name has letters outside ASCII, as do the kill
  checks. `tests/run-system-tests.sh` and `tests/run-suite.sh` fail what
  runs no checks, and `tests/windows.sh` and `tests/commit-kill.sh` fail
  what they never came to. On Linux the clean-up of a test folder that is
  itself a link no longer empties what it leads to.

- **A store made on Linux opens on Windows, and the other way round**
  (#10010): closed, left open, or killed half way through a commit; a
  snapshot replays too. `store-exchange-suite` opens one of each from each
  system, which `tests/store-exchange.sh` makes.

- **`COVER_SUITES` limits `tests/coverage.sh` to the named suites** of
  the main suite (#10003).

- **`transaction-committed-p`** (#10029): whether a transaction took
  effect, for a caller whose time limit went off round it. Manual,
  Chapter 5, "A time limit round a transaction".

- **`docs/commit-steps.md`**: a commit's steps in order, and the locks
  its writing takes. `tests/commit-kill.sh` kills a process before each
  step (#10029).

- **`write-during-commit-error`** (#10053) and **`index-entry-error`**
  (#10043): a commit refused because of what one of your functions did, or
  a key it gave. Manual, Chapter 5, "A time limit round a transaction".

- **An HTTP server on Windows has its port alone and ends its
  connections** (#10012), for `start-gui` and `start-rest`. Windows let two
  programs listen on one port, and gave the connections to one of them: a
  second server is now refused, as on Linux, also when the other program
  listens on every address and the server on one. A connection that says nothing
  is ended at Hunchentoot's 20 s, where SBCL on Windows kept no limit and
  the thread waited for good. An answer sent before the request was read,
  such as the GUI's 413 for a body too large, arrives: Windows throws away
  what a client has not read yet when a server closes with input unread, so
  the server first ends its own side and drops what still comes, for 2 s at
  most. An IPv6 address works; USOCKET listened on every IPv4 address
  instead.

- **REST users on Windows** (#10012). `graph-db::*openssl-bin*` names the
  `openssl` that checks a login, as `*htpasswd-bin*` names what writes the
  password file; either may be a list of a program and its first arguments.
  `docs/windows.md`, "REST users", says how to do without `htpasswd`.

### Changed

- **A device's replay reconciles its own ops with what the store
  holds** (#10121). What a device pulled has no record in its log, so
  a memory device that is killed, and any device put back from a
  checkpoint, can replay an op of its own on a node that is not in
  the store. An update of such a node now makes it, and a delete of
  one is dropped; the full sync that follows brings the rest. On disk
  the update failed the open with `nonexistent-key-error`. In memory
  the edited node was found by its id and was in no scan by type, and
  a deleted one was found as a tombstone: the edited node is now in
  the scans, and the deleted one is not in the store. A node that one
  transaction made and deleted is replayed as before. A write that
  had to be reconciled shows that a pull was lost: the replay then
  marks the store for a full sync itself, also where nothing was
  restored (a power loss with no checkpoint). A hub's, a slave's and a
  plain store's replay are unchanged.

- **A memory graph's checkpoint copies the files beside its image
  first, then writes the image, and its open restores those files
  after a power loss** (#10120). The image is written whole and is
  trusted; its schema, views, vector segments and a peer's files are
  written in place, as a store on disk's are. `open-memory-graph` now
  puts them back from `checkpoints/<position>/` when the store's
  marker is of another boot, or a flush of its log failed in an
  earlier one, and replays the log above the image as before; it
  signals `store-restored-warning`. The other order of the checkpoint
  could leave an image ahead of those files, holding ops whose stamps
  and ids were in no file. A memory device's files are restored the
  same way since #10121.

- **An open's replay applies each record of the commit log as it reads
  it** (#10120), where it gathered every record above the store's mark
  in memory first: above a checkpoint the log has no bound. A replayed
  vector of another width than its segment's, which a restore across a
  `reset-vector-segment` can meet, no longer fails the open: the
  segment is built again from the nodes after the replay.
  `segment-put` signals `vector-dimension-mismatch`, an `error` as
  before.

- **In a store that has a checkpoint, `reset-vector-segment`,
  `delete-view` and `replay` of a dump into the open store each end
  with a new one** (#10120). No log record says any of the three, so
  a restore from a checkpoint taken before one would bring back the
  old segment width, the view, or a store without the dump's nodes.
  Each takes a checkpoint before it returns, and writers of the store
  wait for its copy, which needs the room of the store's data. In a
  store that has no checkpoint the three do what they did before. A store counts
  such changes in two files, `tx/unlogged`, raised and flushed before
  the change, and `unlogged.dat`, which a checkpoint copies; a
  checkpoint whose copy is behind is not restored from. From inside a
  write of the same store each of the three now signals
  `checkpoint-inside-write-error`, before anything is changed. A
  reset with no segment to drop or of a segment in use, a delete of a
  view that is not there, and a `replay` at a make, do none of this.

- **A checkpoint no longer holds four files, and each is flushed at
  its write instead** (#10120): a hub's `conflicts.dat` and
  `rejections.dat`, a store's `policy.dat` and its `migrations.sexp`.
  Each is the store's record of something that is in no log, so a
  restore from a checkpoint must not put an older one back. Each is
  replaced whole by a rename, with the new file flushed before the
  rename and the directory after; the migration record's write
  flushes the store's commit log first, so that it never says a step
  is done before the step's commits are on the disk.
  `write-store-migration-record` takes the open store as an optional
  third argument for that.

- **A memory graph's checkpoint copies the files beside its image,
  and holds writers at the gate** (#10119). `checkpoint-memory-graph`,
  and each close that writes an image, now copy the schema, the views,
  the vector segments and a peer's files to `checkpoints/<position>/`,
  flushed before the rename, and delete the copy before: those files
  are written in place, and the image, which is written whole, does
  not hold them. `checkpoint-graph` on a memory graph does the same
  and returns the image's position. The checkpoint closes the store's
  gate before it takes the manager's lock, so a call from inside a
  write of the same store, or under the manager's lock, now signals
  `checkpoint-inside-write-error` where the recursive lock used to let
  it through. `compact-device` deletes a memory device's
  `checkpoints/`.
- **A shadow copy and a migration's backup are on the disk when they
  are used, and leave `checkpoints/` out** (#10119; #10118's review).
  `shadow-store` and `open-graph :migration-backup` flush every file
  and directory of the copy they make, and the directory that lists
  it.
- **A scan of a type that a store holds no node of no longer grows
  the store's type index** (#10119). Type ids come from the registry
  that every store of a system directory shares, so a store's type
  index (`vertex-index.dat`, `edge-index.dat`) has room for the
  highest id it holds a node of. A scan of a type whose id is past
  that used to extend the file; it now finds nothing and writes
  nothing. The first node of such a type extends it, as before.
- **A hub's list of what each device was sent is flushed at each
  write, and `policy.dat` is replaced whole** (#10119).
  `disclosed/<origin>.dat` is written to a `.tmp` file that is
  flushed, renamed into place and followed by a flush of its
  directory; it used to be renamed without a flush. A pull that a hub
  serves pays two flushes more, and a close no longer flushes
  `disclosed/`. `set-store-recovery-policy` writes `policy.dat.tmp`,
  flushes it and renames it, where it wrote `policy.dat` in place: a
  reader, or a copy of the store taken meanwhile, has the old policy
  or the new.
- **An open that is no peer's refuses a store with a peer's op to
  finish** (#10115). A hub's or a device's store with a record above
  its highest id applied, or with a `.txn` file that an older engine's
  kill left, opened as a plain store, a master or a slave: the open
  applied the op's writes and recorded nothing of it, so the op was not
  known when its device pushed it again, and a hub then failed on it;
  its field stamps and its author were lost too. `open-graph` and
  `open-memory-graph` now signal `unfinished-peer-op-error` there and
  apply nothing. **Open such a store in its own role first**, with
  `:if-not-closed :recover`. A store that was closed opens in any role,
  as before. Every commit of a hub is a peer's op, so a copy of a
  running hub's store that is started where the hub is off is refused:
  for a copy that will not be a peer's again, the restart
  `apply-unrecorded` goes on as before. The manual, chapter 16, "A peer
  that is killed".

- **A commit log lets go of what nobody needs any more, and a reader
  that is behind is told** (#10080, the fifth unit of #10085). Until
  now a log that slaves or devices are sent from kept every segment,
  and every open read them all.
  - **What goes.** A segment that is not the last, the oldest first,
    once the store's own files hold it. A master and a hub keep, beyond
    that, what a slave they are connected to was not sent yet, what a
    pull that is being answered has not had, and a size for slaves and
    devices that are away: `:log-keep-size`, octets, of `make-graph`,
    `open-graph`, `make-memory-graph` and `open-memory-graph`; `nil`
    keeps every segment. **A hub keeps `*log-keep-size*`, 256 MiB, by
    default; a master keeps every segment unless it is given a size**,
    because nothing makes a slave again from a copy of its master yet
    (#10099). A device keeps the ops its hub has not acknowledged. A
    store that has fed and is opened in a role that does not feed still
    lets nothing go.
  - **When.** The log's own thread looks when a segment is begun, when
    a session reads on into another segment and when a reader ends; an
    open looks after its replay, and a close and a memory graph's
    checkpoint look too. No commit waits for it. **A plain store and a
    slave so let go of segments while they run**, not only at an open
    and a close, and an open leaves the log empty where it left the
    last segment's records before.
  - **BREAKING: a slave that is behind is refused.** A slave whose
    last transaction is below where its master's log starts was sent
    what was left, with a gap and without a word; a store that was a
    plain store before an older engine made it a master could do that
    to a new slave. The master's handshake now says where its log
    starts, and the slave signals `slave-behind-error` in its
    replication thread, which ends (`replication-ended-by`); it does
    not connect again. Such a slave is made again, empty, from a
    master that has its whole log.
  - **A device that is behind is sent its whole scope**, by itself, as
    after `register-peer-device`: nothing on the wire changes. The hub
    then takes as held only what that pull's acknowledgement names.
  - **An open reads a segment in pieces of a mebibyte**, where it read
    each record with two calls: 64 MiB of small records in 0.46 s where
    it took 3.4 s, on the development machine
    (`docs/perf-baselines.md`).
  - **BREAKING: an older engine refuses a memory graph of this one.**
    Its image, `graph.img`, begins with eight octets that an engine
    before the commit log does not accept (versions 10 and 11): it
    would have opened the graph without the commits since its last
    checkpoint. `make-memory-graph` writes an image, and the first open
    of a memory graph that 5.3 or an earlier engine wrote writes its
    image again, once, which takes its `.txn` files' place. Older
    images still open here. **There is no way back but a snapshot and
    `replay`**, as for a store on disk.
  - **Upgrading.** The `tx/replication-*.log` files that an engine
    before the commit log left a master or a peer are the oldest part
    of what it sends, and go by the same rules: on a hub and on a
    master that is given a size they are deleted once nobody needs
    them. A master with no size keeps them, and so does any open of
    such a store in a role that does not feed. **A store whose commit
    log an `experiment` build since #10077 made over a store that
    already held transactions** has a first segment numbered 1, with
    its first record above the mark of that day: until that segment
    goes, such a log is taken to start at 0. A master made that way
    from a plain store, with no replication logs, so still sends a new
    slave its log from that record on, as before this change.

- **A memory graph's journal is the commit log** (#10079, the fourth
  unit of #10085). A memory graph commits as a store on disk does: one
  record appended to `tx/log-<number>.vgl` and flushed before the
  commit returns, in place of a `.txn` file for each commit that
  nothing flushed. `make-memory-graph` and `open-memory-graph` take
  `:durability`; the default is `:flushed`, so a commit now waits for a
  flush (`:relaxed` for a bulk load or a test that needs none). An
  open restores the image and applies the log's records above the
  image's *position*, the highest id applied when it was written, and
  nothing else. A checkpoint flushes the log, writes the image, and
  then deletes the segments the image holds, the oldest first; a hub's
  or a device's log, which the other side is sent from, lets go of
  less (#10080, above; `compact-device` deletes a memory device's). A
  close with
  `:snapshot-p nil` deletes nothing. A graph that has stopped writes
  no image: `checkpoint-memory-graph` signals
  `store-not-accepting-error`, and the next open applies the log over
  the last image. **A memory graph that 5.3 or an earlier engine wrote
  opens as it is**: its `.txn` files above the image's position are
  applied once, and that open's image takes their place (#10080); a
  file at or below the position is no longer replayed over a newer
  image.

- **A commit log's segment has its room ahead** (#10090). The segment
  that is appended to is given zeros before its records reach them:
  64 KiB at first, then twice its records, up to a mebibyte at a time
  (`*log-room-first*`, `*log-room-step*`). A flush of a file that
  grows also commits the filesystem's journal for the new length; a
  flush of one with its room writes the records alone. A roll and a
  close cut a segment back to its records, an open cuts what a killed
  process left in the last one, and a record that cannot be written
  takes the room with it. A store's `tx/` holds up to a mebibyte more
  while it is open, and a full disk refuses a commit that much sooner.
- **BREAKING: a plain store on disk is at storage version 4**
  (#10077). Its commits go to a commit log in place of a `.txn` file
  each, and an open applies the records above the highest id applied
  and nothing else, so an older commit's file can no longer be applied
  over a newer one. The first open by this engine settles the `.txn`
  files an older engine left and writes the version into `heap.dat`;
  nothing else is rewritten, and `migrate-graph` is not needed. **An
  older engine refuses the store from then on, and there is no way back
  but a snapshot and `replay`.** A memory graph is as before, until
  #10079.
- **BREAKING: a master, a slave, a hub and a device on disk are at
  storage version 4 too** (#10078), at their first open by this engine,
  for the same reason and with the same one way. Their `.txn` files and
  `replication-*.log` files are no longer written; those an older engine
  left are applied, and sent to a slave or a device that is behind them,
  before the commit log's records. A memory peer is as before.
- **A slave is sent a commit once it is flushed** (#10078), not as soon
  as it is applied: about 0.1 ms later on a server disk, up to
  `*log-flush-interval*` (5 ms) later from a `:relaxed` master. A hub
  flushes once for each pull it answers and each push it acknowledges,
  and a device once before it pushes, at every level.
- **A hub flushes once for a push, not once for each op** (#10098).
  The commits that take a device's ops in wait for no flush of their
  own: the hub flushes its log before it acknowledges the push, as it
  did, and that is what the device goes by. Their after-commit hooks
  therefore run before the ops are on the disk. A hub opened `:strict`
  is as it was. A push of 45 to 50 ops is 34 to 47% faster on the
  production machine, and four to five times faster on an NVMe whose
  flush takes a millisecond (`docs/perf-baselines.md`).
- **A peer's transaction that only read makes no op** (#10078). It put
  an empty op in the peer's feed before, and moved its clock.
- **A commit waits for a flush of the disk** (#10077): about 0.1 ms on
  a server disk with a protected write cache, 1 to 3 ms on an ordinary
  SSD, for a lone writer; several writers share one. A bulk load of
  many small transactions is slower unless it asks for `:durability
  :relaxed`. A transaction that only read writes nothing and waits for
  nothing, where it wrote, renamed and deleted a file before. On
  Windows a lone writer keeps its speed within a tenth, and sixteen make
  more than twice as many commits a second (#10091).
  `docs/perf-baselines.md`.
- **Old versions that cannot be removed no longer fail a commit**
  (#10043, #10077): they are removed after the commit's id is written,
  a failure is logged, and the next change of the node removes them.

- **Commits slow down far less as writers are added, on SBCL**
  (#10056). A thread that found the transaction manager's lock taken
  went to sleep on it; woken, it ran cold, and was then the thread
  holding the lock, so that every commit behind it waited longer.
  Sixteen writers that did not conflict made a third of one writer's
  commits on an idle 32-core machine. A thread now tries for the lock
  before it sleeps: at most `*lock-triers*` threads (2) at a
  time, each up to `*lock-tries*` times (20,000), and none
  when only one processor is online. With either at 0 nobody tries.
  Nothing done under the lock has changed. CCL, ECL and
  LispWorks keep the plain lock. With two trying, 4 writers made 1.2 to
  1.5 times the commits of the lock as it was on three machines, and
  16 writers 1.2 to 1.3 times on two of them and the same commits on
  the third (32 cores, where the gain is in the next setting). On a machine with a core for every writer, set
  `*lock-triers*` to the number of writers: 16 writers then made 1.5
  to 3.3 times the commits, by the measure, where on a machine without
  the cores that setting makes single waits of over 40 ms (#10063 is to make the
  lock find this out). **A thread asleep on the lock is not passed for
  ever** (#10063): trying alone made the longest wait five to ten times
  the plain lock's, because a running thread takes the lock just before
  a woken sleeper does. A sleeper that has been passed more than its
  patience (`*lock-patience*`, 2, times the waiting threads, at least 8
  turns) is handed the lock, and nobody else runs under it first. A
  thread that may not try sleeps in the lock's own queue, oldest woken
  first, not in SBCL's mutex: with 16 writers that alone made the 99th
  centile of the wait 6.4 ms where it was 8.0, 4.2 where it was 7.7
  and 8.4 where it was 13.9, on the three machines. The
  rules were checked with TLA+ before the code (`docs/tla/TriedLock.tla`).
  The lock is kept for a sleeper for 10 ms at most
  (`graph-db::*lock-keep*`): one that does not come for it, a thread
  stopped in the debugger or in a slow interrupt handler, would
  otherwise hold every transaction, where before a thread stopped
  while it waited held nobody up.
  The three variables are exported, and `graph-stats`
  reports `:manager-lock-tries`, `:manager-lock-sleeps`,
  `:manager-lock-handed` and `:manager-lock-lapsed`: how the
  lock was got when it was not free. The manual's "Tuning the manager
  lock" says how to choose; `bench-commit-writers` measures a machine,
  and `docs/perf-baselines.md` has the tables.
- **A commit calls your functions before it takes effect** (#10043): a
  view's map and reduce functions, `node-geometry` methods,
  `:canonicalize` and `:current-p` functions. An error in one refuses the
  whole commit and reaches the caller of `with-transaction`; it left part
  of the commit in the store. A time limit ends one that never returns.
  They see the transaction's own nodes and edges, as before.
  **They may only read**: one that writes gets
  `write-during-commit-error`; a transaction that only reads is neither
  logged nor passed to the hooks. A key without an order, one that cannot
  be stored and one too long for a B+ tree index (about 4,000 octets, as
  before) are refused with `index-entry-error` before anything changes.
  Not yet covered: the log files an open applies, a slave's apply, a
  restore and a device's pull (#10046).

- **A reduce function gets a key's rows in no particular order** (#10043),
  and a total is stored, never added to in place.

- **Commits wait while an index is declared or built again** (#10061):
  `def-index`, `def-unique`, `def-count-index` on an open store, and the
  `regenerate-` functions for unique, ordered and spatial indexes, as those
  for views and vectors did. Over a large store, run them when writers can
  wait.

- **A transaction's cost follows what it writes, not its square** (#658).
  A read inside a transaction rebuilt a table of everything the
  transaction had written, after every write, and then walked it. The
  table is now kept as the writes arrive and filed by type, end and key,
  so a lookup costs its answer. For claims, the checks at commit read a
  subject's claims once for the whole transaction, compare neighbours by
  start instead of every pair, and find a claim by its key in the
  identity index. A rule's run and its forward steps read a subject's
  claims once, not once a conclusion. A rule's first run to 1,000
  conclusions takes a third of the time it did, and 400 dated ones about
  one subject a ninth; one new fact costs the same
  (`docs/perf-baselines.md`). `map-index`, `index-range` and
  `map-index-prefixes` inside a transaction still cost its writes on top.

- **Letting go of a write lock no longer makes a system call when no
  reader waits** (#664; SBCL, LispWorks and ECL). A commit of 100
  vertices with a view, an index and a unique slot made about 700 such
  calls. How much a commit gains depends on what a system call costs on
  the machine: `docs/concurrency-scaling-investigation.md`, section
  5.1.2.

- **The allocator's lock is a mutex** (#664). It was a read-write lock
  that nothing took for reading. Threads that allocate in one heap at
  once are many times faster; they no longer get their turns in the
  order they asked. Commits are serialized, and gain little from it.

- **A derivation is an edge** (#636): `derivation` is a family with
  links and `derived-from` its link, so a rule's derivation of a
  premise in its own store is the edge from the derived claim to the
  premise; `premises-of` and `dependents-of` read edges (23 to 34 times
  faster, #632's bench). A premise in another store stays a key
  record, its object in `:claim-elsewhere`. **A premise a derivation
  cites cannot be deleted**, only retracted, or deleted with the
  derivations that cite it in one transaction; `delete-claims-by-producer`
  on such a claim is refused (`endpoint-has-link-claims`).
  **Upgrading:** a store with a rules schema, or with vertex claims
  of a relation now declared a link, refuses a plain `open-graph`;
  open it once with `:if-migration-pending :migrate
  :migration-backup DIR` before serving and before enabling forward
  rules, then run `migrate-store` for the sweeps.

- **`source-node`, the same-store lookup, exported** (#647):
  `(graph-db.spacetime:source-node graph namespace key)` answers the one
  live record of a registered source of NAMESPACE with identity key KEY
  in GRAPH, inside or outside a transaction (seeing that transaction's
  own creates in GRAPH), NIL for none and `(values nil :ambiguous)` for
  several; never crosses stores and never signals. The lookup
  write-time linking uses, for a library that links its own records
  to a thing (manual, "Edges under claims").

- **A claim's edge to its producer's record** (#646).
  `def-producer-namespace` declares that producers spelled
  `PREFIX/NAME` name the records of a namespace; a claim whose producer
  is one gets a `producer-of` edge to that record in its own store,
  written at write time for vertex and link claims as `subject-of` is,
  and linked later by `link-claim-endpoints` when the record came
  after. Claim constructors take `:producer-node`, a record the caller
  holds, verified; `def-claim-classes` takes `:producer-links nil` to
  opt a family out. `claim-endpoint` takes `:producer` and
  `node-claims` `:role :producer`; `:either` is unchanged. The rules
  schema declares `rule` and `production`, a run passes its record,
  and the `derivation` family opts out. A producer whose record does
  not exist is not a missing edge to the sweep, so a backfill loop
  that stops when a call links nothing does not stall on it. A
  device's replication walk with no edge types does not follow
  `producer-of` (`*scope-walk-excluded-edge-types*`). **Upgrading:**
  run `link-claim-endpoints` once on a store that holds rules, so the
  claims it already holds gain the edge (manual, "A claim's producer
  record"; `docs/rules.md`).

- **A bench of a derived claim's edge to its rule** (#646):
  `bench-rule-edge` writes derived claims with the edge opted out,
  given and found, in two kinds and two rule counts, reads a claim's
  rule and a rule's claims each way, and runs a rule linked and not
  (`docs/perf-baselines.md`, "#646").

- **An edge may end at an edge** (#632). An edge's two ends are nodes
  of either kind, so a relationship between two records, one of them
  itself a relationship, is an edge and not a slot holding a key. The
  model is binary and recursive: a vertex has rank 0, an edge one more
  than the greater rank of its ends, and every node has a finite rank.
  `make-edge` and the generated constructors take an edge for `:from`
  and `:to`; `outgoing-edges`, `incoming-edges`, `map-edges`'
  `:vertex`, `:from-vertex` and `:to-vertex`, and `edge-exists-p` take
  one; `lookup-edge-end` returns the node an end names; `node-rank`
  returns a node's rank and signals `edge-rank-cycle`. Liveness is
  recursive: an edge about an edge whose own end is gone is hidden,
  and `compact-edges` collects the chain (in one pass, unless tags
  are trusted and the chain ends at a tag no store has). A general walk
  stays on vertices and rank-1 edges: `traverse`, `k-hop/4`,
  `adjacent-vertices` and the DOT export skip an edge whose far end is
  an edge. The Prolog adjacency functors take an edge as a bound end
  and bind the far end to the node it is. A store written before this
  reads as it did (manual, "An edge may end at an edge").

- **A link claim may have a claim as an end** (#632). Namespace
  `:claim` names claims by identity key, and a declared link relation
  whose object is a claim is stored as an edge to it, resolved in the
  claim's store or checked against a node the caller gives.
  `claim-by-identity-key` and `claims-by-identity-key` are exported.
  A claim that a link claim ends at cannot be deleted, so it cannot be
  regenerated by delete and insert; retracting it is allowed. The
  rules layer's records are written as before (manual, "A claim as an
  end").

- **A bench of a claim about a claim three ways** (#632):
  `bench-edge-ends` writes the same citations as the rules layer's key
  records, as link claims and as slotless edges, in two shapes of
  data, and times the writes, the bytes and the provenance reads,
  through the liveness test and past it (`docs/perf-baselines.md`,
  "#632").

- **A claim between two nodes, stored as the edge between them**
  (#630). `def-claim-classes` takes `:links t`: the family's parent
  becomes a mix-in, neither vertex nor edge, and the family gains
  `<parent>-object`, a mix-in holding the object slots, and
  `<parent>-link`, an edge class. `def-claim-link` (at run time,
  `create-claim-link`) declares a relation as an edge class under the
  link class, named by the relation, and a claim of it is one edge
  from its subject's node to its object's, carrying every claim slot
  and the relation's own. The indexes, the counts and the binary
  identity sit on the mix-ins, so each covers a claim whichever way it
  is stored, and a vertex claim and an edge claim of one identity
  cannot both exist. `make-claim` writes by the relation's
  declaration. Every reader takes a link claim: `claims-touching` and
  the other claim queries, the vocabulary, `node-claims`,
  `claim-endpoint`, `related/3` and `claimed/4`, the membership and
  temporal validators and their audits, `claim/7` and its variants,
  rule runs, derivations, firings and forward evaluation. Without
  `:links` a family expands as it did. New in `graph-db.spacetime`:
  `def-claim-link`, `create-claim-link`, `make-claim`,
  `claim-link-class`, `claim-link-classes`, `claim-link-relation`,
  `claim-family-object`, `claim-family-link`,
  `claim-family-vertex-types`, `claim-family-in-store-p`, `map-claims`,
  `claim-holds-p`, `*claim-walk-instant*`, and the conditions
  `claim-link-conflict`, `claim-representation-violation`,
  `unresolved-link-endpoint` and `endpoint-has-link-claims`. Design:
  `docs/superpowers/specs/2026-12-14-claims-as-edges-design.md`.
  - **A walk along a link edge sees what holds now.** `active-edge-p`
    has a method for a family's link class that also asks
    `claim-holds-p`: the claim is not retracted, its standing is a
    presence, and its validity covers the instant
    (`*claim-walk-instant*`, the present by default). `map-edges`,
    `outgoing-edges`, `incoming-edges`, `edge-exists-p`, the goals
    `def-edge` generates and `related/3` therefore agree. History and
    absences are read through the claim readers.
  - **A link when the object is a thing, a vertex claim when it is
    a value.** A claim of a link relation is an edge when its object
    namespace has a registered source, so one relation name may be a
    link on one subject and a value on another. Kept at commit: a
    binary vertex claim of a link relation between two things is
    refused, as is a link edge whose relation is not its class's,
    and the first edge of a link class to a thing of a namespace in a
    store that already holds that relation to things of that
    namespace as vertex claims.
  - **A link class may be in any package.** It is found by the
    relation its name spells; a second class of the family that
    spells a declared relation is refused. The declarer materializes
    its package before a store that holds its edges is opened.
  - **A link's end must be a node.** The write finds the one source
    node for each end in the claim's store, or takes the nodes its
    caller passes; none or several refuses with
    `unresolved-link-endpoint`. A rule whose head is a link relation
    writes an edge, and a head whose end has no node is a refusal
    tagged `:link-endpoint`.
  - **A node that is an end of a link claim cannot be deleted,**
    current claim or not, unless the transaction deletes those claims
    too: the engine hides an edge whose end is gone and later
    collects it.
  - `bench-claim-edges` (`tests/perf/claim-edges-bench.lisp`) measures
    a relationship stored three ways; the figures are in
    `docs/perf-baselines.md`.

- **`map-nodes-inheriting`** (#631, internal): every live node whose
  class is an owner or inherits it, for an owner that is a vertex type,
  an edge type, or a mix-in over both.

- **`number</2`, `number<=/2`, `number>/2`, `number>=/2` and
  `number=/2`** (#609): two numbers ordered by value, each a number or
  a string that spells one (an optional `-`, digits, an optional
  fraction). `</2` on two strings is lexical, so a store that keeps
  its numbers as strings had `"1000"` below `"400"`. The comparison is
  exact, with no float and no reader; a side that is unbound or spells
  no number fails the goal and signals nothing. In the core beside
  `</2`, classed as tests for a forward rule, open to guarded text.

- **Unique constraint tests** (#604).
  `tests/unique-constraint-paths-tests.lisp` covers each form of a
  `:unique` spec, releases and same-key replacement on both backends,
  a `def-unique` build cut short or overtaken by a commit, an open with
  no sidecar over stored duplicates, and what each build logs. The five
  defects it found are under Fixed.

- **Transaction tests** (#604). `tests/transactions-paths-tests.lisp`
  covers the paths of `transactions.lisp` no suite took: each
  condition's report and each printed form; `commit` and `rollback`
  outside a transaction, `commit` inside one, and a second `rollback`;
  `vertex-history` given a limit below one, a string id, or an id the
  graph lacks; a log record of an unknown node type, a size field cut
  short and a `.txn` file missing its writes; `detach-store` on a store
  with no system clock; a version whose data block cannot be freed;
  the geometry defaults and the owner of a geometry method on a class
  and its subclass; the peer helpers on a plain graph and a counter
  file cut short; and which transaction a read goes through. Twins in
  the suites that hold their fixtures: a filtered slave given a create,
  a delete and an edge; a refused commit whose `.txn` file is already
  gone; a reattach given a buffer-pool size; and a read snapshot during
  a shadow load.

- **Node record tests** (#604). `tests/primitive-node-paths-tests.lisp`
  covers the paths of `primitive-node.lisp` no suite took: each flag bit
  of a node head, written and read back by today's head reader and by
  `migrate-graph`'s readers of the two older layouts; `node-equal` and a
  node table across two lookups of one node with the cache off, and
  `unique/1` the same way; a lookup that finds nothing passed to
  `ensure-node-bytes`; `node-slot-boundp` given a symbol; and
  `slot-makunbound` on an ephemeral slot, and on a stored slot while a
  node is re-initialized, as ECL's `change-class` does.

- **Skip-list tests** (#604). `tests/skip-list-paths-tests.lisp`
  covers the paths of `skip-list.lisp` no suite took: a list's printed
  form, an open where there is no list, the node at address zero, a
  level outside a byte, and the torn-read report. It also covers the
  retries only a race between two writers reaches, each made to happen
  by a swapped engine function: an add or a remove whose predecessor
  another writer removes, a remove whose node another writer removes
  or whose predecessor gains a node, and an add or a remove of a key
  whose node another writer is still linking.

- **Prolog functor tests** (#604). `tests/prolog-functors-paths-tests.lisp`
  covers the paths of `prolog-functors.lisp` no suite took. Most were
  runtime functors that only a meta-call or a variable goal reaches,
  since a compiled goal goes through a compiler macro: `once/1`,
  `forall/2`, `not/1`, `if/3`, and `%solve` on each kind of goal. Also
  the failing arm of each test functor; `read/1`, `write/1` and `nl/0`;
  bagof's `^`; setof's standard order of terms across every kind;
  `select/2`'s projections, `:limit 0` and a flat callback; and the
  graph functors from each end: `outgoing-edges` and `incoming-edges`
  at every arity, the view functors, `weight/2`, `is-a/2` with a bound
  vertex, `retract`, the geo and point functors, and an edge type's
  own functors.

- **Memory-mapped file tests** (#604). `tests/mmap-paths-tests.lisp`
  covers the paths no test took: `mmap-file` refusing a missing file
  without `:create-p`, growth refused past the reservation,
  `sync-region` over the whole file, the reservation calls that find
  nothing to do, and a munmap that fails, which warns and never
  signals.

- **Peer scope tests** (#604). `tests/peer-scope-tests.lisp` covers
  the ways of `scope-node-set` no test took: a graph that is not a
  peer graph, a root given as a vertex, a refused vertex reached twice
  (the predicate is asked once), and an edge whose far vertex a
  device's purge took. It also tests `reconcile-manifest`, which only
  a consuming application's tests called.

- **Read-write lock tests** (#604).
  `tests/concurrency/rw-lock-paths-tests.lisp` covers the paths no test
  took: printing a lock, a release by a thread that does not hold the
  write lock, a writer aborted at the front with another queued behind
  it, and an upgrade aborted behind a writer that still waits for a
  reader. `rw-lock-macro-does-not-release-unacquired-lock` called
  `acquire-write-lock`, never the macro it names; it now runs
  `with-write-lock :wait-p nil` against a held lock.

- **Linear-hash tests** (#604). `tests/linear-hash-paths-tests.lisp`
  covers the paths no test took: each pair of key forms
  `uuid-array-equal` compares, a make over a table, a table made past
  1000 MiB, a split and an overflow bucket past the end of their file,
  a miss in a full bucket, an update of a key in an overflow bucket by
  both forms of update, an error inside a split, a removal or a read,
  and `map-lhash :collect-p`.

- **Buffer-pool tests** (#604). `tests/buffer-pool-tests.lisp` covers
  what a suite that starts the pool once never reaches: a second start,
  the monitor's refill and its forced GC, misses and their counters,
  `set-buffer-pool-size`, and a stopped pool, with a graph opened
  `:buffer-pool-p nil` working without it.

- **Snapshot-restore tests** (#604).
  `tests/transaction-restore-tests.lisp` covers the restore paths no
  test took: a `#V` literal under `*read-suppress*`, a malformed one,
  and one whose elements need coercing; an id value that is not an id;
  a record without an `:id`; and a slave made with `:replay-txn-dir`,
  which restores before its transaction manager exists.

- **REST reads a password file with Windows line ends** (#10012), on every
  system: a carriage return at the end of a line was taken for a part of
  the hash, and refused every password. A missing `htpasswd` or `openssl`
  is an error that names the program and the variable to set.

- **A REST login that cannot be checked answers 500** (#10012), on every
  system, and the log says why: no `openssl`, one that fails, or no
  password file. One that fails was taken for a wrong password, and
  the others let the server print the request, with the password in it and
  the user's hash, on its error output.

- **`visualize` without a file** writes `graph.dot` in the user's temporary
  folder on Windows (#10012), which has no `/var/tmp`.

- **The GUI's browser run can have its server and its browser on two
  hosts** (#10012), so it runs from Windows: `ON_HOST` and `ON_HOST_TREE`
  for `tests/gui/run-page-drive.sh`. Three of its checks now wait for the
  answer they look at. A run that is stopped halfway leaves no program
  behind.

### Fixed

- **A checkpoint on macOS takes milliseconds, where it took seconds
  with the store's writers held** (#10128). macOS reports no hole in a
  file while a process has it mapped, so `checkpoint-graph`'s copy of
  a running store read all of each file's reservation: about 6 s for
  an empty store on an M3 laptop, 20 s on the CI runner, against 0.07 s
  on Linux. Where the system has `clonefile(2)`, a checkpoint now
  writes the store's mappings back to the file system (`msync`) and
  clones each file; a volume that refuses (not APFS) is copied as
  before. Measured on that laptop: 0.01 s. A restore there counts on
  no room from the files it replaces, which share their blocks with
  the checkpoint's. The tests' tripwire, which read the store twice
  more at each checkpoint, reads clones too: the macOS CI lane had run
  past its 90 minutes. Linux and Windows are unchanged. In no release.

- **A view dropped from inside a commit goes through again in a store
  that has a checkpoint** (#10120). Since the restore at an open,
  `delete-view`, `reset-vector-segment` and a dump's `replay` end with
  a checkpoint in such a store, and from inside a write, where no
  checkpoint can be taken, each refused with
  `checkpoint-inside-write-error`. Every memory graph has a checkpoint
  from its make, so a view's function could no longer drop a view
  there. The change is now made and counted, with no checkpoint: the
  checkpoint that is there is behind the count until the next one is
  taken, and a restore from it says so (`unlogged-change-error`). In
  no release.

- **A store's marker holds its boot whatever kind of string names it**
  (#10120). A boot identity that was a base string was printed as an
  array, which the marker's reader takes for no identity: a power
  loss then read as a kill. The machine's own identity is not such a
  string, so no store was misread; the model-based test of restores
  found it with a made-up one.

- **A replay raises a peer's Lamport counter, and adopts a class the
  store's schema lacks** (#10120). Neither is in a log record of its
  own, and a schema or a counter restored from a checkpoint is older
  than the log above it. A replayed op now raises the counter to its
  stamp, and an open raises it to the highest stamp among the
  rejections the store kept: a hub raises it for an op it refuses,
  which has no record. A replayed node of a class that the store
  adopted from another store's declaration after the checkpoint is
  adopted again from the type registry, where the open failed on it.

- **A checkpoint deletes its directories with the store's own
  delete** (`checkpoint.lisp`, #10119). It used UIOP's, which the
  rule that a store's deletes go through one function forbids
  (`posix-suite`, #10008).

- **The tests' tripwire knows a store that is reached through a
  link** (`store-gate.lisp`, #10128). It compared a written file's
  true name with the store's directory as given, so under a linked
  temporary folder, as on macOS, it saw no write at all. The engine
  outside the tests is unchanged.

- **A test run that ends without a verdict is no pass**
  (`tests/run-suite.sh`, #10117). A test's handler that called
  `continue` where the engine offered no such restart took SBCL's own,
  which skips the rest of the script: the run printed no summary and
  exited 0. It exits 3 now. CI's own runners have the same shape and no
  such test; #10117 has what is left.

- **A store that 5.3.1 or an earlier release opened lets go of its
  commit log again** (#10114). Those releases made a replication log at
  every open of every store, an empty one for a store that feeds nobody,
  and since #10080 any such file was read as "this store has fed": a
  plain store or a slave then kept every segment of its log for good,
  and its disk filled. An empty replication log is no feed now, and
  goes with the first retirement.

- **A transaction that a plain open recovers for an older master, hub
  or device reaches its slaves and devices** (#10109). A store of an
  engine before the commit log, killed in a commit before its
  replication log had the transaction, and opened first in a role that
  does not feed: the open applied the `.txn` file and logged it
  nowhere, so a slave was later sent the transactions after it and not
  that one. Such an open now completes the replication log as the
  store's own role does. A peer's file is refused first (#10115,
  under Changed).

- **The last id of an older engine's replication logs is read once**
  (#10110). A master that kept such logs read the last of them through
  at each slave's handshake, each pull and each retirement; on Windows a
  log that another program held without sharing reads made each
  retirement log an error.

- **`visualize` renders in a folder of any name on Windows** (#10113).
  Graphviz could not open a path with letters outside the system's code
  page, a user's own temporary folder for instance, and what it said of
  that could not be read either.

- **`graph-db/geos` finds GEOS on Windows under each of its names**
  (#10108): `geos_c.dll`, `libgeos_c.dll` and `libgeos_c-1.dll`. It looked
  for the second only. It no longer searches `/usr/local/lib` and the
  like there, folders of `C:/` that any user can make. One that loads but
  faults, as it does with an older C++ runtime than it was built with,
  counts as none, and the log says why.

- **A memory graph on Windows can be closed while another program holds
  its image file** (#10107), a virus scanner for instance. The close
  failed after a second and left the store open and marked as not closed,
  so that the next plain `open-graph` refused it. It now closes without a
  new image and logs that; the commit log has what the old one lacks.

- **A full server on Windows holds few of the connections it refuses**
  (#10089). It waited up to two seconds for each, with a thread, so that
  its answer arrives, and a hundred silent clients took a hundred threads.
  Now 32 at once are waited for (`graph-db::*linger-limit*`).

- **A GUI that has no page to serve says so in the log when it is made**
  (#10089), on every system. On Windows a static folder whose place the
  system cannot tell, on a volume without a drive letter, answers 404,
  where every file was a 500.

- **A slave that could not go on ended its process** where the debugger
  is off (#10097). A handshake that does not match, a record that
  cannot be applied and a store that has stopped are signalled in the
  slave's receiving thread on purpose; nothing handled them there, and
  an unhandled error in a thread ends such an image. The thread now
  logs the error and ends, and the new `replication-ended-by` returns
  it; `start-replication` drops it. The same for a master's or a hub's
  listener whose port is taken, and for a device's writer.
- **A slave killed between a transaction's counts and its mark counted
  the transaction twice** (#10078). A slave made its counts without
  recording the plan first, as a commit does, so the replay at its next
  open could not tell that they were made. `tests/commit-kill.sh` with
  `CK_ROLE=slave` found it.
- **A slave's open applied what it had received unfiltered** (#10078).
  `open-graph` took no `:replication-filter`, and one set after the open
  came after the replay. It takes one now, and sets it first.
- **A guarded query signalled on a store whose claim family was declared
  before links** (#10094), and so did compiling a rule and the type
  listings over REST and in the GUI: "`class-slots` called on ..., which
  is not yet finalized". The store's schema names the family's parent as
  a type; declared with `:links t` the parent is a mix-in that nothing
  had finalized. A class's slot categories now finalize it first, as its
  precedence list has since #631.

- **A view's totals could be wrong for good.** After a kill the next open
  counted a transaction twice (#10039). A view kept a total when its last
  row had gone, and counted a key twice that a node yields twice (#10040).
  A node that one transaction changed and deleted left its old row behind
  (#10054). In a `:greaterp` view, totals drifted after updates and
  deletes. **A total that is wrong in a store already stays so**: rebuild
  the view once with `regenerate-view`.

- **A view's map function that read another view hung the store**
  (#10055), when the view was of the same class. It still does in a
  rebuild.

- **A memory graph could not be opened again** (#10057) when it was killed
  after a view was defined and before its next image, and a transaction in
  between wrote a node of the view's class.

- **A commit on a slave left rows in the views** (#10058) of a node that it
  moved out of the `replication-filter`'s subset.

- **A function that wrote during a commit lost what it wrote** (#10053), or
  left the node and its indexes disagreeing. The commit is now refused.

- **An insert into a B+ tree index could fail on entries of very different
  lengths** (#10043), and leave an index whose scan never ended. A full
  page was split at half its octets, which could leave one half too large.

- **A scan begun while a commit was being written could return another
  node's data** (#10059), if the next commit came before the scan was done.

- **A node moved and deleted in one transaction stayed in the spatial
  index** (#10060) at its old place, and every search there looked it up.
  `regenerate-spatial-indexes` removes what is left of those.

- **An index declared while others wrote could lack nodes** (#10061): those
  of a commit under way, or, when a commit came between the declaration and
  the build, all the older ones. If a `def-index` ran on a store in use,
  run `regenerate-secondary-indexes` once.

- **A time limit could leave part of a commit in the open store**
  (#10029), as could an interrupt, the end of the thread, or a handler
  that leaves from a warning. The part was visible, and the next open
  applied the whole transaction over anything newer. From the moment the
  log file has its name, all of them now wait until the commit is written
  and marked. A warning of the commit is logged at once and signalled
  after the hooks. The same holds for a slave's apply, a device's pull
  and the log files an open applies. **A limit can now go off although the
  transaction took effect**: ask `transaction-committed-p`. Its
  after-commit hooks are then skipped, which the log says; with forward
  rules, `run-rules` derives what they would have. Not covered: an error
  in the writing itself, such as a full disk (#10044, #10045), and ECL,
  whose own form lets interrupts in (#10047).

- **`transaction-id.dat` is opened before a commit takes effect**
  (#10029), not after. A commit that cannot open it is refused with
  nothing changed; it signalled an error for a commit that had been made.

- **No commit goes ahead of an older log file that is neither marked nor
  deleted** (#10029). The failure was logged, and a kill later replayed
  the old file over newer values. The next commit that writes now settles
  the file first, or is refused with `older-transaction-unsettled-error`
  and changes nothing. A slave's apply, a device's pull and a close do
  the same.

- **`tests/count-journal-kill.sh` could stop with "the writer did not
  start"** on a busy machine: it read the log of the round before.

- **A close that could not save everything says so** (#10021).
  `close-graph` ignored a failed flush, as on a full or failing disk,
  and marked the store as closed cleanly. The close is still completed,
  but then signals `close-lost-writes-error`, which names the files, and
  `.dirty` stays: the next open refuses the store, unless given
  `:if-not-closed :recover`. **That does not bring the lost writes
  back**; restore a backup if they matter. A peer's sidecars that could
  not be written count too; they were skipped silently. `detach-store`,
  `migrate-graph` and `compact-device` stop at such a close and replace
  nothing. A marker that cannot be deleted is `dirty-marker-left-error`;
  it was reported as already gone. **Closing a graph a second time does
  nothing now:** on a peer it wrote the old sidecars over the store's.
  Vector segments are not flushed at close and are not covered.

- **A process killed between two commits could bring an older value
  back** (#10027). A commit deletes its log file after it lets the
  manager lock go. A thread that had not come to it yet left an old file
  behind, and the next open replayed that over what was newer. A
  commit now marks its file as applied, in the header's flags byte,
  before it lets the lock go, and no open replays a marked file. An
  older release ignores the mark: let this one open a killed store
  first. A commit whose apply is interrupted is #10029, above.

- **A log file that cannot be deleted no longer fails its commit**
  (#10008), as when another program holds it on Windows. The commit
  succeeds and logs a warning; a later commit, the close or the next open
  deletes the file. A commit refused because it could not be logged
  marks its file too, so that no open applies it. A memory graph's
  checkpoint deletes its journal from the oldest file on, and stops at
  one that stays.

- **A transaction is replayed only when its file can be marked** (#10027).
  An open, and a slave, open the file for writing first. One that cannot
  is refused with nothing applied, where the store would have taken the
  transaction and then failed, to take it again at the next open.

- **A commit made while a memory graph is checkpointed is kept**
  (#10034). `checkpoint-memory-graph` wrote the image and then deleted
  every journal file, with that of a commit made in between, which was in
  neither. Commits now wait until it is done.

- **A slave killed before it drops a second copy of a transaction no
  longer replays it over newer ones** (#10035). The copy is marked as
  applied before it gets its name.

- **Compacting or migrating a peer store no longer writes 2 GB of zeros**
  (#10066). The index of applied operations was copied without its holes,
  on every platform; a nearly empty device took 17 seconds to compact.
- **A close that left only its `.dirty` marker strands nothing** (#10009).
  `shadow-store`, `swap-in-shadow`, `restore-system`, `migrate-graph`,
  `open-graph`'s `:migrate` and `compact-device` stopped when another
  program held the marker for a moment. They try for ten seconds more
  (`graph-db::*folder-wait*`) before they signal
  `dirty-marker-left-error`; `detach-store` then returns its handle with
  the new `dirty-marker-left-warning`, as the store is closed and saved.
- **A store's folder may have any name Windows allows** (#10009). In one
  with a `^` in its name no store could be made on Windows, as every
  rename dropped the `^`. A shadow, a swap and a restore of a store whose
  folder has a `^` or a `[` made a second folder with an escape in its
  name. (`[`, `*` and `?` on Linux and macOS: #10020.)
- **A peer's stamps are logged in any folder on Windows** (#10091). In
  one with a `^` in its name `field-stamps.log` and `node-origins.log`
  could not be written, which was only logged: a kill then lost the
  stamps since the last close.
- **A pathname opens the file it names on Linux and macOS** (#10091). One
  with a `[`, `*` or `?` was opened with an escape before that character,
  so another file was made, or none was found. A store in such a folder
  is still refused there: #10020.
- **A class may have any name on Windows** (#10009). A class or slot with
  a `<`, `:` or another character that Windows refuses in a file's name
  could not have a vector index: its first commit failed. The segment
  file's name has such a character as `%` and two hex digits there; a
  store from Linux or macOS makes the file again at its first open.
- **A swap that cannot finish puts the old store back** (#10009). When
  `swap-in-shadow` could not rename the shadow into place, the store was
  left closed under its `-retired-` name, and the reopen that followed
  made an empty directory that `repair-interrupted-swap` took for the
  store. The old store now gets its name back and serves again, and the
  error is the rename's own. If that fails too, `shadow-recovery-failed`
  names the directory (`shadow-recovery-failed-retired`) and the repair.
  `restore-system` did put the old store back, but hid a failure to, with
  the same empty directory: it signals the same error now.
- **Discarding a shadow, or pruning a retired generation, stops at links**
  (#10009). `discard-shadow` and `prune-retired-generations` removed a
  link or junction in the directory together with what it led to on
  Windows; and a shadow's path that is itself a link lost its target's
  files. Only the link goes now, on every platform. A directory that
  cannot be read is an error, and not journaled as deleted.
- **The system journal is mended on Windows too** (#10008). Its torn last
  record was cut off while the journal was still open for reading, which
  Windows refuses. It is cut off after the read now, on every platform.

- **A store's second migration record on CCL** (#10014): its
  `rename-file` refuses a target that exists. The record, a slave's
  received transaction and a kept `.committed` file are now renamed by
  `rename(2)`, as the engine's other files are.

- **A delete waits for a program that holds the file, on Windows**
  (#10008), up to a second, as a rename does. The engine deletes a
  store's files through `%delete-file`, which is `cl:delete-file` on
  Linux and macOS. Copies, restore and backup follow with #10009.

- **A killed peer forgot who had last edited what** (#10041). The stamp
  of each field, which says which of two edits is the later, was written
  only when a hub or a device was closed. After a kill the fields edited
  since had an old stamp or none, and an older edit that arrived next
  replaced the newer value, with no conflict recorded. The author a node
  is counted under, for a value unique by origin, was lost the same way.
  Each change is now logged as it is made, in `field-stamps.log` and
  `node-origins.log`, and a commit's stamps are in its `.txn` file too. A
  clean close folds the logs away. An older release does not read them:
  close a peer cleanly before going back to one. A stamp lost in a kill
  before this fix cannot be found again.
- **A hub with no origin id never saved any node's origin** (#10041), at a
  clean close either: its own nodes' could not be written, and the error
  was dropped. After a reopen a value unique by origin was checked
  against the wrong author.
- **A device killed in a pull counted the pulled node as its own**
  (#10041), and then refused a value unique by origin that it had not
  used.
- **A thread's first write of a type could fail while another saved the
  schema, and a claim written then lost its edges** (#10049). `save-schema`
  cleared the live schema's locks for as long as it wrote `schema.dat`;
  #10036 made that as long as a flush to disk. A write that needed the lock
  meanwhile signalled a type error, which a claim's linking catches: the
  claim was stored without its producer or endpoint edge. The save now
  writes a copy and leaves the live schema alone. A claim stored that way
  gets its edges from `link-claim-endpoints`.
- **A thing made and deleted in one transaction is not linked to**
  (#658). A claim written later in that transaction, naming the thing,
  got an edge to the deleted node.

- **A claim moved to another subject is held to what it finds there**
  (#658). `def-disjoint-membership` did not count a claim whose subject
  an update had changed, and two dated claims moved to one subject in one
  transaction were not compared with each other.

- **A program started from a saved image made the same node ids at every
  start, and wrote its new nodes over the stored ones** (#10028).
  `save-lisp-and-die` keeps the random states that ids were drawn from. The
  ids of authored operations repeated too, and a hub takes an operation
  whose id it has seen as one it already applied. Every id now comes from
  the system's random source. As a second guard, a generated id that is
  stored already signals `duplicate-key-error` in place of overwriting; an
  id given with `:id` is taken as before. Rebuild an image saved with an
  earlier version, and look in its stores for missing nodes.
- **A vector in an indexed or unique slot broke the index at the second
  one** (#657). Vectors had no place in the key order. For `:index` the
  commit signalled after it was durable and left the entry out, and a store
  closed after that could refuse to open; a memory graph took duplicates in
  a `:unique` slot. Vectors now compare item by item, in ordered, unique and
  count indexes and in views, and sort after lists and before timestamps.
  A store that met this opens again; run `rebuild-secondary-indexes` on it
  once, and look for duplicates in a memory graph's unique slots.
- **After a kill between two commits, a spatial query could miss a large
  geometry, and went on missing it** (#10030). Such a kill leaves no log
  file, so the open trusted the last clean close's record of how coarsely
  geometries are stored. A clean close now marks that record as settled and
  an open takes the mark off, so the next open after a kill derives the
  spatial indexes again, also when `.dirty` was deleted by hand. **The first
  open of each store that may hold a geometry does so once**, for an earlier
  release left no mark and its record may be wrong; it reads every node.
- **A memory graph killed while it wrote its image lost the whole store**
  (#10036). The image was written over the old one, whose log files were
  gone. It is now written beside it, flushed to disk and renamed into place.
  `schema.dat` and `views.dat` were written in place too, and are replaced
  whole now.
- **A memory graph killed while a checkpoint cleared its log could come back
  with an older value** (#10037). The log files are deleted oldest first,
  and no further than the first that cannot be deleted.

- **A bit vector can no longer be stored: `serialize` signals** (#10017).
  It was stored without its length, so `#*0010` came back as `#*10`. One
  already in a store, or sent by a peer, is still read. A snapshot that
  holds one no longer replays.
- **A string holding half a surrogate pair could be stored, and its node
  never read again** (#10015). `serialize` signals now, so the transaction
  that would store it fails. What is written for every other string is the
  same.
- **An empty value with octets after it was read as those octets** (#10016):
  an index key or view key that was `:||`, `#()`, an empty octet vector or
  the character of code 0.
- **A rule's conclusion was lost when its key is an integer in the body**
  (#10024). Re-deriving one conclusion compared the stored text `"7"` with
  the body's `7`: a forward step retracted a conclusion that still had a
  premise, until the next full run, and a merging rule derived nothing. A
  namespace variable used as a key too refused the step, and now stands
  for its wire name.
- **A `def-rule` whose head has no relation broke every other rule's
  compile.** It is now refused at its own run, and only there.
- **A `migrate-graph` that failed part way left a partial store that opened
  as a sound one**, and refused the retry (#10001). It now deletes what it
  made at the new location, and only that; the source is untouched as before.
- **`migrate-graph` created a mistyped source path** as an empty directory
  before it signalled (#10002).

- **A node with a very long list in a slot could be stored but not
  written to a snapshot** (#10000). A list of 100,000 items exhausted the
  stack, and `snapshot` or `migrate-graph` of that store failed.

- **A `heap.dat` or `indexes.dat` cut short opened, and what was lost read
  as zeros** (#662). A copy that ran out of disk is one way to get such a
  file. The next allocation then grew it over the cut. `open-graph` now
  refuses a file whose allocation pointer lies outside it, and names the
  file: restore it from a backup.

- **Freed space could be lost until the next open** (#659, SBCL). A `free`
  that met another thread at the same free list marked its block free and
  left it off the list. `delete-view` beside commits is one way there.

- **Two threads that freed one block could both succeed** (#660), and the
  block was then handed out twice. One is refused now. No caller in the
  engine is known to do this.

- **A store whose heap was exactly full, in a file that ends on a page
  boundary, could not be opened again** (#661). It takes a `heap-size` or
  `index-size` that is not a multiple of the page size, so not the
  defaults.

- **A process killed inside an allocation could hide every later block
  from the heap walk** (#663), so freed space past it was not reused after
  a reopen. No data was lost. A store that already has such a hole keeps
  it, and logs a warning at open.

- **`unique-lookup` and `find-by-unique` did not find a stored
  timestamp, uuid, or number of another type** (#652), such as `5` by
  `5.0d0`, though a commit of the same value was refused. They compare by
  value now, as the commit does.

- **`:unique equalp` did not ignore case on disk, nor between two nodes
  of one transaction on any store** (#653). It compared by `equalp` only
  through a memory graph's hash table. It is now a canonicalizer, so
  strings and characters lose their case, in lists and vectors too, on
  both backends, within a transaction and in `unique-lookup`.
  **Upgrading:** the first open of a store with a `:unique equalp` slot
  builds that index again from its nodes. Two stored values that differ
  only in case are logged and the first keeps the value.

- **`unique-lookup` through a mix-in signalled that nothing declared the
  constraint** (#654), when the mix-in was a bare `defclass` that nothing
  had finalized. It finalizes the class first, as `index-lookup` has
  since #631.

- **`regenerate-unique-indexes` left a `def-unique` unenforced when its
  type had no nodes** (#651). It rebuilt an index only on meeting a node,
  and a commit against a constraint that is not built goes unchecked, so
  duplicates were accepted until the next open. It now builds every
  declared constraint, as an open does.

- **`unique-lookup` beside a type's first commit could lose its claim, so
  a duplicate was accepted** (#650). A read of a `:unique` slot whose
  index did not exist yet made one, with no lock held, and could publish
  it over the one a commit had just claimed in; `validate-writes` could
  too. Neither makes an index now: only an open, or a commit's apply
  under the lock, does. The first commit also saves the new index's root
  at once again (#520), which it skipped when a read had made the index.

- **`lookup-vertex` could answer an edge, and `lookup-edge` a
  vertex** (#632, #271). The node cache is keyed by id alone, so with
  the cache on, the id of the other kind returned that cached node.
  A reader that looked an edge's end up as a vertex and skipped a NIL
  then took an edge for a vertex. Each lookup now answers only its own
  kind, with the cache on or off.

- **An index declared on a mix-in after its nodes existed was built
  empty** (#631). `def-index`, `def-unique` and `def-count-index` (and
  `ensure-index`, `ensure-unique`) on a `node-class` that is neither a
  vertex nor an edge scanned by the owner's type, and a mix-in is no
  type; the empty index's root was then saved, so an open read it back.
  The build now scans every registered vertex and edge type that
  inherits the owner. With it: a build or a rebuild reads edges past
  the liveness test, so a built index agrees with one maintained at
  commit for an edge whose end vertex is gone;
  `check-value-constraints` surveys edges after vertices; an index
  read through a mix-in that nothing had finalized no longer faults on
  an unbound precedence list; and the query guard's name list includes
  the slots a type inherits from a mix-in and the mix-in's own name.

- **`snapshot` with `:include-deleted-p` wrote no deleted node** (#643).
  It walked the deleted nodes and counted each, but each node's
  `backup` dropped them, so the file held only the live nodes while the
  count it returned and its completion trailer included the deleted
  ones, and a replay restored none. They are written now, and a replay
  creates them as deleted. Without the flag nothing changes.

- **`graph-stats` reported no writes** (#641). Its write rate,
  `:avg-writes-per-second`, and with `:detail-p` its `:writes-detail`,
  read zero on every store: their counter's one caller was `save-node`,
  which nothing had called since the transactional write path replaced
  it. `apply-tx-writes` now counts each write, so a commit and a
  device's pull both count.

- **`graph-stats` signalled a type error on a memory graph** (#642).
  It read the vertex and edge counts with the linear hash's reader. A
  generic function, `table-node-count`, now counts each backend's
  table.

- **Each removal from an on-disk skip list leaked its node's block**
  (#637). A remove unlinks a node but defers its free, since a reader
  may still be walking through it (#294), and the free was left to the
  list's close. Nothing closed one: `close-graph` never called
  `close-skip-list`. So every entry removed from a view, or from a
  unique, secondary, count or spatial index on the skip-list backend,
  kept its block in `indexes.dat` for good. `close-graph` now closes
  each of those maps once every reader is done, and the blocks go back
  to the allocator for the next writes. A failure warns rather than
  stopping the close, as the free of a rebuild's retired count maps
  does. The blocks earlier sessions leaked stay leaked.

- **A skip list's tail could hold junk forward pointers on disk**
  (#638). `make-tail` never wrote them, and the allocator hands a freed
  block back uncleared, so a list made where another was freed (a count
  index rebuild, a recreated view) had a tail whose pointers were the
  old block's bytes. `node-forward` takes a zero pointer as the end of
  the list, and on such a tail read a junk address. No walk steps past
  the tail, so no query answered wrong. `make-tail` now writes zero
  into each of them.

- **`invoke-view/4` and `/5` read the whole view even with the key
  bound, and signalled on a map-reduce view** (#625). The arm meant
  for a bound key could never run, so every call scanned the view and
  unified each key. A key with no unbound variable in it now goes
  through the view's index and is matched as the view matches keys: a
  string no longer finds a keyword key, as it did through `unify`. No
  code of ours depended on that; the audit is on #625. On a map-reduce
  view, both functors signalled a Lisp `TYPE-ERROR`, walking the grand
  aggregate as if it were rows; they now read the map entries.

- **An edge type's functors signalled no-applicable-method on an end
  bound to a non-vertex** (#629). `(g-knows 42 ?b)` handed 42 to
  `map-edges` as a vertex. `<TYPE>/2` and `<TYPE>/3` now refuse such an
  end with `query-precondition-error`, as #309 made `outgoing-edges`
  and `incoming-edges` do: the caller's error, which the GUI answers
  with a 400, not a Lisp error ECL reports as a bare `SIMPLE-ERROR`.

- **`?-` signalled `UNBOUND-VARIABLE` after every query** (#627). Its
  cleanup evaluated the query's gensym as a variable, so the answers
  printed and then the debugger opened, since 2016 (1b31da5). The
  gensym is now quoted.

- **`unique/1` given a literal signalled a Lisp `TYPE-ERROR`** (#624).
  It read its argument's variable name before dereferencing it, and
  `(= ?x 3) (unique ?x)` hands it the literal 3, since `=` binds `?x`
  at compile time. A literal now passes, as any non-node value does.

- **A meta-call of a non-callable term failed silently** (#623).
  `(call ?g)` with `?g` bound to a number, a string or a vector gave
  no answers, where a compound goal with a non-symbol head signalled
  `type_error(callable)`. Both now signal it, as ISO's `call/1` does,
  and `catch/3` can recover from either. NIL is still a goal that
  fails.

- **`outgoing-edges/4` with neither end bound signalled
  no-applicable-method** (#622). Its arm for an edge type and no
  bound end passed the unbound `from` to `map-edges` as a vertex. It
  now reads every edge of the type and binds both ends.

- **`(if Test Then)` took every solution of Test when run by its
  runtime functor** (#621). The compiled form commits to Test's first
  solution, as ISO's soft cut does; `if/2` ran Then once for each.
  A meta-call of an `if` term reached it, and so did a compiled
  `(if Test Then)` with a variable Test or Then, which the compiler
  macro declines. `if/2` now commits as `if/3` and `once/1` do.

- **A write that faulted on a mapped file was retried forever** (#619).
  `set-byte`, `set-word` and `set-bytes` retried a memory fault with
  no bound, so a fault that recurs, such as a write past the end of
  the mapping, spun at full CPU and never returned: one probe faulted
  1.6 million times at one address in 300 s. A faulting write is now
  tried again `*mmap-fault-retries*` times (3), and then its fault
  signals in the caller. The retry was the backstop for the remap
  race; since the base address stopped moving, a fault does not clear
  by itself.

- **A REST handler that signalled never answered** (#618). `start-rest`
  served in clack's debug mode, its default, so Hunchentoot handed a
  handler's error to the debugger in the worker thread. In an
  interactive image the worker waited there and the request got no
  answer; under `--non-interactive` the image ended. Any
  `def-rest-procedure` body that signals took this path. `start-rest`
  now serves with `:debug nil`: the request answers 500, and the error
  and its backtrace go to `*error-output*`. A REST handler's error no
  longer offers the debugger.

- **`start-gui` and `start-rest` returned before their server listened**
  (#614). `clack:clackup` binds in a thread of its own, so a request
  sent at once was refused, and a taken port's error was signalled in
  that thread: the call returned as if it had started, and a second
  `start-gui` returned the dead handle. Both now bind in the caller
  through Hunchentoot, as clack serves an app, and return once the
  socket listens; a taken port signals `usocket:address-in-use-error`
  in the caller and leaves the GUI stopped. `stop-rest` still stops a
  handler from `clack:clackup` that a host keeps in `*clack-app*`. The
  test fixtures no longer sleep 0.3 s for the listener; CI's GUI step
  lost five tests to it, each after a 20-second connect timeout. The
  manual said `start-rest` returns the server's handle: it returns the
  ningle app, and `stop-rest` stops `*clack-app*` by default.

- **A read-write lock's non-blocking try refused an idle lock** (#615).
  `acquire-write-lock :wait-p nil` took the lock only when its drain
  semaphore's count was 0. A writer that stops waiting for readers can
  leave a reader's signal there: when the last reader leaves just as
  the writer becomes active, or as the writer unwinds. Until a later
  writer waited for readers, every try on the idle lock returned NIL.
  The try no longer reads the count. No engine code tries without
  waiting since #575.

- **A non-blocking upgrade from a read lock never succeeded** (#616).
  `acquire-write-lock :wait-p nil :reading-p t` asked for no readers
  before it gave up the caller's own read lock, so it returned NIL
  even to the lock's only reader. A caller passing `:reading-p t`
  without a read lock took the lock and drove the reader count to -1.
  The try now counts the caller's read lock: it takes the lock when
  that is the only one, and refuses a caller with none.

- **An unwound upgrade read while another thread wrote** (#617). An
  upgrade (`with-write-lock :reading-p t` inside `with-read-lock`)
  gives up its read lock when it queues. Unwound while still queued,
  by an interrupt, a timeout or a destroyed thread, it took the read
  lock back at once, even when its own was the last read lock and the
  writer ahead of it had begun writing. A caller that caught the
  unwind inside its `with-read-lock` then read alongside that writer.
  It now takes the read lock back at once only while readers still
  hold the writer off, and otherwise waits for the writer's release,
  as a reader does.

- **`open-lhash` returned a table it could not open** (#612). A wrong
  magic byte in one of a table's three files, or an armed journal
  naming bytes past a file's end, was caught inside the open and
  logged at debug level, and the table came back with its files
  unmapped. Its first read then failed with an unrelated `TYPE-ERROR`,
  and `open-graph` over such a table opened, wrote `.dirty`, and could
  not close. The open now releases what it mapped and signals the
  error, so `open-graph` refuses before it writes anything. A missing
  `table.dat` was reported as `MUNMAP-FILE` called on NIL; the error
  now names the file.

- **A failed update of a missing key chained a new overflow bucket**
  (#613). `lhash-update` and `lhash-custom-update` of a key not in the
  table, in a full bucket with no overflow, acquired an overflow bucket
  and linked it in before they signalled `nonexistent-key-error`. They
  now follow the chain without lengthening it.

- **A snapshot record the restore does not know stopped it with a bare
  `CASE-FAILURE`** (#610). Its clause meant to log the record and skip
  it, but in an `ecase` `otherwise` is a key, not a catch-all, so the
  clause never ran. The restore still stops there, because a skip would
  lose the record's data. The error now names the record's kind and the
  snapshot file.

- **A slave made with `:replay-txn-dir` and no `:package` failed after
  it had written the store** (#611). The restore bound `*package*` to
  NIL, and the `.dirty` marker it left made the corrected retry fail
  with `store-not-closed-cleanly-error`. `make-graph` now refuses such
  a call, or one whose `:package` names no package, before it creates
  anything. The `make-graph` docstring now documents `:package`.
  `replay` and `migrate-graph` given a package name that names no
  package now get an error that says so, not a `TYPE-ERROR`.

- **The buffer pool's forced GC failed on CCL** (#607). With
  `*allow-force-gc-p*` set and free memory under
  `*free-memory-low-water-mark*`, the monitor called an undefined `gc`,
  and its thread stopped refilling the pool. It now calls `ccl:gc`. On
  LispWorks, `free-memory` returned NIL and the same comparison failed;
  it now answers "plenty", as on ECL, so the forced GC never runs there.

- **Coverage reports listed code the tests ran** (#606).
  `tests/coverage-report.py changed` listed as not run some forms that
  sb-cover marks whether or not a test used them: load-time forms,
  defining forms, and a parameter's binding spec or constant default.
  It also took a docstring line opening with a parenthesis for the
  start of a form. It now reads a directory of reports together and
  runs from any directory, and `tests/coverage.sh` compiles graph-db's
  own systems in every run, so a second run of an unchanged tree reads
  as the first did.

- **The GUI answered a stopped query as too expensive** (#603). A
  query its host stopped through its control (`request-query-stop`)
  was answered `400 query-too-expensive`, as one over its inference
  budget is, by the workbench's Prolog endpoint and by the structured
  builder's. Both now answer `400 query-stopped`, with the reason the
  host gave in the message. A budget or deadline overrun answers as
  before.

### Removed

- **Allocator code nothing called** (#604): `test-allocator`, the
  `memory` structure's `free-list-thread`, `cache` and `cache-lock`, and
  `serialize-pointer` and `deserialize-pointer` on a `memory`. None was
  exported.

- **Transaction code nothing called** (#604). The single-shot
  persistence path `persist-transaction`, with `persist-tx`, its two
  stream writers and `transaction-temporary-pathname`: a commit writes
  its file through `prepare-tx-persistence` and
  `finalize-tx-persistence`. `tx-writes-locks`, with
  `ordered-bucket-locks` and `call-with-locks`; `applicable-views`,
  with `call-for-applicable-views` and `do-applicable-views`; and
  `object-set-empty-p`, `maybe-free-from-heap`,
  `%multi-geometry-slot-class-p` and `recovery-transactions`. None was
  exported, and nothing here or in the repositories that load the
  engine calls them.

- **Node record code that never ran** (#604). `save-node` and its one
  caller, `save-edge`, the write path from before transactions: nothing
  had called `save-edge` since the initial import, here or in the
  repositories that load the engine, and neither was exported. And
  `primitive-node.lisp`'s `print-object` on `node`, which `edge.lisp`
  replaced as it loaded with a method on the same class; that method
  is now on `edge`, which is what it prints.

- **Skip-list code nothing called** (#604). The REPL exercises
  `sl-test`, `sl-perf-test`, `sl-string-test`, `sl-dup-test` and
  `sl-corruption-test`, which wrote `/var/tmp/sl.dat` from inside the
  loaded system: the main suite tests what they exercised, and
  `tests/perf/bplus-bench.lisp` measures the skip list.
  `random-level-between`, `hash-skip-key`, and `serialize-uuid` and
  `deserialize-uuid` on an array, which defined generic functions of
  their own that nothing else used. The conditions
  `skip-list-duplicate-error` and `skip-list-kv-not-found-error`, which
  nothing signals; `docs/unique-constraint-design.md` says why a
  duplicate is not refused that way. And `lock-skip-node`'s `:waitp`
  and `:timeout`: its one caller always waited, and CCL and LispWorks
  never honoured both. Nothing has called any of these since the
  initial import, here or in the repositories that load the engine,
  and none was exported.

- **The Prolog functor `map-query/5`, and `default-functor-p`** (#604).
  `map-query/5` evaluated a function on each solution for the first
  `map-query` macro, which has been commented out since the initial
  import. The `map-query` macro in use maps over a query's results and
  never called it. It was registered, and so reachable as a goal from
  Lisp; the guard already withheld it from free text, and its name
  leaves the guard's exclusion list with it. `default-functor-p` had
  no caller and was not exported. Gone with them: a second
  `defvar` of `*prolog-global-functors*`, which never took effect
  because `globals.lisp` defines it first, and two commented-out
  forms.

- **Six unused methods on a mapped file, and two types** (#604):
  `incf-uint64`, `decf-uint64`, `serialize-uint32`,
  `deserialize-uint32`, `serialize-uint40` and `deserialize-uint40`,
  with the types `uint32` and `uint40`. Nothing has called them since
  the initial import. The skip list's counters live on its heap, whose
  own `incf-uint64` and `decf-uint64` stay; the only other caller,
  `pmem.lisp`, is a file no system builds. None was exported.

- **`filtered-backup`** (#604). It wrote the scope a device may hold in
  the backup format, for a device to seed from with `recreate-graph`.
  Nothing has called it since the peer-replication work added it: a
  device is seeded by a pull with a full resync. It was not exported.

- **`next-in-queue-p` and `lock-unused-p`** (#604). They asked a
  read-write lock whether a thread was first among its writers, and
  whether it was idle, taking the lock's mutex around the internal
  checks the lock itself uses. Nothing has called either since the
  initial import, and neither was exported.

- **`read-bucket-as-bytes`** (#604). It read a linear-hash bucket's
  records as raw bytes, and nothing has called it since the initial
  import; a comment in the removal path named it as an idea. It was
  not exported.

- **`release-buffer`** (#604). It returned a byte vector to the buffer
  pool, and nothing has called it since the initial import: the engine
  takes buffers with `get-buffer` and never gives them back. It was not
  exported.

### Security

- **The report of a failed REST request has no password in it** (#10088),
  on every system. When a handler signalled, the server printed the whole
  request on its error output, and a backtrace with the request in it: a
  REST request carries its user's password. `start-rest` and `start-gui`
  now log the method, the path without its query, the error, and on SBCL
  the names of the functions that were running, through log4cl. Where the
  error's own text has the password it reads `***`. Any other secret that
  a procedure puts into its errors is still logged.

- **A request that overflows the stack no longer ends the server**
  (#10106), on every system. A body of deeply nested JSON did, from
  anybody who could connect: a full stack is no `error`, nothing took it,
  and a server without SBCL's debugger ended, with every store it had open.
  `start-rest` and `start-gui` now answer 500 and go on, for a full heap
  and a time limit that a handler lets pass too. A host that serves
  `make-gui-app` through a listener of its own needs the same there.

- **The GUI on Windows asks for no file but its own** (#10012). A request
  path went into a file name as it came, and Windows reads some names in
  another way: for `/%5C%5CHOST%5Cshare%5Cx` it logs in at HOST as the user
  who runs the server, before the GUI could refuse the path. Drives, pipes,
  devices, a file's hidden streams and names whose end Windows drops are now
  refused before anything is looked up. A link under the static folder that
  leads out of it was followed there, as SBCL's `truename` on Windows does
  not see links; the GUI now asks Windows where the file is.

## [5.3.1] - 2026-12-11

### Added

- **Coverage reports** (#601). `tests/coverage.sh` runs a test system
  under SBCL's sb-cover; `tests/coverage-report.py` prints its per-file
  table, or the forms no test ran on the lines a branch changed. CI
  publishes the main, query, spacetime and rules suites' reports
  nightly. `tests/late-declaration-tests.lisp` checks each kind of index
  declared on a type whose nodes are already stored.

### Fixed

- **A one-slot `def-unique` could not be read** (#598). It was
  enforced at commit, but `unique-lookup` signalled
  `query-precondition-error`, by the slot's name or a one-element list,
  because a one-slot read looked only at `:unique` slot options. It now
  falls back to the `def-unique` tuple.
- **A `:unique` slot added to a stored type was never built** (#599).
  When the store already had a `unique-indexes.dat`, the open restored
  it and skipped the rebuild, and nothing built the new slot's index:
  `unique-lookup` missed the stored nodes and a duplicate committed. A
  memory graph whose image carried its unique indexes did the same. The
  open now builds a missing `:unique` slot index from its owner's
  nodes, as it builds a missing `def-unique`, on disk and in memory. A
  duplicate already stored is logged and the first kept, and a value
  whose key cannot be built is logged and left out, so the open goes
  on. The same
  happens after a rollback to a release that lacked the constraint
  dropped it from the sidecar. A duplicate accepted before upgrading
  stays: `regenerate-unique-indexes` names it in the log.
- **A geometry `:index` slot added to a stored type was never built**
  (#602), the spatial twin of #599 and #600: with a
  `spatial-indexes.dat` present, the open built no index for it, and
  spatial queries over that type returned nothing for its stored nodes.
  The open now builds it, on disk and in memory, lazy included. An owner
  with no stored node costs a read of its type index, and one whose
  nodes hold no geometry gets an empty index, so the next open does not
  scan it again.
- **An `:index` slot added to a stored type was never built** (#600),
  in the same way on disk when the store had a
  `secondary-indexes.dat`: `index-lookup` missed the stored nodes.
  The open now builds it, as it builds a missing `def-index`. A
  geometry slot is left to the spatial index.

## [5.3.0] - 2026-12-10

### Added

- **The GUI's open node shows its edges by kind, and walks** (#582,
  the explorer's rework, #553). Under its slots a node has one group
  for each edge type in each direction, with the count; a group lists
  20 neighbours a request, each by name, and a click on one walks to
  it: on the canvas with the edge between, selected and opened. A
  group's "Add to canvas" puts that kind on the canvas by itself, 100
  edges at the most. Two arrows at the panel's head walk back and
  forward through what was opened. The id has "Copy id" and "Copy
  address". An edge's ends are shown by name, each a way to its node.
  A node the canvas does not have offers "Show on canvas".

- **The GUI's Find searches the graph** (#581, the explorer's rework,
  #553). Find's panel has a form in place of a list of fifty nodes: a
  vertex type with its stored count, a slot (marked where an index
  serves it), "starts with", "contains" or "is", and a value or a
  node's id. A line says what the search will do before it is run: a
  list as stored, an id looked up directly, an index, or a read of the
  type a step at a time. The foot says how far the search got and
  offers More, Read on, and "Add these N to canvas". A row is the
  node's name with two more slots, or with the slot that matched. A
  second list, "On the canvas", is every node drawn, by name,
  filtered as it is typed in.
- **"Named by" in the GUI** (#581): a person chooses, for a type, the
  slots its nodes are named by. The choice is kept in the browser for
  the graph, sent with every request that returns nodes, and renames
  Find's list, the canvas's nodes and the open node at once.
- **`allSlots` in the GUI's stats** (#581): each vertex type's entry
  lists the type's slots with its ancestors'. `slots` stays the
  type's own.
- **`compact-device graph`** (#570) rewrites a peer device's store to
  hold its live nodes and nothing else, and closes it. A purge took a node
  out of every lookup and left its id and values in the device's files:
  the freed blocks and old versions of the heap, unlinked index nodes,
  the snapshot backups, the log of the device's own ops, and in memory
  the image and journal. On disk it replays the live nodes into a fresh
  store with `migrate-graph` and puts it in the old one's place; in memory
  it writes the checkpoint and removes the logs of pushed ops. It refuses,
  with `device-not-compactable`, while the device has an op to push. A
  crash part way is finished or undone by the next `open-graph` or
  `make-graph` of the location, from a marker in each directory the
  replacement uses; a directory under those names without one is never
  deleted, and the open signals `store-replacement-cut-short` rather
  than finish over something put at the location meanwhile; what it
  cannot remove it logs, and the open goes on. Through a link, the
  directory it names is replaced; links inside are removed, never
  followed. The application's `rejections.dat` is kept. The file system's
  and the disk's own copies are outside the engine: encrypt the disk
  where that matters.
- **Replication and view-walk benchmarks** (#574):
  `tests/perf/replication-bench.lisp`. A master streaming to a slave,
  catching up and live; a device's syncs with its hub over a socket, from
  the first to pushes that merge; and view walks, rebuilds, and commits
  while another thread walks. The second end of a replication bench runs
  in a child image. `run-replication-bench`, or `tests/perf/run-bench.sh`
  with a bench's name.
- **The GUI explorer's read routes** (#553). Every node a route
  returns has a `name` made of its own values: the slots a request's
  `names` gives, else `:names` on `start-gui` or `make-gui-app`, else
  the first of `name`, `title`, `label`, else the first slot holding
  text. `nodes` pages through a type with a `next` to go on from,
  finds a node by its id, and searches a slot or every slot: through
  an ordered index or a unique constraint where one serves, otherwise
  by reading the type a bounded step at a time, saying how many ids it
  has looked up. `node` counts a vertex's edges
  by type and direction, `neighbors` pages one such kind, `briefs`
  names a batch of ids, and `neighborhood` says its true `total`. The
  stats report each vertex type's stored count with its subtypes in
  `stored`, its index-served slots in `served` and its default naming
  slots in `namedBy`; capabilities report the
  read's step as `readStep`. The page is unchanged and uses none of
  it yet.
- **`regenerate-vector-segments graph`** (#567) builds every vector
  segment again from the nodes.
- **`enable-forward-rules graph :on-step fn`** (#561): an application
  hears each forward step's reports as it happens. `fn`, a function of
  the graph and the run's `rule-report`s -- one per rule that ran,
  derived and refused alike -- is called after each queued delta's
  rules, outside the step's transactions, on the thread that ran the
  step, and once for the opt-in's own `run-rules`. A signal from it is
  logged and the step goes on, so the commit is unaffected; enabling
  again replaces it, and NIL removes it.

### Changed

- **A node on the GUI's canvas is labelled with its name** (#582); it
  was its type's name, which is now the colour alone, named in the
  status bar. A cut expansion says the true total ("Central: 100 of
  33,814 edges shown"), the view draws back when an expansion's
  neighbours are not all in view, and what the last action added has
  a dashed ring. The layout makes room for the labels.
- **The GUI's open node shows a value as what it is** (#582): a list
  as its elements, a keyword in the code face, an object as JSON,
  nothing as "none". It showed a list as JSON and nothing as "null".
  `inspector.js` is gone; `node-panel.js` takes its place.

- **A row of the GUI's Find opens its node** (#581). It puts the node
  on the canvas, selects it and opens it to be read, and Find stays
  open where there is room; the old list's row seeded the canvas and
  closed the list. A vertex type's row in the stats sets Find's type.
  The workbench's "Send N nodes to canvas" asks one `briefs` request
  in place of a `node` request for each id. Clear leaves Find's
  search as it is.

- **The GUI's page has a new frame** (#580, the explorer's rework,
  #553). A bar holds a button with the picked graph's name and the
  two tabs; the roster and stats are behind that button, folded once
  an open graph is picked. The list of a type's nodes and the open
  node are panels over the canvas that fold to tabs, so the canvas
  keeps the whole main region; a click on the canvas now leaves a
  folded node panel folded. The status line is under the canvas and
  gains a dot and name for each type drawn, and Fit. The page works
  at 900 by 520 px and at 400 px wide: under 1,000 px one panel shows
  at a time and the sidebar is a drawer, under 620 px Find, the
  canvas and the node take turns. Sizes are measured on the page's
  own box, so a frame behaves as its size says. The page has an
  address, `#graph=NAME&node=ID`, read on load and when it changes
  and kept current without adding to the browser's history. The
  browser keeps what was folded and the node panel's width.
  `tests/gui/run-page-drive.sh` drives the page in a headless
  browser, with a check for every function of
  `docs/gui-explorer-functions.md`.

- **Symbol values in the GUI's node route** (#553) use their stored
  spelling. A keyword previously returned in camel case as `"netHost"`
  now reads `":net-host"`.

- **The GUI in another page's frame** (#554). The second tab reads
  "Workbench", where it read "Query": a page that embeds the GUI may
  have a query page of its own. The page is light where the system's
  setting is light, the canvas included; it was always dark. A roster
  of one open graph opens on it, with no pick.

- **A walk of a view reads its entries before it calls the function**
  (#568), for `map-view` and `map-reduced-view`. The function runs with
  no lock held, so what it does no longer keeps commits waiting. A walk
  that is left early, by a `return-from` for example, has read the whole
  range by then: give `:count` to stop early. `:write-p` is accepted and
  ignored.
- **`regenerate-view` and a `def-view` that builds its index wait for a
  commit that is under way,** and commits and new snapshots wait for
  them (#568). Before, only commits of the view's type did, and then
  everything behind them.
- **Peers merge field by field without a merge policy** (#566). A hub or
  a device opened without `:merge-policy` took an incoming edit as the
  whole node. When a hub and a device had edited different fields of a
  node, each ended with the other's edit and without its own, and
  nothing was recorded. Now only the fields the author changed are taken
  over, and for a field that both changed the later edit wins on both
  sides. There is no setting for the old way. `make-merge-policy` is
  exported, and the manual says what a policy is for (Chapter 16,
  "Conflict resolution"). **Edits already lost do not come back.** **A
  device in another language has to merge in the same way.**

### Fixed

- **A slave waited for good on a master that vanished** (#552). A
  slave only reads from its connection, so a master whose host lost
  power, or a firewall that dropped the connection's state, left it
  waiting on a connection nothing would ever arrive on or close, and it
  never fell into its reconnection (#549); a device's sync with such a
  hub hung the same way. Both connections now have TCP keep-alive, by
  default noticing a silent far end in about two minutes, and
  `*replication-keepalive*` sets the times on Linux and macOS.
  `tests/slave-keepalive.sh` drops every packet between a slave and
  its master in a network namespace and checks the slave connects
  again.
- **`(= ?x ?x)` compiled to a failure** (#482). On a variable the
  compiler already held, the occurs check found `?x` inside `?x`, and
  the goal and every goal after it compiled to a constant failure, so
  a query returned nothing. It now succeeds and binds nothing.
- **A hub's refusal told a device about nodes it may not see** (#584).
  The rejection a device keeps carried the refusing condition's whole
  report: for a unique value, the id of the hub's node holding it; for
  an overlapping temporal claim or a membership, the hub's claims; for a
  cardinality or domain/range rule, the hub's count of edges or the
  endpoint's class. The message is now `peer-refusal-text`, which says
  the rule and what the op itself carried. A refusal it does not know
  reads as its type alone; an application specializes it for its own.
  The hub's log keeps the full report.
- **A migrated device's values unique by origin stopped colliding**
  (#583). `migrate-graph` replays into a plain graph, which keyed every
  such value under one origin of its own and saved that index; the
  first open as the device restored it and keyed new values by their
  real origin, so the two never met and a duplicate committed. A plain
  graph in a store with `node-origins.dat` now removes that sidecar
  instead of saving it, and the next peer open rebuilds the index. A
  store migrated before wants one `regenerate-unique-indexes` after
  its first open as a peer.
- **`make-graph` over a cleanly closed store corrupted it** (#587). With
  no `.dirty` there, #246's refusal never fired: the make reset the
  heap's allocation pointer and then failed, and the next open of the
  store wrote new nodes over old ones. `make-graph` and
  `make-memory-graph` now refuse a location holding `heap.dat`,
  `schema.dat` or `graph.img` with `store-already-exists-error`, before
  writing anything; `make-memory-graph` used to start a fresh store
  there and orphan the old one's image and journal. A make that fails
  before it has built a store removes those files, so a retry runs.
- **An index read through a subclass returned its siblings' nodes**
  (#585). An index declared on a parent type holds every subclass's
  nodes, and `index-lookup`, `index-range`, `map-index`,
  `find-by-slot` and `find-slot-range` named with one subclass returned
  the others' too. They now keep the class asked for and its own
  subclasses; the walk still reads every match of the parent's index.
  `index-count`, `map-index-prefixes`, `count-index-lookup` and
  `map-count-index` read entries or counts, which carry no type, so a
  subclass of the index's owner now signals `query-precondition-error`
  there instead of answering for the whole parent. Read those through
  the owner, or declare an index on the subclass.
- **GUI: an expanded node no longer jumps** (#582). The layout packs
  the picture from the origin of its own space after every pass,
  wherever the view is, so a node expanded near the canvas's middle
  could land off its edge. The picture is moved back after the pass.
- **GUI: a slot's name is not broken inside a word** (#582). Beside a
  long value in a narrow panel a name was broken a few letters a
  line.
- **GUI: the open node's panel closes only when what it is on is
  removed** (#582). Removing anything from the canvas closed it.
- **GUI: two quick clicks on two things no longer expand the second**
  (#582). The canvas's library calls any two clicks within a quarter
  of a second a double click.

- **A device killed during or just after a sync** (#573) puts itself
  right at its next open. It writes `pull-pending.dat` before it applies
  what it pulls, and removes it once that is safe: on disk at a clean
  close, which also writes the sidecars, in memory with the next
  checkpoint; a pulled write that failed part way leaves it in place. An
  open that finds the file builds the views and indexes again from the
  nodes, where they could keep entries of a replaced version. In memory,
  what was pulled since the last checkpoint was lost for good, the cursor
  being past it; now the next `peer-sync` is a full resync that purges
  what the hub does not ship, until one ends with no node deferred. A
  purge stopped part way is finished. **A disk device killed after a sync
  and before a clean close rebuilds its views and indexes at the next
  open.** A device left so by an earlier release needs a full resync,
  and on disk the `regenerate-` functions of the manual's Chapter 16.
- **A device's commit of a node a sync purged meanwhile** (#572) is
  refused with `stale-revision-error`, and nothing is journaled. It
  failed after it was journaled, and each open then replayed it and
  failed the same way, so the store could not be opened. A store left
  so is opened again by moving that commit's `.txn` file out of `tx/`
  and opening with `:if-not-closed :recover` (manual, Chapter 16).
- **Views and indexes with keys of mixed types** (#571). `less-than`
  put NIL and T both before and after other symbols, timestamps and
  UUIDs, and a number and a list each before the other; `greater-than`
  agreed with neither. A view or index with such keys was in no order:
  a lookup by key missed nodes, a map-reduce view with a NIL or T key
  could count wrong, and a commit to one could hang for good. Keys now
  have one order: NIL, then T, numbers, lists, timestamps, UUIDs, other
  symbols and strings. Pairs that had an order keep it. **Once after
  upgrading**, a store whose views or indexes may hold such keys, any
  map-reduce view with a NIL or T key among them, rebuilds them:
  `regenerate-all-views`, `regenerate-secondary-indexes`,
  `regenerate-unique-indexes` and `rebuild-count-indexes`, each with
  the graph.
- **Keys equal in value** (#576). Two timestamps of one moment, two
  UUID objects of one value, and `1` and `1.0` are now one key, where
  they were neither equal nor before each other: a key read back from an
  index is a new object, and `equal` compared these by identity. A view
  keyed by such keys missed its nodes by key and counted each node as a
  group of its own, and on the B+ tree a walk over them never ended,
  until the heap ran out. Symbols of one name in two packages are
  ordered by package, and characters, which signalled, sort after the
  other symbols and before strings. Count indexes compare them so too.
  The same one-time rebuild as for #571 puts a store right.
- **Counts and unique values equal in value** (#577). Where they tallied
  keys in hash tables, which compare a timestamp or a UUID object by
  identity and `1` apart from `1.0`, they kept such keys apart: the
  count index inside a transaction and in its rebuild, the check of a
  transaction's own writes against each other for a unique value, and a
  memory graph's unique indexes. Two nodes of one unique moment could both
  commit. They now key by a form of the key in which keys equal in value
  are equal, and a memory graph's image written before is read so.
- **A commit gets past threads that read its type's views** (#575). A
  commit's view update tried each view's lock without waiting, and slept
  a millisecond longer after each miss, while it held the transaction
  manager's lock, so every other commit waited too. Threads reading a
  view in a loop could keep it out for minutes: two paging with
  `map-view :count`, or before #568 one walking the whole view. It now
  waits in the lock's queue, as it always did on CCL, and holds off new
  readers while it waits. A writer of the read-write lock that was
  interrupted while readers drained stayed its writer, so every later
  reader waited for good; it now gives the lock back.
- **Vector search on a device finds what the device holds** (#567).
  Nodes that a hub sent were not in the device's vector segments, and
  nodes that it purged stayed in them, with their vectors, also after a
  reopen. A device now also follows a hub that changes the width of its
  vectors. **Run `(regenerate-vector-segments graph)` once on each
  device** that has synced and has a `:vector-index` slot.
- **A vector that is removed is overwritten in the segment's file**
  (#567). It stayed there until another took its place.
- **A store whose vectors have several widths opens after a kill**
  (#567), or without its segment file. The segment is built again at the
  width it had, or at one that a node has, and the others are left out
  with a warning in the log. One such vector ended the open with an
  error.
- **A purge on a device waits for a commit that is under way** (#567).
  It could take a node between the commit's write of it and its entries
  in the views and indexes, which then stayed.
- **A field that is cleared on one peer is cleared on the others**
  (#566). With a merge policy set, `slot-makunbound` on a hub or a
  device did not reach the other side.
- **A change of case reaches the other peers** (#566). With a merge
  policy set, an edit from "bob" to "Bob" counted as none.
- **A merge leaves the timestamps that an edit did not touch** (#566).
  With a merge policy set, an edit of any field brought the author's
  value of every timestamp in the node with it, over a later edit here.
- **A device whose edit lost gets the value that won** (#566). It could
  keep its own for good, when the winning edit had set the field to the
  value that the hub had already. The hub now ships it the node at its
  next sync.
- **Edits of different fields of an edge both stay** (#566), and a hub
  takes an edge's weight from a device. The edge was overwritten as a
  whole, with a merge policy or without, except for the weight, which
  the hub left as it was or at 1.0.
- **A device with a merge policy no longer prints a warning for each
  edit it pulls** (#566), that no transaction is in progress.
- **A view walk whose function opens a snapshot or a transaction no
  longer hangs** (#568). `map-view` and `map-reduced-view` called it
  with the view locked. When another thread committed a node of that
  type at the same time, each waited for the other, and from then on no
  commit to the graph got through. A snapshot is opened by
  `with-read-snapshot` and by a `select` with `:snapshot t` or `:as-of`.
  The function can now also save the nodes it is called with, which hung
  the thread unless `:write-p` was given (#12). `def-view` on an open
  graph, with a `:map` function that opens a snapshot, hung in the same
  way.
- **A view that is rebuilt while a commit is under way counts its nodes
  once** (#568). The rebuild could count a node that the commit then
  counted again, and the total of a map-reduce view stayed wrong.
  **Regenerate a map-reduce view that was defined or regenerated while
  other threads were committing.**
- **A rebuild inside a snapshot or a transaction is of what is committed
  now** (#568). It read the nodes as they were when that began, and put
  values back into the view that a commit had replaced since.
- **`invoke-graph-view` does not hang with a rebuild of the same view**
  (#568) that starts at the same time.
- **`map-view` with `:include-deleted-p t` returns the entries** (#568).
  It returned none at all, since the first version.
- **An edit on a device while a pull writes the same node leaves no old
  entry** (#568) in the device's views and indexes, and is stamped past
  the value it replaces.
- **A retried transaction whose body fails commits nothing** (#563). A
  transaction that loses a conflict with another thread's commit is run
  again. When its body then left early, by an error, a `return-from` or
  a `throw`, what it had written up to there was committed, though the
  caller got the error. A body that checks something another thread
  changes, and signals when it does not hold, is the likely case. The
  fault is as old as transactions here (2014), and is in 4.0.0 and
  5.2.1.
- **A peer's merge keeps the fields of a node it has not read** (#560).
  A hub or a device opened with a `:merge-policy` erased every field
  that an edit from another peer did not change, unless the node had
  been read since it was last loaded: after a restart, or once a garbage
  collection had taken it out of the cache. A safety field was erased
  too, and an edit to one was compared with nothing instead of with its
  value. The code is as old as merge policies; 4.0.0 and 5.2.1 were
  tried and have this. **Check a store that has run such a peer for
  nodes with missing fields.** The values are in a snapshot or a backup
  from before the edit.
- **A node that leaves a device's scope goes from the device, also after
  a hub restart** (#569). A hub purged what it knew the device to hold,
  from a list that was in memory and started empty each time the device
  was registered. A node that left the scope before a restart and the
  next sync stayed on the device for good. So did what a narrower scope
  left out, when the device was registered again to set it, and a node
  whose acknowledgement was lost. The hub now keeps what it has sent to
  each device on disk, in `disclosed/`, and purges by that. **Upgrade a
  hub before its devices:** with #564's fix a device leaves some nodes
  unacknowledged, and an older hub does not purge those. **A device can
  still have such nodes from before:** run
  `(peer-sync graph :purge-unshipped t)` once on each (the manual, "What
  a hub takes back"). A purge also takes the node's stamps and its
  conflict records.
- **A device's edit of a node it was shipped wins over the hub's older
  value** (#565). Last-writer-wins compares Lamport stamps, and a device
  did not move its clock when it was shipped a node. Its edit could then
  be stamped below the value it replaced: the hub kept its own, and
  recorded neither a conflict nor a rejection, while the device showed
  the edit. A new device was open to this until it had pulled enough
  edits, and any device for a node that had just entered its scope. The
  hub now sends its clock with each node, in the packet's Lamport field,
  which had the node's epoch and which no device read. **An edit already
  lost is only on the device that made it,** and only until the hub next
  ships the node, which it does after a restart. **A device in another
  language has to take up that field.**
- **A device takes the hub's edit of a field it had a refused edit of**
  (#565). When a hub rejected a device's op, its clock did not pass the
  op's stamp, and the device could refuse the hub's next edits of the
  field as older than its own.
- **A sync does not hide a device's unpushed edits** (#564). A sync
  pulls before it pushes, and a node the hub shipped whole was written
  over the device's copy with the edits in it. The hub then got the
  edits, but the device went on showing the older values. It took no
  more than to make a node on a device, sync, edit it and sync; the
  first sync after a hub restart and a full resync did it too. Without
  a merge policy the device's next edit of the node carried the older
  values back, and the hub lost the edit as well. The device now keeps
  its copy, pushes, and pulls once more in the same `peer-sync`, which
  ends with what the hub made of the two. **Changed with it:** such a
  sync makes two connections, and five at most; the result has a third
  list, `:deferred`, of nodes edited during each of them. The wire is
  unchanged, and **a device in another language has to do the same**
  (the manual, "A node shipped over the device's own edits").
- **A node shipped again replaces the device's copy in its views and
  indexes** (#564). It was added beside the entries of the copy: a view
  could list it under an old key, a map-reduce view counted it twice
  even when nothing had changed, and its old unique value stayed taken.
  Every node is shipped again after a hub restart. **Regenerate the
  views and indexes of each device once** (the same section).
- **A commit on a device while a sync runs is not lost** (#564), when it
  is made on another thread just as the pull writes the same node.
- **The nodes of a pull that was cut can be edited after a restart**
  (#564). A transaction on the device did not see them until the next
  sync.
- **What a hook or a forward rule edits on a hub reaches the devices**
  (#562). An after-commit hook that ran after a device's op committed
  under that op's id. A device that had applied the op, its author
  included, took the hook's transaction for the same op and dropped it:
  it got the nodes the hook created or deleted, and not its edits of
  nodes the device held. A forward rule with `:drain :commit` runs in
  such a hook. The fields such an edit changed had the device's stamp
  or an older one, and a node the hook created counted as the device's
  under a unique constraint with `:scope :origin`. All three are now
  the hub's own. **Edits already missed are not sent again:** on each
  device run `(peer-sync graph :full-resync t)` (the manual, "Hooks and
  forward rules on a hub").
- **A delete that a hub refuses leaves the node's stamps** (#562). The
  hub dropped them while it tried the op. The node stayed without them,
  and its fields lost to the next edit from a device, however old.
- **A killed hub keeps the conflicts of the op it was applying** (#558).
  A hub committed a device's op first and recorded the conflicts of its
  merge afterwards. Killed in between, it never recorded them: the
  device pushed the op again and the hub dropped it as applied, so the
  change the merge had set aside was neither applied nor shown to
  anyone. The conflicts are now on disk before the op is committed, and
  an op whose conflicts cannot be written is not committed. A device
  lost them too, when its policy took the incoming value and surfaced
  the one it replaced; it now records them before it applies the op.
  **Changed with it:** the hub's other commits wait while the conflicts
  are written, about 10 ms with 1,000 of them held, so clear the
  resolved ones (`graph-db::clear-resolved-peer-conflicts`).
- **A peer killed while it writes its conflicts, rejections, stamps or
  node origins** keeps the file it had (#558). Each was written in
  place, and a kill left a part of it, which the next open could not
  read. A conflict or a rejection whose write failed was also held in
  memory only, and so was never written by a later attempt.
- **The GUI's stats answer on a large store** (#546). The per-type
  counts read every node of the graph to learn its class: on a store
  of about a million vertices the stats pane got no answer in 100
  seconds, the builder had no schema, and the page asked twice at
  each pick, so a few picks used up the browser's six connections.
  The counts now come from the type index, with no node read, and
  the page asks once a pick. **Changed with it:** a per-type count is
  of stored nodes, so a deleted node is counted until the store is
  compacted, as the totals beside it always were; the pane says so
  under "Counts by type".
- **A slave reconnects to its master** (#549). When the connection
  ended, between two transactions or inside one, the slave's receiving
  thread died and replication stopped until the slave was restarted;
  a Lisp run with its debugger disabled exited. The manual promised
  otherwise. It now connects again and resumes from the last
  transaction it applied, after a wait of a second that doubles up to
  a minute while nothing arrives. **Changed with it:** a slave whose
  master is down no longer gives up after about eight and a half
  minutes, and closing one no longer waits for that. A handshake that
  does not match and a transaction that cannot be applied still end
  the thread with an error.
- **A slave killed while it received a transaction** can receive it
  again (#549). The file it left made every later attempt fail.
- **A master survives a failed handshake** (#549). A connection to its
  replication port that closed early, or had the wrong key, was an
  unhandled error, which ended a master run with its debugger disabled.
- **A slave that connects during a commit is sent whole transactions**
  (#547). It could be sent the part of one that the master had appended
  to its log so far, and then all of it again.
- **A new slave counts each transaction once** (#550). `make-graph`
  started to receive before it built the count indexes, so what arrived
  in between could be counted twice.
- **A transaction a killed master recovers reaches its slaves** (#551).
  A master killed between making a commit durable and logging it for
  its slaves recovered the commit when it was next opened, and never
  sent it. The open now writes it to the log first. One that such a
  master recovered before this release is still missing from its
  slaves, and nothing in the log shows it: to be sure of a slave, make
  it again.
- **An op a killed peer recovers is in its feed** (#555). A device or a
  hub killed between making a commit durable and putting it in its feed
  recovered the commit when it was next opened and never offered it: a
  device's edit stayed on that device. The op's identity is now in its
  `.txn` file before the commit, and the next open puts the op in the
  feed under it, once. An op lost this way before this release stays
  lost. With it: a hub killed while it took in a device's op no longer
  takes it in again under a second sequence number, and a node such an
  op created is still its author's to a `:scope :origin` constraint.
- **An in-memory peer keeps its refused pushes** (#555). Its open did
  not load them, and its next close wrote an empty list over them.
- **A commit that cannot be logged is refused** (#556). When a master
  or a peer could not append a commit to its replication log, because
  the disk filled up for instance, the caller got the error, but the
  transaction was already durable: the next open applied it, after
  newer ones, and the log could not be read past the part that was
  written. Such a commit now leaves nothing behind, in the store or in
  the log, and can be tried again. A log that an older release left in
  that state no longer makes a master allocate what a damaged size asks
  for: it says that the log ends part way through a transaction.
- **CCL: a commit no longer waits for a connected slave** (#557). On
  CCL the thread that served a slave held a lock while it waited, and
  the master needed that lock to hand it a commit: with one idle slave
  connected, a commit took from a second to a minute. Closing a peer
  device could take minutes, and each such thread used a whole core.
  graph-db no longer depends on trivial-timeout.
- **A slave connects faster to a master with a long log** (#549). The
  master seeked past each transaction the slave already had, 32
  seconds for a million of them. It now reads past them, in about one.

## [5.2.1] - 2026-12-06

### Fixed

- **A kill during a linear-hash split or removal loses nothing**
  (#543). A split emptied its bucket in the mapped file and added the
  entries back one at a time; a removal did the same. A process
  killed in between lost entries that were committed long before:
  nodes missing from the vertex table, which no replay restores and
  which a scan cannot see are missing. Both now journal the bytes
  they change in the table's `config.dat`, and the next open puts
  them back. Opening a store writes nothing more than before: one
  made by an older release gains the journal's room at its first
  split or removal. An older release opens a store that has a
  journal, and ignores it (the manual, "A kill during a split").

## [5.2.0] - 2026-12-04

### Added

- **Rule text may be written as Lisp forms** (#531). A rule's head
  and body, and a production's body, still accept text. Every place
  that takes them now also takes a goal or a list of goals, and stores
  the text `graph-db.rules:rule-text` prints for it:
  - `make-rule-spec`;
  - `def-rule`;
  - `def-production`;
  - the `rule` and `production` records' constructors and setters.

  Symbols print without their package, so a rule can be written at a
  Lisp prompt without building strings. A form the guard could not
  read, such as a keyword, signals `rule-text-error`, a `type-error`,
  as a non-string did before (`docs/rules.md`, "Compiling a rule").
- **An open may recover a store that was not closed cleanly** (#518).
  `open-graph` takes `:if-not-closed`: `:error`, the default, refuses
  over the `.dirty` marker as before; `:recover` proceeds and runs the
  recovery every open runs. The caller vouches that no live process
  holds the store: the marker cannot tell a crash from a second
  holder. `store-closed-cleanly-p` asks whether a store's last close
  completed. `make-graph` and the memory graph are unchanged, and no
  lock is put on a store (#193).
- **One running query can be stopped from another thread** (#519).
  A caller binds `*query-control*` to a `query-control`
  (`make-query-control`) around a query, or around a request that
  runs several. The per-inference check counts into it, budget or no
  budget (`query-control-inferences`, readable from any thread), and
  after `request-query-stop` the query ends at its next inference
  with a `prolog-resource-error` that `query-stopped-p` tells from a
  budget's. A rule run ended so reports a `:stopped` refusal beside
  `:budget`. With no control bound nothing changes.
- **A rule's text can be compiled before it is stored** (#516).
  `make-rule-spec` builds the `rule-spec` that `compile-rule` takes
  without storing a record or registering a `def-rule`, and such a
  spec may carry a stored rule's name: it stands for the replacement.
  `rules-in-scope` is exported, so a caller can check a set of
  unwritten rules against each other and the store through
  `compile-rule`'s `:others`. `find-rule` answers a stored rule by
  name, beside `find-production`. All three existed internally;
  nothing changes meaning.

- **`claim-valid-now/1`, the reader's "holds now"** (#509): true when
  the evaluation instant is inside a claim's validity, by
  `claim-valid-at/2`'s own test. Unlike `now/1` it is open to free
  text, since it exposes no instant as a fact; a claim with no extent,
  or an unbound claim argument, fails it. In a rule body the compiler
  records it as a gain on the claim's start and a loss on its end, so
  a production over a derived relation hears `:added` when a run
  starts and `:lost` when it ends. It does not take the validity
  route: a reader that needs the index writes `claim-valid-at/2` with
  the instant.

- **`:history` on `run-rule`, `run-rules` and
  `enable-forward-rules`** (#509): a full pass evaluates the body over
  all time and reconciles every tuple of a sequenced rule, closed runs
  included. It applies a new rule to a store that has a past, rebuilds
  history after a version change, and is the repair of last resort;
  without it a plain pass reads the present only.

- **`compiled-rule-sequenced-p` and `compiled-rule-unsequenced-reason`**
  (#509): exported. A rule is sequenced when its head family is
  temporal, its extent policy is `:premises`, it is not recursive and
  not in a recursive stratum, and its body holds only claim goals,
  `claim-absent/7`, tests, thresholds and `not` over tests. The second
  answers NIL for a sequenced rule, else the first reason in the
  compiler's order, naming the goal it applies to.

- **A rule can state the validity of its conclusion** (#509). A third
  extent policy for rules, `:stated`, beside the default `:premises`
  and `:none`. The `rule` record gains `valid-from` and `valid-to`,
  two slots each naming a body variable as text (`"?start"`), and a
  solution's validity interval runs from `valid-from`'s value to
  `valid-to`'s, with premises and thresholds contributing nothing to
  it. It is for a rule over a relation's earlier value, whose premises
  never hold at once, so intersecting them would derive nothing even
  though the rule is true of the history. A bad pairing --
  `:stated` without a `valid-from`, the two slots naming the same
  body variable, either slot under another policy -- is refused at
  commit; a `valid-from` that is not an instant, or a `valid-to`
  before it, is a `rule-run-refusal` naming the rule at run time.
  Two stated periods of one base tuple that overlap merge into a run
  as any temporal derivation's do.

- **Several derivations of one head merge into runs** (#509). A rule
  whose head family is temporal, whose extent policy is `:premises` or
  `:stated`, and which is not in a recursive stratum now unions the
  solutions of one base tuple into runs that neither overlap nor abut,
  where two overlapping derivations were refused at commit. A run's
  identity carries its start, so a new derivation that extends it
  backwards, or bridges two runs, retracts one claim and constructs or
  extends another; one extended forwards keeps its claim. Forward mode
  reconciles a whole base tuple from every derivation the producer
  holds for it, on the forward and lost-premise paths alike, at a cost
  that grows with the tuple's derivations rather than the store; a
  changed extent is noted so a later stratum follows in the same step.
  Ruling T4-R3 still applies to a non-temporal family, to
  `:extent-policy :none`, and in a recursive stratum. Needs
  cl-temporal-extent 0.4.0 (`extent-union`).

- **`point-distance/3` and `point-within/3`** (#506): Cartesian tests
  over bound values. A point is a list of reals or a string of decimal
  numbers separated by commas, so a claim key can carry one.
  `point-distance` unifies the Euclidean distance, exact when it is
  rational; `point-within` succeeds when it is at most a radius,
  comparing squares, so integers and decimal strings compare exactly
  and a point on the boundary is inside. They read no store and are
  class `:test` in `*standing-query-functor-classes*`, so a forward
  rule can derive a membership from a reading and a centre, and
  retracting the centre and writing another withdraws and derives the
  memberships. An unbound argument fails; a malformed one signals
  `query-precondition-error`.

- `docs/architecture.md`: six hand-placed SVG architecture figures drawn from the code (the layers, the process and what it talks to, the graph directory on disk, the claim model, the threads and locks, the commit path), each with the source lines it rests on; `docs/architecture/figures.py` regenerates them (#502).

- **The `claim-validity` index** (#499): every claim family now declares
  a composite index on `(subject-namespace relation
  transaction-extent-sexp extent-sexp subject-key)`, canonically keyed
  by whether the transaction period is open (current or retracted) and
  where the validity extent ends, with an open validity sorting before
  every closed end. A page of claims valid at an instant can then read
  the open claims in key order and skip the history that ended before
  it.
- **`claim-current-valid/10` and the validity rewrite** (#499): the
  fused form of a claim store's commonest page -- `(claim ...)
  (claim-current ?c) (claim-valid-at ?c T)` -- `claim-after/9`'s rows
  filtered to the current claims whose validity possibly contains `T`,
  in `claim-after/9`'s order. The compiler fuses the three goals when
  the filters sit right after the claim goal, `?c` is a fresh named
  variable and `T` is a string literal or a variable the claim goal
  does not bind; both filters stay in the body, so a route that skips a
  claim skips one they reject. The validity route reads the new index's
  open claims in key order and merges in the ones that closed at or
  after `T`. A free `T`, a goal in between, an `:as-of` below the
  latest epoch, a snapshot a commit has passed, a read-write
  transaction, a store without the index, or a closed set over
  `*validity-closed-cap*` (10,000) fall back to `claim-after/9`'s route
  with both filters. `compile-rule` refuses the functor in a rule body
  and the rewrite fuses the three goals there; `explain-goals` names
  the run-time choice for a hand-written goal.

### Changed

- **Perf reports name the machine by an alias, from `VG_PERF_HOST` or
  `~/.config/vivace-graph/perf-host`, never by its host name; existing
  reports and baselines are renamed to the aliases** (#525).

- **The licence is stated where tools and readers look** (#526).
  `graph-db` and `graph-db/core` carry `:license`, the README has a
  License section, and `LICENSE` opens with a standard copyright line.
  The terms are unchanged: MIT with an X11-style advertising clause.

- **A recovering open no longer rescans the store after a replayed
  transaction** (#521). After replaying one transaction the open
  re-derived every spatial index and rebuilt every count index by
  walking every node: 218 and 1,208 seconds on a store of about
  940,000 claims.
  - *Spatial:* the walk is skipped when the store holds no spatial
    index and no class of its schema, nor `vertex` nor `edge`, has a
    geometry slot or an application method on `node-geometry` or
    `node-geometries`. A store that can hold a geometry is rebuilt as
    before.
  - *Counts:* a commit now plans the pair each count key will hold
    and records the plan in the graph's **count journal**
    (`count-journal.dat`) before a write reaches the heap, then sets
    those pairs. A replay sets the recorded pairs again for the one
    transaction that can be in doubt, counts nothing for older log
    files, and runs a transaction that never reached the store as a
    commit would. This amends ruling R8 of the count index design.
  - *Where the scan stays:* a store with no journal (written by an
    older engine), a plan too large for the record (1 MiB), a graph
    with a peer role, a store on the B+ tree backend, and a machine
    that has booted since the journal was written. The journal's header holds the machine's boot
    identity (Linux's `boot_id`, macOS's boot session); it is trusted
    only within one boot, since a killed process leaves its writes in
    order and a dead operating system does not (#522). A scan that is
    owed is recorded until it completes, so an open interrupted
    during the scan is followed by one that scans.
  Design: `docs/superpowers/specs/2026-12-03-count-replay-design.md`.

- **A transaction file carries its id from the moment it is committed,
  and a commit is faster** (#537). Since 5.0.0 a commit wrote its id
  into its `.txn` file's header after the commit lock, by opening the
  file again through a stream (#422). That cost about 120
  microseconds on a commit of about 550, and it left the header at 0
  in the one file that matters: a process killed inside a commit died
  before the write, so recovery trusted the file name after all. Now:
  - the commit assembles the file's bytes in memory, writes them with
    one `write(2)` before the lock and keeps the descriptor;
  - under the lock, once the id is assigned, one `pwrite(2)` puts it
    in the header just before the rename that commits;
  - so every `<id>.txn` carries its id, a crashed commit's included,
    and recovery's cross-check against the file name covers the files
    it replays.

  A failed write of the id fails the commit before it commits.
  `transaction-file-patch-error` is therefore no longer signalled; it
  stays exported so a handler that names it still loads. Recovery
  still accepts a header of 0, which a file left by a crash under an
  older release has. The temp file is created with mode 0640, as the
  store's other files are.

  Measured against the released code, interleaved on one machine:
  `commit-multigraph-n1` 776 us to 608, `commit-per-op-Ntxn` 1,360/s
  to 1,644, `clock-commit-local` 756 us to 604. With one extra call
  under the lock, commits from 16 and 64 threads on one graph are
  unchanged on CCL, ECL and SBCL (`docs/perf-baselines.md`). Design:
  `docs/superpowers/specs/2026-12-04-txn-id-at-commit-design.md`.

- **A count rebuild reads each node once** (#538). Where a recovery
  cannot believe the count journal it rebuilds the count maps by
  scan (the cases are in the entry above), and so does the first
  count read after a re-applied write. The rebuild walked an owner
  class once for each declaration and searched the on-disk map twice
  for each node and key prefix: 1,208 seconds on a store of about
  940,000 claims. Now:
  - each root owner class is walked once, and a node feeds every
    declaration of its class, by the rule a commit counts by;
  - the counts are tallied in memory and each map is written once, a
    skip list greatest key first with no search
    (`push-first-in-fresh-skip-list`);
  - `graph-db::*count-tally-limit*`, 2,000,000 keys by default and
    about 280 bytes a key on SBCL, bounds the tally: past it the keys
    are written to the maps and the build goes on, slower and as
    correct.

  The same store rebuilds in 301 seconds with every one of its
  1,876,439 entries unchanged, so a recovery that scans takes about
  six minutes where it took 25. What remains is the cost of reading
  a node (#539). Internal: `%build-count-index-for-spec` is replaced
  by `%build-count-indexes`. Design:
  `docs/superpowers/specs/2026-12-04-count-recount-design.md`.

- **A sequenced rule's `not` over a claim cuts the conclusion's
  period around the blocker** (#509). The conclusion no longer
  disappears whole when a blocker appears. It comes back whole when
  the blocker is retracted if the body tests `claim-current` inside
  the `not`. Unsupported claim-reading negations stay unsequenced
  with the reason `"<goal> is a not over more than one claim goal and
  its tests"`. Cutting uses `extent-difference` and requires
  cl-temporal-extent 0.5.0 or later.

- **A derived claim of a temporal family is no longer retracted when
  its period ends** (#509). A loss threshold now bounds the claim's
  validity end instead of retracting it at the flip instant: the run
  stays current, with a closed end, and `claim-current/1` on it means
  the rule still concludes that period. A plain full pass no longer
  re-derives closed history; it reads the present and reconciles only
  the base tuples whose "holds now" changed, while `:history t` reads
  all time. A reader that used `claim-current` to mean "holds now"
  says `claim-valid-now` instead; this is the one change an existing
  consumer must act on.

- **`open-graph` no longer collects the on-disk heap at every open**
  (#510). `gc-heap` walks every vertex and edge of a store, twice, and
  `:gc-heap-p` defaulted to true: a store of 940,000 claims took 463
  seconds to open, 428 of them in the collection, and 19 without it.
  The default is now `:recovery`: the heap is collected only on an
  open that recovers transactions, where a crashed commit can have
  leaked space. `:gc-heap-p t` collects at every open as before, and
  `nil` never does. Space leaked by a crash that left no transaction
  file is not reclaimed until an open or a `gc-heap` call asks.

- **The heap collection reads each node's stored head** (#511).
  `gc-heap` found the addresses the nodes hold by walking every vertex
  and edge twice and building each as an object of its class. It now
  reads the data pointer and the previous-version pointer from the
  stored heads in one pass of the vertex and edge tables
  (`map-live-node-addresses`, over the new `map-lhash-value-offsets`).
  On a store of about 940,000 claims that part of a collection went
  from 427 seconds to 5, for the same 3,023,500 addresses; the index
  lists (9 seconds) and the allocation table (1 second) are as they
  were. One difference: an edge that is not deleted but has a deleted
  endpoint keeps its data block. The old walk skipped such an edge as
  inactive, and its block was freed while its head still named it.

- **A page of claims valid at an instant no longer pays for closed
  history** (#499). The three-goal text `(claim ...) (claim-current ?c)
  (claim-valid-at ?c T)` no longer walks the relation's closed history:
  fused to `claim-current-valid/10`, it reads the claims still open in
  key order and merges in those closed at or after `T`. Its inferences
  track the rows it returns. Each page still reads every open index
  entry of the relation, without resolving it, much as today's route
  reads every key of the namespace. The same rows answer
  in the same order, and
  `:offset` paging is unchanged; an `:as-of` below the latest epoch, a
  snapshot a commit has passed, a free `T` and a `T` far enough back
  that the closed set is over the cap keep today's cost. A claim that
  closes during the page may be left out of it (accepted,
  `docs/guarded-query.md` "Paging"). `profile-text` measures the route,
  unless a commit lands between its snapshot and the route.
- **The first open after upgrading builds `claim-validity`** (#499). A
  store that holds claims builds the new index once, at its first open
  on this engine, by a scan. A 2.1 GB store took about 173 s more than
  a plain open and grew by about 129 MB; later opens cost what they did
  before. Claim writes and validity closes measured within the bench
  host's noise of their cost without the index (587 and 520 a second,
  against 545 and 471).
- Docs brought back to the code (#503): CLAUDE.md's architecture section
  points at `docs/architecture.md` instead of restating eight layers; the
  manual's graph directory tree, lock passage and reaper sentence; the
  transaction-time design's status; `docs/rules.md`'s sweep wording;
  `docs/codebase-notes.md`'s query names, now package-prefixed so the
  test checks them; stale comments in `graph-db.asd`,
  `transaction-streaming.lisp`, `graph-class.lisp` and the replication
  tests. The slave double-delivery found on the way is #504.

### Fixed

- **A rule run at exactly a claim's last instant hears its end**
  (#535). A validity interval is closed, so at its last instant a
  claim still holds; the scheduler set a timer only for an instant
  strictly after the run's, so that run set none and a production
  over `claim-valid-now` never heard `:lost`. The same held for a
  loss by `instant<=` and for a gain by `instant>`. A run at the
  instant now sets the timer. A nanosecond clock rarely lands there;
  ECL's whole-second clock often does. Found by the 5.2.0 gate.
- **On CCL an out-of-range radius or distance is refused** (#533).
  CCL runs with float traps off, so a float overflow returns an
  infinity instead of signalling; `point-within/3` with a radius too
  large to square answered instead of signalling
  `query-precondition-error`. `point-distance/3` and `point-within/3`
  now refuse an infinite or NaN result as well as a signalled one.
- **On CCL the open end of a claim's validity is one object** (#533).
  `+validity-open+` was a constant list, and CCL gives compiled code
  its own copy of one, so a caller that held the key by identity
  missed. It is a variable now. No stored key changes, and SBCL and
  ECL behave as before.
- **A slave applies a transaction once** (#504). A master registers
  a slave's session before it replays its log to it, so that nothing
  is missed; a transaction committed during that catch-up was then
  sent twice, from the log and from the session's mailbox, and the
  slave applied both. A create applied twice left two entries in the
  type index and was counted twice. The slave now applies a
  transaction only when its id is above the highest it has applied.
  The master sends in id order, so this drops exactly the second
  copies. A slave whose own highest id is above its master's, which a
  master rebuilt from an older state would cause, now drops what it
  used to apply; the handshake does not detect that case.
- **A B+ tree a killed process was writing is rebuilt, not read**
  (#528). The B+ tree backend changes pages in place: a split writes
  two pages and then their parent, a merge a page and then its parent.
  A process killed in between left a tree that was wrong on disk with
  nothing to tell: after a split whose parent was never written, a
  lookup missed every key of the new page, a scan over it never ended,
  and a replayed add put a second copy in. Each insert and remove now
  sets a byte in the tree's header before it changes anything and
  clears it when the change is written; a killed process leaves it
  set. `open-bplus-tree` refuses such a tree
  (`bplus-tree-interrupted-write`), and the index it backs is rebuilt
  from the nodes before the log is replayed: one scan, after an
  unlucky kill, for a unique, ordered, view, spatial or count index.
  The interrupted tree's pages are not reclaimed. A tree left by a
  killed process of an older release carries no mark and cannot be
  told: regenerate such a store's indexes. Making the tree itself
  safe against a kill, with copy-on-write pages, is #529.
- **A recovering open finishes a skip-list splice the kill left
  half-done** (#527). An add links a node level by level and then
  marks it whole; a remove marks it and then unlinks it. A process
  killed in between left, on disk, a node that the next add of its
  key waited on for ever and that a remove could not remove; a
  recovering open whose replay touched that key never returned. The
  replay is the only writer a skip list can have, so under it a node
  met in either state is unlinked as a dead writer's and the
  operation goes on; among live threads nothing changes. A forward
  pointer is now written with one 64-bit store (`set-word`), where a
  kill between its eight byte stores could leave a pointer that was
  neither the old one nor the new. This covers the unique, ordered,
  view, spatial and count indexes on the skip-list backend; the B+
  tree backend's answer is #528.
- **On ECL a recursion past the frame stack ends the query, not the
  image** (#495). ECL takes a frame for every level of a recursive
  clause and holds 2,048 by default; a non-local exit from the overflow
  kills a plain ECL image silently and hangs one with other threads,
  which is what two tests of the main suite did. `select` now extends
  the stack at the overflow, ends the query at its next inference with
  `prolog-resource-error` and puts the limit back. To recurse deeper on
  ECL, raise `ext:frame-stack` and `ext:c-stack` in the thread that
  runs the query (manual, "How deep a recursion may go, and ECL").
  Other implementations are unchanged.
- **A recovering open that replays a delete returns** (#524). The
  open collected the heap before it replayed the log. Over a store
  part-way through a transaction that frees a deleted node's archived
  version; the replay of the delete then chained to the freed block,
  the version chain named itself, and the reaper walked it without
  end, logging the same error. The heap is now collected after the
  replay, and the reaper ends its walk at a version head it cannot
  free. An open with `:gc-heap-p nil` was not affected.

- **On ECL a guarded query no longer takes the image down** (#498).
  ECL's `find-package` reads the package list without its lock and
  faults on a package another thread is deleting. A guarded query
  deleted a scratch package per request and the buffer pool's thread
  looked `GRAPH-DB` up for every buffer it made, so an ECL image that
  ran guarded queries died with a segmentation violation: the rules
  suite in 8 runs of 9. On ECL the scratch package is now emptied,
  renamed and reused, and the buffer pool looks its package up once.
  An ECL program that deletes packages of its own while other threads
  run is still exposed: that defect is ECL's. Other implementations
  are unchanged.
- **A root sidecar names only indexes that are live** (#520). The
  ordered, unique and count sidecars were written at `close-graph`
  alone. An open that reclaimed a retired index (#147) left the file
  naming the freed address, so after an unclean close the next open
  freed that address again, under whatever held the blocks by then:
  another index's nodes were freed while in use and later overwritten.
  A store whose declarations arrive after `open-graph` (`ensure-index`,
  `ensure-unique`, `register-source`) reclaims at every open, and met
  this at its second unclean close. Now the open rewrites the file
  without a record before it frees that record's pages, and the file is
  written when an index is built after open, when the count maps are
  rebuilt, when an open rebuilds for want of a file, and when a first
  write creates a slot's `:index` or `:unique` index. Before, such an
  index's root was lost at an unclean close, and a rebuilt count map's
  file kept naming the map it replaced, stale counters included.

- **A transaction replayed from the log reaches the indexes** (#520).
  `open-graph` replayed the log before it reopened the unique and
  ordered indexes from their root files. The replay applies a write to
  the indexes in the graph's registry, which was still empty, so the
  write went into fresh indexes that the restore then replaced. After
  a clean close and a crash, a transaction that was in the log and not
  yet in the index was in the store and in no ordered index, and its
  unique key was free to be claimed again. The roots are now reopened,
  rebuilt or built before the replay, whose adds are idempotent.

- **`and` is admitted in guarded text, and is the conjunction to write
  under `not`** (#515). The guard listed `and` among the control
  constructs and then refused it as an unregistered functor, because
  its symbol is CL's and nothing registers a functor for it. So the
  documented "no current claim" negation was `(not (if C
  (claim-current ?c)))`, and `if` commits to C's first solution: where
  a tuple holds several claims, a retracted one ahead of a current one
  made the `not` succeed. `(not (and C (claim-current ?c)))` asks
  every claim. `and` takes any number of written-out goals, in rule
  bodies, free text and `aggregate-all`'s goal; a sequenced rule reads
  `(not (and C T ...))` as a blocker, and `standing-query-problems`
  admits it. `if` keeps its meaning; `docs/rules.md` ("Two negations")
  now says to write `and`.

- **`extent-disjointness-violation` prints for a unary claim** (#512).
  Its report passed the object endpoint as two `FORMAT` arguments
  behind `~@[`, so a unary claim's NIL pair shifted every later
  argument and printing the condition signalled `TYPE-ERROR`: a rule
  whose unary head overlapped an existing run failed in `run-rule`
  where it should have answered `:refused`.

- `migrate-graph` carries a device's `pull-cursor.dat` and `push-ack.dat`
  with the other peer sidecars; a migrated device no longer re-pulls the
  hub's whole feed and re-streams every op it authored (#503).
- `retract-claim`'s docstring and the manual said a later assertion of
  a retracted fact re-opens it. Through a family's constructor it does
  not: the constructor signals `unique-constraint-violation`, and
  `reopen-claim` is the way back. Both now say so, and a test pins the
  refusal (#481).
- **A query's first native compile is linear in its goals** (#505).
  `compile-call` wrote the continuation, the code for the rest of the
  body, into each call twice, so the form the Lisp compiler read doubled
  with every goal: the drain that first compiled a forward rule of six
  goals took about 11 s and consed 1.6 GB, and one of eight exhausted a
  4 GB heap. It is now bound once: 0.4 s and 41 MB for six goals, 49 MB
  for eight (`tests/perf/run-bench.sh bench-rule-first-compile`, `linux-xen-1`).
- **The goals after an `if` with an else arm compile once** (#507). The
  `if` compiler macro compiled them into both arms, so each
  `(if Test Then Else)` in a body doubled the rest of it: eight in a row
  took 22 s and 2.7 GB to compile. They now compile into one local
  function both arms continue into, as `or`'s disjuncts do: 0.1 s and
  14 MB (`tests/perf/run-bench.sh bench-if-else-tail`, `linux-xen-1`). A `=` on a
  fresh variable in the test or an arm of such an `if` is now a run-time
  unification, not a compile-time alias; answers are unchanged, and the
  compiled 6-arm bench select runs at 118,200/s where it ran at
  50,376/s.
- **A goal that binds an aliased variable binds what it stands for**
  (#508). After `(= ?a ?b)` on two fresh variables `?a` is compiled as
  `?b`; a functor call, an `or`, an aggregate or a `=` against a
  compound term that could bind `?a` marked only `?a` as bound, so a
  later `=` on `?b` compiled to one more alias and checked nothing:
  `(= ?a ?b) (is ?a (+ 1 2)) (= ?b 5)` answered 5. The binding helpers
  now follow an alias to the variable the code holds.

### Removed

- The unused `txn-log` and `txn-file` graph slots, the

## [5.1.0] - 2026-11-18

### Added

- **Snapshot retention** (#441): `snapshot` takes `:keep`, defaulting
  to the new `*snapshot-keep*` (NIL, every file kept as before); an
  integer N deletes the complete `snap-` files beyond the N newest once
  the new one is in place, and returns them as a second value.
  `close-graph` passes `:snapshot-keep` to the snapshot it takes. A
  truncated or legacy file is neither counted nor deleted, a failed
  write prunes nothing, and `in-progress/` is never touched. Nothing in
  the engine read an older snapshot, yet nothing deleted one: a store
  that closed at every deploy had 68 of them, 21 GB of a 22 GB
  directory.
- **`reopen-claim`** (#396): `retract-claim`'s inverse, exported from
  `graph-db.spacetime`: a fresh open transaction period at `:at`
  (default now) for a retracted claim, the way `register-node` and the
  rules engine re-open one; a current claim is left as it is; joins an
  ambient transaction. `:at` may not precede the retraction, and a
  retract and a reopen of a committed current claim in one transaction
  are refused by the extent's transition rule.
- **`claims-by-relation`** (#448): the exported reader of the
  `(relation)` index every claim family has carried since #350, the twin
  of `claims-by-producer`: both arities, retracted claims included, the
  same `:as-of` / `:as-of-epoch` resolution and `:limit` / `:offset`
  with the truncated flag. "Every claim with relation R" cost a walk of
  every endpoint before; it costs the matching claims now.

### Changed

- **The build fails on a full warning** (#439):
  `tests/check-build-warnings.sh` compiles the systems from a clean
  FASL cache in a fresh image and exits non-zero on any `WARNING` from
  this tree that is not a style warning; CI runs it before the suites.
  The three it found, `*transaction*`, `*snapshot-reads-p*` and
  `+spatial-insert-max-cells+`, each read by a file compiled before the
  file that defined it, are defined in `globals.lisp` now. None was a
  `let` binding, so nothing behaved differently; the next one would be
  caught before it could.
- **An adjacency read checks its near endpoint once** (#373).
  `map-edges` keyed on a vertex, or on an endpoint pair, checked both
  endpoints of every edge it emitted through `active-edge-p`, though
  the keyed endpoint is the same for the whole call; it is checked
  once now and passed as `:known-live`, so each emitted edge costs one
  endpoint lookup, and a dead keyed vertex walks nothing. What is
  emitted does not change. On `bench-claim-linking` the difference is
  within noise (`docs/perf-baselines.md`): the lookup saved was a warm
  cache hit.
- **`not` over a lost derivation is documented and pinned** (#479).
  A retracted claim stays on record, so a plain `not` over a relation
  that rules derive stays blocked after the derivation is lost, and
  `run-rules` agrees. `docs/rules.md` "Two negations" now says so and
  gives the current-only idiom, `(not (if (claim ...) (claim-current
  ?r)))`; three tests pin both forms under `:commit` and `:drain
  :caller`, and that `standing-query-problems` admits both without a
  reason, which is the call recorded there. No engine change.
- **`graph-db/core` no longer depends on cl-json** (#462), nor,
  through it, does `graph-db/replication`. `graph-db/query` (the
  pattern DSL) and `graph-db` (`rest.lisp`) declare it now, and
  `graph-db/gui` already did, so a consumer of `graph-db`,
  `graph-db/query` or `graph-db/gui` loads it as before.

### Removed

- **The `cl-fad` and `trivial-shell` dependencies** (#461). The core
  lists and walks directories with UIOP, which ships with ASDF, so
  `graph-db/core` has one dependency fewer. `find-newest-snapshot`
  (`replay`'s `txn-dir`) takes the directory with or without a trailing
  slash, as it did under cl-fad. `rest.lisp` and `visualize` run their
  programs with UIOP. `visualize :render` hands Graphviz the paths as
  arguments, so a path containing a space, a quote or a `;` now renders.

### Fixed

- **`map-index-prefixes` checks its arity and `:start` before reading**
  (#359): a bad `:arity`, or a `:start` longer than it, on a declared
  index with no entries answered NIL and signalled only once an entry
  existed; both signal `query-precondition-error` now, from the slot
  designator alone. The walk's tests run on the B+ tree backend and on
  a memory graph as well as the heap skip-list; its docstrings say that
  prefixes are the stored, canonicalized components, that `:start` is
  canonicalized the same way, and that K prefixes cost K+1 seeks.

- **A memory graph re-grids a spatial index whose declared precision
  changed** (#66): `open-memory-graph` compares each restored index's
  persisted precision with its slot's `:spatial-precision` and, when one
  differs, runs the lazy-aware spatial rebuild of #65, which materializes
  only the geometry-bearing classes' nodes. The on-disk backend has done
  this since 3.0.0; a memory index reopened at its persisted precision and
  over-covered at the old grid, correct but slower. Lazy and eager opens
  alike.

- **Time travel follow-ups** (#356): `latest-epoch` signals
  `as-of-refused :no-version-history` for a graph with no transaction
  manager or a memory graph, where it signalled `unbound-slot` or
  answered an epoch `with-as-of` then refused; `create-transaction`'s
  start-epoch guard runs before a sequence number is consumed and
  signals `as-of-refused :future-epoch`. `:if-reaped :skip` is pinned
  on every per-call read path (`lookup-vertex`, `lookup-edge`,
  `map-vertices`, `select :as-of`), an absence does not count as a
  skip, and the counter counts reads, not nodes, as the doc says.
  `docs/time-travel.md` names the peer-purge bound.

- **Count-index follow-ups** (#363): `make-graph` installs the
  declared count maps as `open-graph` does, so a store created
  in-session no longer marks them stale at its first commit and pays a
  full scan at its first count query. The four canonicalise loops of
  the secondary and count indexes are one helper. Tests cover
  `map-count-index` on the B+ tree backend and a memory graph, a
  prefix of exactly `:depth` components, a depth-2 listing with no
  prefix, and `:canonicalize` on a count index against the
  case-sensitive secondary index on the same owner; `def-count-index`'s
  docstring says a changed canonicalizer across a close is not detected
  at open, unlike a changed `:current-p`.

### Security

- **A REST login no longer hands the password to `/bin/sh`** (#461).
  `auth-rest-user` spliced the request's password into an
  `openssl passwd` command line and ran it through the shell before any
  comparison, so anyone who knew one username could run commands as the
  server's user by putting a `;` in the password, on all 13
  `with-rest-auth` routes. openssl now runs from an argument list with
  the password on stdin, and so does `htpasswd -i` for `add-rest-user`;
  the password is no longer on a command line, where `ps` showed it. The
  login no longer logs both hashes at warn level on every attempt. It
  compares them exactly (`equalp` ignored case) and in constant time,
  and refuses a missing password, which used to be hashed as the string
  `"NIL"`. An entry it cannot check (bcrypt, `$6$rounds=`) is a refusal,
  not an error. `add-rest-user` now needs htpasswd from httpd 2.4, and
  signals an error when htpasswd fails or when the username or password
  would corrupt the file. Passwords still travel as request parameters.
  On ECL, where `launch-program` hands back one two-way stream for both
  directions and no stderr stream, the child's stdin half is closed
  explicitly, or `openssl passwd -stdin` never answered and every login
  hung (#497, found by the 5.1.0 gate).

## [5.0.0] - 2026-11-17

A **MAJOR** release: the spatial contract and two
storage formats (#60).

### Added

- **The touched-at index** (#392): every claim family carries an
  ordered index on its transaction extent, keyed by the instant the
  record last changed (`extent-sexp-touched-key`: the retraction when
  closed, else the recording), maintained by the general index's own
  update path at creation, `retract-claim` and a re-open.
  `claims-touched-after` reads it from a cursor in ascending touched
  order, both arities, retracted claims included, with
  `:limit`/`:offset`; `claim-touched-at` is the instant itself. In
  Prolog, `claim-touched-after/4` generates over every store in scope,
  merged into one ascending sequence, every family when none is named;
  the compiler fuses the change feed's existing text --
  `(claim ...) (claim-touched-at ?c ?t) (instant> ?t cursor)`, or the
  pair alone -- into it, so no reader changes a line; the pair alone,
  which answered nothing before, now generates. The fused feed
  answers in touched order rather than key order (`docs/rules.md`,
  "Solution order"); `*clause-body-rewriters*` now promises the
  solutions, and the order only where a rewriter's documentation says
  so. `compile-rule` refuses the functor in a rule body and a
  `claim-touched-at` goal no premise binds; standing text may not name
  it. On the bench the claim-first feed over 20,000 claims with the
  cursor past 95 % of them went from 5.98 s to 0.047 s for its 1,000
  rows (`docs/perf-baselines.md`).
- **The compiled query cache** (#376): `run-query-goals` canonicalises
  a query's shape (variables renamed, string, number and character
  literals lifted into a run-time vector) and keeps a bounded,
  thread-safe per-image cache of compiled `select` functions keyed on
  the shape and a functor generation; a shape runs interpreted on its
  first sight and compiled from its second. Limits, offsets, budgets
  and the callback are read at run time, so one entry serves every
  call. The generation moves on `<-`, `reset-functor`, `table-functor`,
  `untable-functor`, the deletion of a functor with clauses and an edge
  type's install. `clear-query-cache`, `query-cache-stats`,
  `*compiled-query-cache-size*` and `*compile-query-after*` are
  exported; `run-perf-only` runs one perf case under `run-perf`'s
  bindings. The guarded runner, the JSON DSL and `graph-db/rules`'
  `%solutions` all go through it.
- **`aggregate-all/3`, `reachable/3`, `k-hop/4`** (#123): `aggregate-all`
  with `count`, `(sum ?e)`, `(min ?e)`, `(max ?e)`, `(bag ?t)`,
  `(set ?t)` and the witness forms `(min ?e ?w)`, `(max ?e ?w)` over a
  goal's solutions; a written-out goal compiles inline and is admitted
  in guarded query text and rule bodies by position (a literal spec, a
  static goal), a goal or spec in a variable runs through the runtime
  functor like `findall`. `reachable/3` is the engine's tabled closure
  over one edge type from a bound start (one table per query and
  start; an unbound start or type is an instantiation error); `k-hop/4`
  the distinct vertices at distance exactly K. On the bench the
  three-hop query went from 1,064/s as a chain of edge goals to
  33,333/s as `k-hop`; `shortest-path/4` (`graph-db/algorithms`,
  unchanged) measured at 961/s beside a Lisp BFS. The internal `%unfloor`
  and `%aggregate-step` compiler macros are excluded from free text;
  `explain-goals` explains an aggregate's goal one level in;
  `tests/rules/run-test.sh` loads its own checkout.
- **Tabled predicates: `table-functor`, `untable-functor`,
  `functor-tabled-p`** (#122): a declared user functor's calls are
  memoised per query in variant tables and evaluated to a fixpoint by
  recursive component, so a recursive `select` terminates on a cyclic
  graph with the complete answer set (the 200-node ring bench: control
  stack exhausted before, 200 solutions in 0.44 s after). `not`,
  `forall`, `if` with an else arm, `findall`, `bagof` and `setof` over
  an incomplete table of the predicate's own component signal
  `prolog-unstratified-error`, which `catch/3` declines. A new `:table`
  port, printed by `trace-prolog`, says whether a call led, followed,
  consumed or was answered from a complete table; `explain-goals`
  marks a tabled functor and `profile-goals` counts the events.
  `deref-copy` now follows a bound variable instead of copying it as a
  fresh one (its one caller pre-dereferenced).
- **`profile-goals`, `explain-text`, `profile-text`** (#124):
  `profile-goals` runs a query under the port hook and reports, per
  functor, its call, exit, redo, fail and clause counts and the time
  from its calls to its fails, with a tripped budget returned beside
  the rows; the two text entries in `graph-db.query` explain or profile
  guarded query text under the guard's refusals and budgets.
- **`claim/7`'s route is one function and `explain-goals` names it**
  (#124): `%claim-route` decides the route the goal takes in the
  documented order and `explain-goals` reports the same words for a
  `claim/7` or `claim-after/9` goal, so a query's route is confirmable
  before it runs.
- **`explain-goals`** (#124): one row per goal of a query, without
  running it, naming the functor it resolves to, which arguments are
  bound there, and the access path it takes, from a registry
  (`register-access-path`) the type, slot, edge, ordered-index, unique
  and spatial predicates fill; an asserted functor reports how many of
  its clauses the first-argument index leaves; a path decided by a
  value only known at run time says so; a cost-unbounded functor is
  flagged.
- **A 4-port trace hook** (#124). `*prolog-port-hook*`, when bound,
  is called at the call, exit, redo and fail of every goal call and
  every dynamic meta-call, and at a clause event when a dispatcher
  tries a candidate; the depth it is given nests a callee's goals and
  keeps the goals after a solved goal as its siblings, and a cut or a
  budget error fires the fails it abandons. An untraced call costs
  what it did: the check sits where the old `*prolog-trace*` print
  sat. `with-prolog-ports` and `call-with-prolog-ports` bind the hook
  for one extent.
- **First-argument clause indexing** (#121). A call with a bound first
  argument tries only the asserted clauses whose first head argument
  can unify with it, keyed as a superset of `prolog-equal`: 1 and 1.0
  share a key, a string and a keyword share one case-insensitively,
  every cons shares one, and a node or other opaque value reaches only
  the variable-headed clauses. Solution order is unchanged.
  `*clause-indexing*` nil turns it off, for a `prolog-equal`
  specialisation that widens equality among symbols, strings, numbers
  or characters.
- **The Prolog bench** (#45): `tests/perf/prolog-bench.lisp`, five cases,
  one per performance unit of the 5.0 scope, and
  `tests/perf/run-bench.sh` to run one bench alone.
- **`retire-rule`** (#477) withdraws what a stored rule or stored
  production concluded. In one transaction the record leaves scope, a
  rule disabled and a production deleted, and every current claim and
  `derived-from` record of its producer is retracted, never deleted; a
  forward store cascades from the commit as from any lost premise, the
  retired production's own action hears no `:lost`, and `run-rules` is
  quiet after. The report's outcome is `:retired`, `swept` the claims
  and the new `rule-report-records` the records.
- **A rule or production body may read a family wide** (#469):
  `(claim ?p fam "ns" ?k ?r ?ons ?ok)`, the relation free under a
  literal family and namespace, compiles and is touched by a claim of
  any relation of that family. Production `writes` may name a write's
  family as `("family" "relation")`, and must beside such a read.
- **`enable-forward-rules graph :on-failure fn`** (#468): `fn` of
  `(name tag text condition)` is called once for everything that lands
  on the status's failures, outside the step's transactions, the opt-in's
  own `run-rules` refusals included; `rule-report-condition` carries the
  caught condition on any report, which tells a cost-unbounded goal from
  a budget overrun.
- **`enable-forward-rules graph :drain :caller :on-queue fn`** (#467):
  the commit hook only queues and the application calls `forward-step`
  on a thread of its own, told by `fn` outside every lock whenever a
  delta is queued; `forward-rules-status` reports `:drain`. The default
  `:commit` is unchanged.
- **`standing-query-problems`** (#470) says whether a production over a
  body delivers exactly its query's rows, commit by commit, or why not,
  goal by goal; `*standing-query-functor-classes*` classifies every
  registered functor, and the rules suite requires an entry for each.
  The design's standing-query equivalence test now compares rows, not
  instantiation keys, over a join, a `not`, a comparison, a standing
  filter and a family-wide read, through retractions, deletions and a
  slot update.
- **The screened reader is exported** (#366): `scan-query-text`,
  `call-with-screened-forms`, `with-screened-forms`.
- **`run-guarded-goals`** (#383): `run-guarded-prolog`'s run half,
  exported, for a caller that kept `guard-query-text`'s goals; the doc
  no longer calls `run-query-goals` exported.


- **Forward evaluation of rules** (#456, design
  `docs/superpowers/specs/2026-11-04-forward-rules-design.md`). A
  store that calls `enable-forward-rules` derives at commit: each
  committed transaction's claim writes become a weighted delta, the
  strata that read what changed run from it through the fixpoint
  machinery, and nothing calls `run-rules`. `claim-absent/7` answers
  the determined absences (standing `:searched-empty` or
  `:determined-empty`) as the second negation beside `not/1`.
  `graph-db:*after-commit-hooks*` is the core seam: functions of the
  committed transaction, called after `with-transaction`'s retry loop
  outside every lock. `now/1` and `instant-offset/3` let a body state
  a threshold against the evaluation instant; a forward-enabled store
  schedules its own re-evaluation at the flip instant. The `graph-db`
  package now shadows `now`, so the guard resolves the functor rather
  than local-time's. `def-production` and the stored `production`
  record add OPS5-style productions on the same machinery: a matching
  body derives a durable `firing` claim keyed by the premises'
  identities and the action runs from a salience-ordered agenda.
  `def-rules-schema` now also declares the `production` record and
  the `firing` family.

- **`claim-after/9`** (#451): `claim/7` with strict lower bounds on the
  subject and object keys, tested with `>/2`'s own predicate as a filter
  on every route and as a skip on the namespace route; a `nil` or
  unbound bound admits every row. The compiler writes it for a `claim/7`
  followed at once by a `>` on its key; it may be written by hand, and
  a rule body is refused it (`compile-rule`). The engine hook is
  `*clause-body-rewriters*`, functions a subsystem registers to rewrite
  a clause body before it compiles.
- `node-geometries` (every `(slot . geometry)` a node occupies) and
  `node-slot-geometry`; an application `node-geometry` method stays the
  authority for its class and, on a single-slot class, may
  `call-next-method`; on a multi-slot class the default signals under
  `:error`, on the write path too.
- Prolog `find-within/4`, `find-intersects/4`, `find-near/6` and
  `find-nearest/6`, the slot in third position; the old arities remain
  and resolve unnamed.

**Re-check list for a consumer's port** (do these before setting the
policy back to `:error`):

1. Every spatial call site on a class with several geometry slots names
   its `:slot`, in Lisp and in Prolog.
2. Every `node-geometry` method written only to choose between indexed
   slots is deleted; the slot name on the query replaces it. One of the
   shape `(or (slot-value n 'outline) (call-next-method))` now signals on
   a multi-slot class: rewrite it to return its geometry and slot,
   `(values geometry 'outline)`, or delete it.
3. Every registration source on a multi-slot registry says which geometry
   it registers against (`:registry-slot`) and, when the source itself has
   several, which one it registers (`:geometry-fn`).
4. Schema tests that called `audit-spatial-slots` are dropped.
5. Reopen each store once with time for the re-derivation; a large graph
   rebuilds every spatial index at that open.

### Changed

- **The examples and the manual reach the engine units:**
  `examples/example.lisp` walks asserted clauses, `table-functor`,
  `aggregate-all/3`, `reachable/3`, `k-hop/4` and `explain-goals`;
  `examples/example-spacetime.lisp` ends with a stored rule under
  `run-rules` and forward evaluation, a retraction losing its
  derivation, and the change feed read both ways; the manual's
  Chapter 18 documents `claim-touched-at` and
  `claims-touched-after` beside the other readers.

- **`trace-prolog` prints the four ports** (#124), one line per
  call, exit, redo and fail indented by depth, plus the clause a
  dispatcher tries; `(trace-prolog 'name)` traces every arity of one
  functor and `'name/2` one arity, matched by name so a schema
  package's edge functor is named as written. It no longer sets
  `*prolog-trace*`, which stays the compiler's own chatter.
- **`<-` compiles the clause it adds, not the functor** (#121). Each
  asserted clause is its own closure and the functor's function is a
  dispatcher built once, so an assert's compile cost no longer grows
  with the clause count; the cut, the barriers (`once`, `not`, `if`)
  and the top-level queries behave as before, and a clause asserted
  after `set-functor-fn` reinstalls the dispatcher as it always
  recompiled. `*clause-compile-count*` counts clause compiles.
- **`*prolog-max-query-length*` is enforced by the screen** (#366):
  `run-guarded-prolog` and `guard-query-text` refuse an overlong text;
  it was the GUI endpoint's check alone.
- **One home for the row-cap and probe rule** (#328):
  `graph-db:clamp-row-cap` and `graph-db:probe-limit`; the guard's and
  the GUI's private copies are gone, and `run-query-goals` uses the same
  function.
- **A production's instantiation key keeps body position, and its
  firing claim carries the key in the clear** (#471, #466). The key was
  the premises' identity keys sorted, so a self-join's `(a,b)` and
  `(b,a)` were one instantiation and a standing query missed a row. The
  firing claim is now binary, object namespace `instantiation`, object
  key the joined keys. **Firing claims written before this change have
  other keys**: the first `run-rules` or forward step that touches the
  production retracts them and derives the instantiations afresh, and
  no action is called for either, as for any repair. A match's
  `:bindings` now carries every body variable in first-appearance order
  with each premise bound to its own variable, a body may name any
  variable, the premise-count refusals say what they measure, and
  `match-row` and `find-production` are exported.
- **A forward rules step reads what it touches, not the touched rule's
  whole derivation** (#457). The forward and targeted paths resolve
  each identity they derive through the subject-relation index and
  read provenance per touched derived claim; `run-rules` and the full
  path still read the producer. `forward-rules-status` gains
  `:last-step-elapsed`, and `bench-forward-step-reads` in the perf
  suite reports a one-claim step's time against two derived-set sizes.
- **`run-rules` retracts a derivation it no longer derives instead of
  deleting it** (#456, D4 of the forward-rules design). The swept
  claim and its `derived-from` records stay on record with their
  transaction period closed, so provenance stays readable; an identity
  derived again whose claim is retracted -- by a sweep or by hand --
  is re-opened in place rather than left retracted. `rule-report-swept`
  counts the retractions.
- **A `.txn` file's header carries its transaction-id** (#422). The id
  is written after the commit lock, so nothing new runs inside it and
  the rename stays the commit point. Recovery cross-checks a nonzero
  header id against the filename and refuses a mismatch with
  `transaction-file-id-mismatch`, so a renamed or misplaced file fails
  `open-graph` instead of replaying under the wrong id. Files written
  by earlier versions, and by a crash between the rename and the patch,
  have header 0 and are accepted as before. If the patch itself fails,
  the commit is already durable and applied; the caller gets
  `transaction-file-patch-error`, whose report says so.
- **Paging a claim namespace by key costs the same at any depth**
  (#451). `(> ?k "last-key")` written immediately after a `claim/7`
  goal with the namespace bound and the key unbound compiles to
  `claim-after/9`, whose namespace route skips the earlier keys before
  reading their claims. On 20,000 keys the last 500-row page through
  `run-guarded-prolog` went from 30 times the first page's cost to
  1.1 times. Existing goal text gets this with no edit; `docs/rules.md`
  "Solution order" lists the shapes that are not fused.
- **A node is indexed under every declared geometry slot, and a spatial
  query names the slot it tests** (#60). `find-nodes-near`,
  `find-nearest-k`, `find-nodes-within` and `find-nodes-intersecting`
  take `:slot`; the distance a near query reports is to that slot's
  geometry, and a scope is subclass-inclusive (a parent scope reaches a
  subclass's own slot by name). A class with one geometry slot behaves as
  before, named or not. An **unnamed query on a class with several
  geometry slots signals `query-precondition-error`**; it never unions
  the slots and never picks one silently.
- **`*spatial-unnamed-slot-policy*`** is the transition switch: `:error`
  (the default) or `:first-declared`, which answers an unnamed query from
  the first declared slot and warns once per class. It exists so a
  consumer can port call site by call site; **it is removed in the next
  major release**, tracked by its own issue.
- **A geometry slot is identified by its declared type** — `geometry`, or
  an `(or null geometry)`-style union naming it — not by the value it
  happens to hold. An untyped `:index t` slot that held geometries was
  spatial by accident; it is a plain secondary index now.
- Under `:first-declared`, a node whose first declared geometry slot is
  `nil` is not found by an unnamed query, where the old write-path rule
  ("the first slot with a value") would have found it under its second
  slot. Name the slot.
- **Sidecar format 6 and memory image v9**: the spatial registry and
  both memory-graph image formats re-derive every index once at the first
  open after upgrading, so a node with two bound geometry slots moves from
  one index into two. Older files are read; nothing is written back in
  the old formats.
- The spacetime `:registration` facet accepts `:registry-slot` and
  `:geometry-fn`, and `register-geometry` takes `:slot`, so a source
  says which of a registry's geometries it registers against and which of
  its own geometries it registers.

### Removed

- `audit-spatial-slots`, `node-geometry-slots-with-values`,
  `*node-geometry-multi-sample-limit*` and the write-path "inert slot"
  warning: there is no inert slot any more.

### Fixed

- **One recompile parses each rule's text once** (#474). Compiling every
  rule in scope guarded every other rule's text per rule compiled, so a
  forward store's recompile after a `production` write was quadratic in
  the rules; the dependency edges are now memoised for the length of one
  recompile, and a test counts the guard calls.
- **A forward step's rounds guard measures a chain of deltas each fed
  by an action from the last** (#472, #475). A steady stream of commits
  from other threads used to trip it and drop the whole queue, losing
  those commits' derivations and firings until a `run-rules`; now each
  queued delta carries a generation, only the delta at the bound is
  dropped, and foreign commits and actions that write without feeding
  their own read never count.
- Refuse malformed ISO duration numbers without invoking the Lisp reader,
  queue commits during forward opt-in, and clarify shutdown, firing history
  and costs; cap compile failures, late-bind production actions, reset
  inference counts, reuse compiled rules, and report match errors (#464).


- **Spatial queries in an image that also loads `graph-db/rules`**
  (#451, found by CI). Since #60 landed, spatial-registry.lisp and
  rules/facts.lisp each defined a `%scope-keys` in the `graph-db`
  package; the later load replaced the spatial one, and every spatial
  finder then failed with "invalid number of arguments: 4". The spatial
  reader is now `%spatial-scope-keys`. An image loading only one of the
  two systems was never affected.
- **The main suite's slow tier on `experiment`** (#453). The v2
  migration test fingerprinted the source store's spatial sidecar, which
  every `close-graph` rewrites and which sidecar format 6 (#60) changed
  for the first time since the fixture was made; red on every push since
  c1411c8, invisible to pull requests, which run the fast tier. The
  fingerprint now excludes the sidecar beside schema.dat and tx/.

## [4.1.0] - 2026-10-31

### Added

- **`tests/load-examples.sh`, and a CI lane that runs it** (#417): each
  loadable example is loaded in a fresh image with a private scratch
  directory, and any unhandled condition fails the run. Both examples
  take their scratch root from `GRAPH_DB_EXAMPLE_ROOT` when set, else
  `/var/tmp/` as before, so two users on one host (a developer and the
  CI runner) never collide. CLAUDE.md's "smoke-tested by loading them in
  a fresh image" now names the gate that exists.

- **Two tests pin that a view added to a graph with data is backfilled**
  (#402): defined against the open graph, or registered while the graph
  is closed and reconciled at the next open. The manual's views chapter
  now says so, and names the one way to get an empty view: a `def-view`
  whose graph name is not the name the graph is open under.

- **`reset-vector-segment`: drop a `:vector-index` slot's segment so the
  next write recreates it at its own dimension** (#365). An emptied
  segment kept its dimension on disk and across a reopen, so re-embedding
  with a model of another width had no supported route. The reset
  refuses with `vector-segment-in-use` while any live node of the owner
  holds a vector, runs under the transaction manager's lock, and closes
  the old segment the #54 way, so a scan in flight finishes first.

- **`unique-lookup`: a public read of unique-index membership, and
  `find-by-unique/4` in Prolog** (#415). The live node holding a value
  under a `:unique` slot or a `def-unique` tuple, or NIL, with the
  canonicalizer applied to the probe and the null-exempt rule kept; a
  subclass resolves to its owner's index; an undeclared slot signals
  `query-precondition-error`. It reads as the transaction will commit
  from day one: a committed holder the transaction wrote is skipped and
  its own live node holding the value is answered at its current slots,
  whether or not the index is built. `examples/example.lisp` shows both
  reads, and a transaction reading its own writes (#408).

- **`tests/run-suite.sh SUITE`: one suite in a fresh image** (#407).
  It binds the system directory and type registry the way `run-tests`
  does, where a bare `fiveam:run!` fails with `SYSTEM-DIRECTORY-REQUIRED`;
  it is fenced to the checkout it lives in, and exits 0, 1 or 2.

- **`docs/codebase-notes.md`: the core idioms and the efficient choice
  for common accesses, with costs** (#407). `codebase-notes-suite`
  fails when a name the note gives stops resolving or a path it gives
  is gone.

- **`DEF-SOURCE`'s `:registry` accepts a list of region classes** (#394):
  a `:registration` facet's `:registry` may now be a class name or a
  non-empty proper list of class names — the scope `REGISTER-GEOMETRY`
  already takes and `REGISTER-NODE` hands it unchanged. `:ALL` is
  refused: a registry must be named.

- **A retraction is visible to a change-feed cursor** (#391):
  `claim-retracted-at/2` binds the transaction extent's end in the
  same 30-character spelling as `claim-recorded-at/2`, NIL as a
  solution while open; `claim-touched-at/2` binds the later of the
  two, so one cursor sees records and retractions alike and the
  periodic full re-read a reader kept only to notice retractions goes
  away. `docs/rules.md` also says beside `claim-valid-at/2` that "held
  now" needs `claim-current/1` as well. An index on the touched-at
  instant, so the cursor goal costs what changed rather than what
  exists, is #392.

- **`claim/7` routes a bound namespace without its key** (#389): the
  keys under the namespace come from the vocabulary index (#350) and
  each key's claims from the subject or object index, in ascending
  key order, so "every claim about namespace N" (with or without a
  relation) is an indexed, budget-preemptible route instead of a
  family walk refused as cost-unbounded. Both endpoint sides.
  `docs/rules.md` "Routes" and "Solution order".

- **The claim extent as facts** (#388): `claim-valid-from/2`,
  `claim-valid-to/2` and `claim-recorded-at/2` bind RFC 3339 UTC
  strings at nanosecond precision (one spelling, so they order
  lexically and cross a wire); an open end answers NIL as a solution.
  `instant</2`, `instant>/2`, `instant<=/2`, `instant>=/2` and
  `instant=/2` compare instants by value in any RFC 3339 spelling.
  `docs/rules.md` says beside `claim-current/1` that it does not mean
  "currently valid".

- **Paging in the guarded runner** (#387): `run-guarded-prolog` takes
  `:offset`, so `:limit`-sized windows page one solution order, and
  the order is documented per `claim/7` route. `</2`, `>/2`, `<=/2`
  and `>=/2` order two strings lexically, so a caller can also page an
  indexed route by bounding the last key seen. Not a snapshot cursor;
  `docs/guarded-query.md` "Paging" has the trade-off.

### Changed

- **`tests/README.md` records the test-writing traps** (#398): a spliced
  body breaks a leading `declare` (wrap it in `locally`), a piped SBCL
  loses the suite's exit status, and ECL's `random` is deterministic per
  process.

- **Ten engine facts moved from a private notes store into the docs**
  (#403): the release flow (`docs/ci.md`, "Cutting a release"); the B+
  tree's standing (manual Chapter 3 and the experiment doc's Verdict);
  the functor rule never to wrap `(funcall cont)` in a handler
  (Chapter 7); type-ids per kind, list-valued supers and the three
  shapes of an alist entry on the peer wire (Chapter 16); the node cache
  keyed by id alone (`lookup-vertex` in the API reference);
  `migrate-graph` as a logical copy of a current-format store
  (Chapters 11 and the docstring); running on ECL and CCL
  (`tests/README.md`); and the reverted 2026-06-04 CCL rw-lock trial
  (`docs/concurrency-scaling-investigation.md`). `docs/ci.md` no longer
  names the runner host.

- **Manual Chapter 5 states the transaction contract in five rules**
  (#401): one `with-transaction` is the atomic unit and nesting does not
  flatten; validation is write-set driven, so phantoms and write skew
  pass unless the parent is written; a transaction reads what it will
  commit, with views and the untyped scans committed-only; a read
  snapshot nests by inheriting and is the consistent read; a committed
  write is durable without a snapshot. `docs/codebase-notes.md` points
  at it.

- **A malformed instant is an error, not an empty answer** (#388):
  `claim-valid-at/2` (and the new instant functors) signal
  `query-precondition-error` -- `prolog-ill-typed-error` through the
  guarded runner -- for a string that does not parse or a non-string,
  where the goal used to fail silently.

- **GUI mountable under a host application's listener** (#384):
  `graph-db.gui:make-gui-app` returns the clack app `start-gui` serves
  (API routes, static tree with the body-size refusal, `index.html` at
  the root) without starting a server, so a host that already runs a
  clack listener in the image mounts it under a prefix with
  `(lack:builder (:mount "/gui" (make-gui-app)) host-app)`. The
  frontend's asset and API URLs are prefix-relative and a slashless
  mount root redirects to the trailing-slash form. `:allow-prolog`
  also accepts a function of the clack request environment, decided
  per request; `:read-only t` refuses the open/close verbs with `403
  read-only` and reports `readOnly` in `/api/capabilities`, which the
  roster reads to drop its verbs. `gui-static-root` is exported.
  `start-gui` gains `:read-only`.

- **Edges under claims** (#367, U1 #369): a claim gains a derived
  `subject-of` / `object-of` edge to each endpoint that resolves in its
  own store, linked in the constructor (same-store sources through the
  index plus the transaction's own creates; anywhere else through the
  caller-resolved `:subject-node` / `:object-node`, verified). New reads
  `claim-endpoints`, `node-claims`, and the Prolog goals `related/3`
  (current) and `claimed/4` (history); conditions `endpoint-link-skipped`
  (warning) and `endpoint-mismatch`. The key slots remain the identity
  and `claims-touching` the complete read; no store format change.
  Cross-store traversal continuation is deferred (#368).
  `docs/superpowers/specs/2026-09-12-edges-under-claims-design.md`.

- **Linking sweep and backfill** (#367, U2 #372): `link-claim-endpoints`
  links every claim whose endpoint now resolves — across stores through
  `resolve-endpoint`, under a snapshot, then one short write
  transaction; idempotent, and serialized per graph; `:since` a commit
  epoch; `:limit` bounds both the work and the scan, and the `more-p`
  return says a claim with a missing edge exists beyond the window, not
  that progress remains — loop while `more-p` *and* `linked` is nonzero.
  Never prunes (`compact-edges` reclaims), never signals (its counts are
  the report); nothing runs on open. `*link-claims-at-write*` (default
  T) lets a bulk load defer linking to the sweep; a caller-given
  `:subject-node` / `:object-node` is still verified under that binding
  — `endpoint-mismatch` still refuses the write — only left unlinked.
  `bench-claim-linking` in the perf suite records the spec's §9 numbers;
  measured at bench scale, write-time linking costs ~60% of claim-write
  throughput and the two-hop edge read is ~2.5× *slower* than the index
  read (suspected per-edge endpoint validation, #373) — details and the
  hypothesis on #372.

- **`claim-endpoint`** (#373): `(claim-endpoint claim role)` reads ONE
  linked endpoint (`:subject` or `:object`) with one adjacency probe;
  `claim-endpoints` is now defined on top of it. A two-hop read that
  wants only the object no longer pays for the subject's edge as well.

- **`register-source`** (#378): the runtime twin of `def-source`'s
  registration — `(register-source class facets &key graph-name)` takes a
  class built with `create-vertex-type` and the seven facets as a plist,
  and does what the macro's expansion does after its `def-vertex`: the
  identity index, the named `source-identity-key` constraint, the
  contract and the namespace registration; idempotent; nothing persisted
  (the consumer replays its own record, as #172 R5 splits it).
  `graph-name` defaults to the class's default store;
  `source-store-unknown` when there is none and none is given.
- **`ensure-index` / `ensure-unique`** (#378): runtime twins of
  `def-index` and `def-unique`, declaring an index or a uniqueness
  constraint from data and building it if the graph is open; the two
  macros now expand to them.

- **`unregister-source`** (#381): the inverse of `register-source` —
  the class leaves its namespace (`resolve-endpoint` stops answering for
  it) and its contract is dropped; idempotent; the class, its index,
  its constraint and its records stay.
- **`:record-p` on `create-vertex-type` / `create-edge-type`** (#381,
  default T), mirroring `ensure-namespace`: NIL writes no manifest TYPE
  row at creation and none when a store later instantiates the type,
  so a consumer that keeps its own record and never runs
  `materialize-schema` leaves no orphan type rows. Re-creating with the
  default records again.

- **Counting index** (#361): `def-count-index` declares a per-prefix
  counter pair `(all . current)` maintained at commit apply, replication
  and purge, persisted through its own sidecar and rebuilt after a
  re-applying apply -- at the next query, at the next open after a
  crash-recovery replay, and at `close-graph` while the maps are still
  stale, so a device that pulls and closes with no count query between
  them never persists under-counted maps; `count-index-lookup` and
  `map-count-index` read it without resolving a node. Every claim family
  now declares three
  (`claim-subject-count`, `claim-object-count`, `claim-relation-count`),
  so `claim-namespaces`, `claim-keys` and `claim-relations` are lookups
  outside an as-of extent (inside one they keep #350's walk). No node
  format change; existing families build the maps on next open.
  `docs/general-index-design.md` §6b.

- **Claim-family vocabulary** (#350): `claim-namespaces`,
  `claim-relations` and `claim-keys` list what a family names, in
  index order, with opt-in counts, `:current`, paging on keys, and the
  open transaction's own writes overlaid; refused on the epoch axes
  (membership is live). Built on two new engine primitives,
  `map-index-prefixes` (a seek-and-skip walk of distinct leading
  prefixes) and `index-count`, and a fifth index every family declares,
  `claim-relation`. No storage format change; existing families build
  the new index on next open. `docs/general-index-design.md` §6a, the
  manual's spacetime chapter.

- **Node-local time travel** (#115, Phase C-3): `with-as-of`, `:as-of`
  on `lookup-vertex`/`lookup-edge`/`map-vertices`/`map-edges` and on
  `select`, `latest-epoch`, `edge-history` and `node-history`. An as-of
  read is a read-only snapshot started at E+1, so it answers the version
  whose commit epoch is the newest at or below E, and membership --
  typed scans, adjacency, the generated functors -- is reconstructed by
  walking index tombstones. A version reaped past `:keep-revisions` is
  reported as `version-reaped-error` (or skipped and counted under
  `:if-reaped :skip`), never substituted; absent is told from reaped by
  the oldest retained revision. Refused with `as-of-refused` for a
  future epoch, inside a read-write transaction, inside a snapshot at
  another epoch, for the untyped scan and on a memory graph. Epochs are
  node-local (#116). No storage format change. `docs/time-travel.md`.

- **`claims-touching`/`claims-by-producer` `:as-of-epoch`** (#347): a
  second resolution axis alongside `:as-of`, answering by *commit
  epoch* rather than by wall clock -- each claim comes back as the
  version live at that commit epoch (inclusive comparison: the version
  whose committing transaction id is newest at or below it), told from
  "created after the epoch" versus reaped past `:keep-revisions` by
  the oldest retained version's `revision`. New export
  `graph-db.spacetime:claim-commit-epoch` reads a version's commit
  epoch off the newly exported `graph-db:commit-epoch`. Epochs compare
  across stores only while they share one `system-clock`; a clockless
  store refuses the axis with `epoch-axis-unavailable`, a
  `query-precondition-error` subtype, while `:as-of` on the same store
  keeps answering. Two bounds, documented rather than fixed: index
  membership is not snapshot-versioned (#345), so a claim deleted
  after the epoch is not returned; and a claim born with an
  already-closed transaction period -- a replicated or restored belief
  retracted upstream -- reads as retracted at every epoch.

- **`graph-db/rules`, claims as Prolog facts** (#304, #330): a new
  subsystem, `:depends-on (:graph-db/spacetime :graph-db/query)`,
  registering seven global Prolog functors -- `claim/7`,
  `claim-current/1`, `claim-valid-at/2`, `claim-producer/2`,
  `claim-standing/2`, `claim-relation/2` and `claim-rule-version/2` --
  so a `select`, or a guarded free-text query, reads claims as facts.
  `claim/7` generates from the subject, subject-relation and object
  indexes and `claim-producer/2` from the producer index; a goal with
  no index route is refused as cost-unbounded under a resource bound
  (#285), which on the guarded surface is always. Namespaces cross as
  strings, a unary claim binds its object pair to NIL, and a family
  name no `def-claim-classes` registered now reports as
  `prolog-ill-typed-error` rather than as an internal fault. CI gains
  a `rules` lane; `docs/rules.md`. The rule record and `run-rule` are
  the next slice (#331).

- **`graph-db/rules`, rules as versioned producers** (#304, #331):
  `def-rules-schema` gives a store the `rule` record (`def-source`,
  identity `:rule`/`name`, one record per name) and the `derivation`
  provenance family; `def-rule` is the in-image escape hatch.
  `compile-rule` reads a rule's head and body through the guard's own
  screen, reader and whitelist (new export
  `graph-db.query:guard-query-text`), checks the head as one `claim/7`
  pattern, moves `claim-producer` generators first, and refuses
  recursion over every rule in scope with the cycle named; a `rule`
  write that does not compile is refused at commit
  (`rule-compile-error`). `run-rule` derives afresh and reconciles the
  result with the rule's previous derivation in one validated
  transaction under the query rails, each derived claim `producer
  rule/<name>`, `rule-version`, `standing :inferred`, its validity the
  intersection of its premises' (`extent-intersection`,
  cl-temporal-extent 0.3.0), one `derived-from` claim per premise; a
  claim kept from the previous derivation follows the current one --
  its `rule-version` and its validity extent both -- and a refusal
  unwinds the whole run, with the `rule-report` naming it.
  `run-rules` runs every enabled rule in dependency order;
  `premises-of` and `dependents-of` read provenance back.
  `docs/rules.md`.

- **`graph-db/rules`, a rule reads a scope of stores and writes its
  own** (#304, #332): `run-rule` and `run-rules` take `:scope`, the
  open stores the body may read -- the rule's own store first, a store
  named twice read once -- and `claim/7`'s indexed routes and family
  walk, and `claim-producer/2`'s generator, answer the union of them,
  still committed state -- a *foreign* store whose schema lacks the
  family contributing nothing rather than refusing, as any store does
  under `claim-producer/2`, while the rule's own store still refuses an
  ill-typed `claim/7` goal as slice 1 had it. The rule writes its own
  store alone. With another store in scope the body is evaluated
  *before* the write transaction, under one composed read snapshot per
  store, because a read-write transaction refuses every read of another
  store (#53); under a shared system clock (#168) those snapshots take
  their epochs from one counter, and the run is not serialised against
  a premise committed after them. A premise from another store is
  recorded in its `derived-from` record's `method` -- the downcased
  store name, `nil` for the rule's own -- and `premises-of` now takes a
  `:scope`, resolving each premise in the store its record names and
  dropping one whose store is out of scope. A Lisp caller can bind
  `graph-db::*claim-scope*` around a raw `select` for the same reads,
  outside a transaction; `run-rule` and `premises-of` refuse a foreign
  scope inside one outright, as an operator error rather than a report.
  `docs/rules.md`.

- **Recursive rules** (#333, Phase 3 unit 1 of #122): a rule may read
  its own head relation. `compile-rule` computes strata (SCCs of the
  relation dependency graph) instead of refusing a cycle, and refuses
  only unstratified negation and an unbound relation; `run-rules`
  runs a recursive stratum to a semi-naive fixpoint -- rounds over the
  previous round's new claims through the internal `rule-delta/2`
  generator, withheld from free text -- and sweeps once at the
  fixpoint. A round's `claim/7` reads exclude the stratum's own
  producers, round 0 included, so the fixpoint recomputes the
  derivation from scratch rather than reading a previous run's own
  output as a premise; what that exclusion removes, an index of the
  run's own derivation so far restores to every recursive goal, not
  only the one the delta feeds. Round 0's delta is seeded with the
  stratum's **base facts** -- every current claim of a stratum relation
  whose producer is none of the stratum's -- so an observed claim of a
  derived relation is a premise like any other rather than invisible to
  a recursive goal, which reads the delta where its body reads the
  relation. The strata order counts a relation read under a `not`, so a
  negating stratum runs after the one deriving what it negates.
  `rule-report` gains `rounds` and `stratum`; `*rules-max-rounds*` caps
  a stratum. Single-store strata are one transaction; cross-store
  strata commit per round.

- **`graph-db/query`, a web-free subsystem for guarded queries** (#322):
  the JSON pattern DSL moves out of the `graph-db` web system and the
  free-text Prolog guard moves out of `graph-db/gui`, both into a
  subsystem depending only on `graph-db/core`, so a consumer wanting a
  bounded query tool no longer pulls in a web stack. The exported
  `run-guarded-prolog` screens, reads, guards and runs free text
  against a graph, returning `(values columns rows truncated-p)` in
  JSON-shaped `:data` form or in-image `:raw` form; see
  `docs/guarded-query.md`. The `/query` and `def-query` REST routes,
  the DSL's only ndjson callers, now set the
  `application/x-ndjson` content type themselves once their query has
  produced its text. The GUI Prolog endpoint now reports `columns` for
  a zero-row answer too, instead of `[]`.

- **A transaction reads its own claim writes** (#324): `claims-touching`
  and `claims-by-producer` overlay the open transaction's write set --
  the commit view validation already uses -- so retract-then-assert on
  one series inside one `with-transaction` no longer re-finds the
  retracted claim as current. `:as-of` still answers committed history
  only.

- **`split-claim-identity-key`** (#321): the inverse of
  `claim-identity-key`, so a consumer that stores keys and resolves
  them later gets producer, subject, relation, object and extent start
  back without re-implementing the escape rule. Arity and temporality
  follow from the field count; a string the encoder cannot have
  produced signals `malformed-claim-identity-key`, including a
  namespace field that is not canonical (`[a-z0-9-]+`), which is
  refused before anything is interned.

- **`validate-transaction`, and `writes` exported** (#320): a consumer
  that stages writes in its own transaction can ask the #301 evaluator
  about them -- `(validate-transaction graph)` over the ambient
  transaction, or `(validate-writes graph (writes tx))` -- and commit or
  roll back on the report, without reaching for an internal symbol.

- **B+ tree cursors stopped consing a page per level and per crossing**
  (#97): `%bpt-read-page` reuses a caller buffer; a descent threads one
  buffer down the internal levels and a leaf crossing reuses the
  crossed-from page. Measured on short scans (the dominant spatial
  pattern): 10.6 → 6.4 KB consed and 13 → 11 µs per 0–3-row scan. The
  remaining consing is the cursor-owned leaf page plus per-probe key
  decodes — the latter stays on the issue.

- **Scan-and-write transactions can opt out of the retry cliff** (#92):
  every node a `map-vertices`/`map-edges` scan visited joined the
  read-set, so a scanning transaction conflicted with any concurrent
  writer touching anything it scanned — measured at a 100%
  fall-back-to-global-lock rate for the scan-and-write ETL shape.
  `:record-reads nil` (explicit at the call site, by design) keeps the
  scan's visits out of the read-set: MVCC snapshot consistency and
  write validation are unchanged, serializability against the scanned
  corpus is knowingly waived. Defaults unchanged. The coarser-fallback
  and attempt-cap options stay open on the issue.

- **`vector-search` takes a `:filter` inside the top-K scan** (#293): a
  bounded query fills k with in-bounds hits instead of post-filtering an
  unbounded top-K below k. The filter sees only the candidate's node id
  — gated before the vector is even read — so the segment's
  no-materialisation property survives. The second return value now
  disambiguates NIL: `:ok`, `:no-such-class`,
  `:not-a-vector-index-slot` (the typo case), or `:no-segment-yet`.

- **The edge-occupancy hint finally has a consumer** (#244): the v5
  untagged-id scan (`resolve-node-graph`, `active-edge-p`,
  `compact-edges`) now tries the stores `edge-type-stores` names FIRST,
  with every other open store still following — pure ordering, so a
  stale or incomplete hint costs lookups, never an answer. Restricting
  disproof to the hinted set would need a completeness marker the hint
  does not carry; noted on the issue.

- **Spatial scope resolution is memoized** (#64): resolving a named
  scope walked `generic-function-methods`/`subtypep` per query — and
  `find-nearest-k` re-walked per widening, up to ~16 times per call.
  The class-derived half (declared-p + index keys) is now memoized,
  invalidated whole on every type (re)definition via
  `*node-type-definition-hooks*`; type tags stay per-query, since they
  depend on per-graph registrations and a stale set would silently drop
  results.

- **GUI stats report allocated bytes, not apparent** (#274): sparse
  mmap stores showed GiB for MiB of data. `onDiskBytes` is now the
  allocated sum (`SEEK_DATA`/`SEEK_HOLE` extent hops in the POSIX
  layer, falling back per file where unsupported); `apparentBytes`
  carries the old number.

- **A withdrawn index's heap pages are reclaimed at the next open**
  (#147): the sidecar reconcile that drops a withdrawn or re-shaped
  declaration's record — secondary and unique alike — now frees the
  structure it is dropping, at the one moment nothing can be mid-read.
  Mid-image withdrawal still defers to that open, deliberately.

- **Cost-unbounded functors are classified engine-side, and a
  resource-bounded `select` refuses them** (#285). `%tick` preempts at
  goal boundaries only, so a functor burning arbitrary time in one
  atomic call (`regex-match/2`'s catastrophic backtracking) runs past
  `:timeout`/`:max-inferences` unaborted. `declare-functor-cost-unbounded`
  classifies such functors; a `select` with either bound in effect
  refuses goals naming one (`prolog-cost-unbounded-error`, instant,
  any nesting) unless `:allow-cost-unbounded t` accepts the uncovered
  bound. The GUI's #279 category now derives from this registry
  (`cost-unbounded-predicate-names`) — single source. The async
  watchdog non-option stays a non-option, documented.

- **`claims-touching`/`claims-by-producer` `:as-of`** (#300, re-targeted
  to the spacetime layer): answer on the transaction axis — each claim
  returned as the version believed at the asked instant, in-place
  updates unwound, retractions honored, composed with `:at`/`:during`
  over the resolved version's validity. The time→version mapping is a
  per-version wall-clock stamp in the claim's own data (`version-stamp`,
  written at every create and save), and `def-claim-classes` now
  declares `:keep-revisions` for the family (default effectively
  unbounded; option to override). A version past the retention window is
  reported as a `reaped-claim`, never silently substituted; a claim
  swept by `delete-claims-by-producer` is invisible to `:as-of`. No
  public argument or result is an epoch.

- **`validate-writes`** (#301, closing the #109 epic's evaluator): run
  the six constraint families over a proposed write set — value, unique,
  cardinality, domain/range, and every subsystem commit validator
  (membership and extent disjointness) — through the commit view,
  without committing. Returns one `validation-report` carrying every
  family's own violation structs tagged with the refused write, plus
  per-family checked and spec counts, so "no violations, N specs
  checked" and "nothing to check" stay distinguishable. A second entry
  to the same collectors `%commit` runs, so the two cannot disagree.

- **`claim-identity-key`** (#303): a claim's identity tuple — producer,
  subject, object for a binary claim, relation, and the canonical extent
  start for a temporal family — as one canonical string, so external
  references name claims by identity instead of node id. Equal tuples
  render `string=` keys; `|`-joined with escaping.
- **`claims-touching` and `claims-by-producer` paginate** (#302):
  `:limit`/`:offset` and a second `truncated` return value (one past the
  cap, like the REST envelope). `claims-touching` also gains
  `:relation`, riding a new `(subject-namespace subject-key relation)`
  index every claim family now declares (`claim-subject-relation`), so a
  one-relation read of a busy endpoint touches only that relation's rows.

- **`graph-db/spacetime` now requires cl-temporal-extent 0.3.0**
  (`extent-intersection`, kraison/cl-temporal-extent#5), which
  `graph-db/rules` uses to intersect a derived claim's premises.

- **Pull requests run the main suite's fast tier** (#340): timing all
  143 children of `graph-db-suite` found three of them -- the
  `system-restore`, `detach` and `type-id-width` suites, which build
  real on-disk stores -- are 71% of its wall clock for 8% of its
  checks. A pull request now runs `graph-db/fast-test`, the same suite
  minus those three (~10 minutes, 92% of the checks); a push to
  `experiment` still runs `graph-db` in full and remains the gate
  promotion waits on. The list is `*slow-suites*` in
  `tests/suite.lisp`, next to the suites rather than in the workflow,
  and `run-tests` refuses a name that is not a child of
  `graph-db-suite` so a rename cannot silently exclude nothing.
  `docs/ci.md` has the numbers and the trade.

- **Read/write statistics are sampled** (#373): `record-graph-read` and
  `record-graph-write` now cost one fixnum increment per call and touch
  the wall clock and the per-second histogram once every
  `+stats-sample+` (64) calls, adding 64 to the current second's bucket.
  Profiling the #372 edge-read bench showed the old per-lookup
  `get-universal-time` plus synchronized-hash update was about half of
  an adjacency read's time and a fifth of an index read's. `graph-stats`
  keeps its shape; totals are exact to within one sample per graph, and
  a graph read fewer than 64 times reports no reads.

- **In-memory id tables hash with a fixnum fold** (#373): the node cache,
  the ve/vev adjacency caches, `make-id-table` (the transaction read set
  and local cache, replication and peer-streaming sets) and `sxhash-node`
  no longer hash a 16-byte id through `%hash`, which folds it into a
  128-bit bignum on every call. A consing-free 62-bit multiply-add fold
  replaces it for those tables only: a cache hit measured 1811 ns → 196
  ns in isolation. `%hash` itself is unchanged, because the on-disk
  linear hash places buckets with it; replacing that is #375 (a
  storage-format change, next major).

- **The query runner interprets instead of compiling** (#373):
  `run-query-goals` — behind `run-guarded-prolog`, the JSON pattern DSL
  and `graph-db/rules` — evaluates the `select` form under SBCL's
  interpreter. A native compile per request cost 18–20 ms and was ~94%
  of a small query; interpreted solving is ~2× slower than compiled,
  so the interpreter wins below ~20 ms of solving, i.e. nearly every
  bounded query. Two-hop `related/3`: ~55 → ~700–1100 queries/s; a
  500-row scan ~30 → ~50/s. SBCL only; other implementations are
  unchanged.

### Fixed

- **tests(spacetime): the retraction test takes its as-of reference
  from the engine's monotonic stamp** (#447). `local-time:now` is a
  whole second on ECL, so the claim could be stamped a nanosecond
  after `then` and the as-of read answered nothing; seen on ECL arm64.

- **GUI: the read-only rail drains the request body before answering**
  (#446). An answer from the dispatcher left the body unread, so the
  close was a TCP reset; a macOS client then saw the reset in place of
  the 403, and `read-only-is-a-dispatch-rail` was flaky on arm64. Linux
  delivers the queued reply before the error and never showed it.

- **Shadow copies read only the data** (#434). `%copy-file-sparse` read
  every apparent byte of a store file to find its holes, ~12 GB per
  fresh store, at 1.8 ms/MB on SBCL and 8.5 ms/MB on CCL; the detach
  and system-restore suites spent about 1.5 h of CCL's main lane there.
  The copy now walks the filesystem's data extents (`SEEK_DATA` /
  `SEEK_HOLE`, `%posix-data-extents` in posix.lisp, shared with
  `%posix-allocated-size`) and falls back to the chunk scan where the
  probe is unsupported. A 1 GiB sparse file with 1 MiB of data copies
  in about 10 ms on both instead of 1.9 s and 8.7 s. Its tests assert
  what every filesystem agrees on, not ext4's run layout: APFS reports
  16 KiB runs and allocates small gaps (#442).

- **`%posix-allocated-size` returns a size** (#438). `SEEK_DATA` past the
  last extent is ENXIO, which the walk mistook for a filesystem without
  the probe and answered NIL, so the GUI's store size fell back to the
  apparent size (gigabytes for a fresh store). ENXIO now ends the walk;
  only EINVAL answers NIL. Its test asserted nothing on NIL; on Linux
  it now requires a number, and checks a dense and an empty file.

- **tests: three CCL arms** (#437). The infinity literal, redefining
  `truename` under CCL's kernel guard, and the sparse-file real-usage
  helper (now the engine's `%posix-allocated-size` outside SBCL/ECL).

- **Sidecar reader counts a torn tail once on CCL** (#436). It noted the
  position before `read`, but CCL's `read` leaves the newline after a
  form where SBCL's eats it, so the recovery's `read-line` consumed an
  empty line and the torn record was counted and warned twice. The
  position is now taken after skipping whitespace.

- **`check-value-constraints` no longer carries a stray `UNCHECKED`
  reference** (#435). Unescaped quotes in its docstring ended it early
  and left the word as a bare symbol in the body; SBCL and ECL dropped
  the unused read, CCL signalled `UNBOUND-VARIABLE` on every audit.

- **tests(detach): the two drain tests no longer join their worker
  twice** (#433). CCL's `join-process` blocks forever on a second join
  of a finished thread (the termination semaphore is consumed by the
  first), so the CCL main lane hung after the four passing checks of
  `detach-drains-in-flight-readers-first`. The cleanup join is now
  guarded by `thread-alive-p`, as every engine caller already is.

- **The #387 string-bound paging test compares its solutions sorted**:
  they arrive in type-index order, which is hash order, and CCL's changed
  with the fixnum-wide fold (#424).

- **CCL: a timed `with-lock` waits instead of signalling** (#432).
  `do-grab-lock-with-timeout` passed `(list lock)` where
  `process-wait-with-timeout` takes the predicate's arguments as
  `&rest`, so `try-lock` got a list and every timed wait, the peer
  writer's `receive-message` first, died with a type error. The first
  full CCL main lane (#118) reached it.

- **GUI roster on CCL: open answers 409 for a dirty store and 404
  location-missing for a vanished one** (#315) instead of
  no-recorded-location for both. CCL file streams are private to the
  thread that opened them; `journal-records` flushes the system clock's
  journal from the request thread, the flush signalled, the roster read
  swallowed it and saw no attach records. The journal is opened with
  `:sharing :lock` on CCL, as the replication log already was.

- **CCL: a writer no longer starves behind back-to-back readers**
  (#118). CCL's native `make-read-write-lock` admits new readers while a
  writer waits, so three segment scanners re-entering the read side kept
  `segment-put` out indefinitely and the main suite never terminated
  there (3.0.0 through 4.0.1). The CCL shim in `utilities.lisp` now
  counts queued writers and gates new readers while one waits, the FIFO
  `rw-lock.lisp` gives the other implementations; a thread already
  holding the lock on either side is not gated. `acquire-write-lock`
  still ignores `:wait-p` on CCL, as before.

- **A float literal with an absurd exponent is refused on the raw query
  text** (#315): SBCL's reader signals on `1e999999` and ECL reads
  infinity, both already refused, but CCL clamps it to the largest float
  and the non-finite screen cannot tell it from a real one, so the GUI
  answered 200. `%screen-exponent-text` runs after the character screen
  and refuses an exponent past 400 outside strings, names and comments,
  with the same "could not be read" message everywhere.

- **The skip-list node cache's get-or-install is atomic on CCL and
  LispWorks too** (#425, #406): `with-sl-cache-lock` was a mutex on ECL
  and a no-op elsewhere, and a CCL `:shared` table only serializes single
  operations, so two threads missing at once still built two objects for
  one node (6 of 300 rounds in the #406 test on CCL). The mutex now
  guards every implementation whose table cannot lock itself.

- **The algorithms distance test compares by value** (#426): CCL hands
  the weights back as doubles, and `equal` on a double and a single is
  false.

- **A `reaped-claim` answers NIL to `claim-current-p` and
  `claim-transaction-extent`** (#429) instead of a no-applicable-method
  error, so a caller that skips the `reaped-claim-p` guard gets the
  documented unknown. The #324 as-of test and the two #391 feed-cursor
  tests take their stamps from `%st-now`, the engine's monotonic clock:
  on a whole-second clock (ECL, #308) `local-time:now` sits at or before
  the stamps the engine moved past it by nanoseconds.

- **`%desired` is declaimed `notinline`** (#430, #428): the rules scope
  test's transaction probe swaps it, and ECL compiled its same-file
  callers past the swap (three ECL failures in
  `the-scope-decides-where-the-body-is-evaluated`).

- **The count-index build and per-node probes fire on ECL** (#428):
  `%count-node` and `%build-count-index-for-spec` are declaimed
  `notinline`, so a test's FDEFINITION swap reaches their same-file
  callers, as `mmap.lisp` already does. Four ECL failures, the counters
  themselves were right.

- **`rebuild-vector-segment` replaces the live segment file with
  rename(2)** (#427). It used `cl:rename-file` over an existing target,
  which ECL and CCL refuse (nine ECL segment tests; the trap #313 fixed in
  the system clock). Now `%posix-rename`, as there.

- **The in-memory id fold is as wide as a fixnum on the running
  implementation** (#424, #425, #373). `%fixnum-hash-bytes` masked to 62
  bits, SBCL's fixnum width; CCL's is 60 and ECL's 61, so on both the fold
  returned bignums for most ids, and a CCL custom-hash table misses a key
  whose code is a bignum. The node cache and the transaction's tables
  missed, a retried transaction read a superseded version (#424), and the
  skip list installed two objects for one node (#425). The mask is now
  `(integer-length most-positive-fixnum)` bits; SBCL's values and its
  consing-free arithmetic are unchanged.

- **Claim namespaces carry a canonical `:check`** (#327).
  `canonical-namespace-p`, exported beside the relation and producer
  predicates, admits a keyword whose name is uppercase `[A-Z0-9-]+`,
  the only spelling the identity key's downcased encoding reads back as
  the same keyword; both namespace slots check it at commit. Stored
  claims are unaffected.

- **The GUI suite's functor tripwire knows spacetime's two functors**
  (#379): `related/3` and `claimed/4` are expected exactly when the
  spacetime package is loaded, so a service image running the suite
  alongside spacetime no longer trips it and the plain image is
  unchanged.

- **`register-node` leaves an unchanged claim alone** (#395). The
  update branch copied and saved the existing claim on every pass, so a
  nightly re-registration minted a new version and commit epoch for
  every subject and an epoch watermark saw everything as changed.
  `%update-registration-claim` returns the claim unsaved when it is
  current and every value this scan would write is already there, and
  re-reads it inside its own transaction before writing, so a
  concurrent registration of one subject is an OCC retry rather than a
  stale copy the commit now refuses (#355).

- **The Prolog engine resolves functors under any `*print-case*` or
  `*print-base*`** (#342). `make-functor-symbol` spelled `NAME/ARITY`
  through `~A`, so a caller with `:downcase` bound minted `claim/7`
  where `CLAIM/7` was registered and every goal evaluated at request
  time (rules, the guarded runner, the query DSL) was refused as an
  unknown functor. The name is now built from `symbol-name` and a
  decimal arity, in `make-functor-symbol` and `new-interned-symbol`
  alike.

- **A view no longer resolves its nodes through `lookup-<class>` by
  name** (#399). `def-view` recorded that symbol and `map-view` called
  it per entry, so an application function of the same name silently
  took the view over and was handed raw ids. `map-view` now reads
  through `lookup-vertex` or `lookup-edge` by the view's class; the
  recorded symbol stays in the persisted view record, inert, so no
  existing view rebuilds. `:include-deleted-p` on `map-view` works as
  documented as a result: the generated helper had hidden deleted nodes
  before the flag could see them.

- **GUI mount: the trailing-slash redirect never names a host, and
  `:read-only` is a dispatch rail** (#386). The 301 for a bare mount
  root was built from the raw request URI, so an absolute-form request
  (`GET http://evil.example/gui`, the shape proxies send) answered
  `Location: http://evil.example/gui/`, an open redirect; the scheme
  and authority are now stripped the way hunchentoot strips them from
  its script name. `:read-only` used to be `with-write-verb` on the two
  management handlers; `%gui-dispatch` now refuses every request that
  is not GET, HEAD or the query and Prolog POSTs with the same
  `403 read-only`, so a mutating route added without the macro is
  refused all the same.

- **A write's base is the version the transaction sees, never the object
  copied** (#355). `copy` and `mark-deleted` registered the object they
  were handed as the update's old node, and the apply archived it over
  the live head: from an as-of result, a history entry or a node read
  before the transaction began (`mark-deleted`'s own idiom), the live
  data block and head leaked, every version in between dropped out of
  the chain and the revision went backwards. `%transaction-pre-image`
  now looks the id up inside the transaction, so every such save is a
  proper new revision (saving a copy of an as-of result restores it) and
  a concurrent commit is an OCC retry. `validate-live-heads` stays as a
  safety net at commit, signalling `stale-revision-error` (now with the
  stale and live revision and epoch) before anything is applied.

- **Skip list: one cached object per address; writers no longer
  livelock** (#406). Two threads missing the node cache for one address
  both built a node object and both installed it, so a splice through
  one left the other's forward pointers stale; a writer walking the
  stale one found the removed node, failed validation (or
  `ok-to-delete-p`) and retried the same walk forever. The cache now
  keeps the first object, and add and remove re-read their
  predecessors' pointers before judging, so a writer heals from any
  stale array. Found and fixed first in vivace-cabinet (3c97bd8).

- **A snapshot no longer depends on the caller's printer or reader
  state** (#354). `write-backup-plist` printed under whatever
  `*print-level*`, `*print-length*`, `*print-base*` and
  `*read-default-float-format*` the caller had bound, so a snapshot
  taken over SWANK by a client with print limits wrote `#` and `...`
  into the recovery file and reported success, and a double-float
  default demoted every double on replay. Writer and reader now run
  under `with-standard-io-syntax`, keeping only the caller's package
  (and the restore readtable on the way in).

- **Vector segments: a rebuild or close cannot unmap a segment a scan
  still holds, and a rebuild never empties the table** (#54).
  `close-vector-segment` takes the segment's write lock, so a scan in
  flight finishes first; `segment-scan`, `segment-get` and
  `segment-score-subset` signal the new `segment-closed` on an object
  closed under them instead of reading unmapped memory, and
  `vector-search` re-fetches the live segment once. `rebuild-vector-
  segment` builds the replacement at a temporary path, renames and
  registers it, then closes the old one. In the test, a search loop
  during rebuilds used to fault the image; it now always answers.

- **B+ tree: an update holds one lock; a cursor crosses leaves by key**
  (#319). `update-in-skip-list` took the write lock twice, for its
  remove and its add, and a concurrent reader found the key absent in
  between (2,591 misses in 5,000 updates in the test); it now holds the
  lock across both. A cursor followed the sibling link copied with its
  page, which a merge could free and a later allocation reuse: it then
  read another part of the tree and skipped keys. It now re-seeks from
  the root past the last key it emitted at every crossing. The audit's
  claim that the tree's read-write lock is not reentrant was wrong: the
  write side re-enters for its holder on every implementation.

- **B+ tree: a full page splits by bytes, not by entry count** (#404).
  Split at the middle entry, a page of small entries could not take
  large ones: the larger half did not fit, the encode returned NIL, the
  write signalled a type error and the new right page leaked. The split
  index is now where the accumulated cell bytes reach half, and both
  halves are checked to encode before either is written.

- **B+ tree: removing a key together with its value matches** (#405).
  The stored value was compared serialized, with `equal`, which never
  matches two octet vectors, so the value-qualified
  `remove-from-skip-list` was a no-op on this backend. The stored value
  is deserialized and compared with the tree's `value-equal`, as the
  skip list compares values. Latent: nothing in the engine calls that
  form on a B+ tree.

- **An index-backed read under a snapshot never answers a node under a
  value its version lacks** (#345). Index membership is released when a
  write is applied, not when the version it indexed is reaped, so a
  read snapshot could find a node under its new value and resolve the
  old version. `index-lookup`, `map-index` and `unique-lookup` now check
  the resolved version against the key. The other half, a node no
  longer found under the value it had at the snapshot, is documented
  (`docs/time-travel.md`) and is phase C-1's versioned membership
  (#113).

- **Index reads on a declared index no commit has built yet see the
  transaction's own writes** (#416). `index-lookup`, `map-index` /
  `index-range`, `index-count` and `map-index-prefixes` returned their
  empty answer before consulting the overlay when the index existed only
  as a declaration, so in a fresh graph the transaction that created the
  first nodes of a class could not find them by an indexed slot. Found by
  the rules suite once spacetime's own overlay went (#411): a second
  `%derive` in one transaction re-made its provenance records and commit
  refused the duplicate. The read now walks a transient index with no
  backing map, so the overlay half runs and the committed half is empty.

- **Spatial and vector-segment queries see the transaction's own
  writes** (#410). Inside `with-transaction`, `find-nodes-within`,
  `find-nodes-intersecting`, `find-nodes-near`, `find-nearest-k` and
  their Prolog functors find a node the transaction created with a
  geometry, find a moved one at its new location only, drop a deleted
  one, and answer a node updated in place once: the index walk skips an
  id the transaction wrote and its own live nodes are tested at their
  current geometry. `vector-search` likewise skips own ids in the scan,
  scores the transaction's own vectors and returns the K best of both;
  `:filter` applies to own hits too, and with no segment built yet own
  hits alone answer `:ok`. Unique-index membership has no public read,
  so #408's committed-only list is down to views and the untyped scans.

- **The count index sees the transaction's own writes, and spacetime's
  hand-rolled overlays are gone** (#411, #358 part 1). Inside
  `with-transaction`, `count-index-lookup` and `map-count-index` answer
  the committed counters plus the apply pass's arithmetic over the
  transaction's writes (`overlay-count-delta`), a name whose count falls
  to 0 dropped and a new one merged in order. With every index read now
  answering as the transaction will commit, spacetime's three second
  implementations of that rule, `%overlay-transaction` under
  `claims-touching` / `claims-by-producer`, `%created-under` under the
  as-of vocabulary walk and `%vocabulary-delta` under the counted one,
  are deleted; cardinality's `%overlay-edge-delta` stays, because the
  commit view's validators read with the overlay off by design. #358
  part 1 is pinned by a test: a committed claim whose identity slot a
  transaction changes is listed and counted under the new name, not the
  old, which the engine's re-derived-key rule (#408) already answered.

- **`index-count` and `map-index-prefixes` see the transaction's own
  writes** (#409). Inside `with-transaction` the count is of the entries
  the transaction will commit (an own create adds one, a moved key
  leaves its old value and arrives under the new, a delete leaves), and
  the prefix walk lists each prefix it will commit once, in index order,
  skipping a prefix whose only rows it deleted or moved away. Same rule
  as #408: the committed walk skips own ids, the overlay supplies the
  own members. The count index's `count-index-lookup` and
  `map-count-index` stay committed-only until #411, where spacetime's
  own delta over them retires in the same step.

- **A short `:end` tuple on `index-range` / `map-index` includes its
  extensions with one bound as it did with two** (#413). On a multi-slot
  index, `:end '("d")` alone dropped the `("d" ...)` rows that
  `:start '("a") :end '("d")` returned: the single-bound path filtered a
  full scan with the bare tuple order, under which a prefix sorts before
  its extensions. `ix-map` now takes one range cursor on every path, the
  index's head or tail sentinel key standing in for a missing bound, so a
  short tuple is a prefix bound at either end whether or not the other is
  given, and a single-bound walk seeks instead of scanning. The
  transaction overlay follows the same bounds.

- **A read inside `with-transaction` sees the transaction's own
  writes** (#408). Lookups, the typed and adjacency `map-vertices` /
  `map-edges`, `edge-exists-p`, `index-lookup`, `map-index` and
  `index-range` return the transaction's creates, saves and deletes on
  top of its snapshot; a moved index key is found under the new value.
  `copy` and `mark-deleted` of a node the transaction already saved chain
  to the committed pre-image. `*read-own-writes*` (default `t`) is bound
  nil under the commit view's validators and `validate-writes`. Still
  committed-only: views (#7), the untyped scans, `index-count`,
  `map-index-prefixes`, spatial and vector membership. A scan inside a
  transaction costs O(pending writes) extra (`docs/perf-baselines.md`).

- **`node-slot-value/3` enumerates, bounded, and fails cleanly on
  ill-typed terms** (#351): an unbound node now enumerates -- a full
  scan of every vertex of every type, one inference charged per vertex
  against `:max-inferences`/`:timeout`, same as `is-a/2`'s
  both-unbound arm -- and an unbound slot lists a bound node's data
  slots. A non-symbol slot term, or a bound non-node value with an
  unbound slot, now fails the goal instead of signalling an uncaught
  `TYPE-ERROR` or `NO-APPLICABLE-METHOD` (a guard-classified 500). A
  string now unifies with a keyword of the same name,
  case-insensitively (a keyword-valued slot has no keyword spelling on
  the guarded surface, so a string stands in for one); `==/2` and
  `setof`/`bagof` share `prolog-equal` with `=/2`, so they see the same
  equality.

- **`graph-db/rules`' refusals now honour `:allow-cost-unbounded`**
  (#334, follow-up to #330): `claim/7`'s family walk and
  `claim-producer/2`'s neither-bound case refuse from their own bodies,
  per goal rather than per functor, and could not see the option until
  `select` began binding `*allow-cost-unbounded*`. Both now read it, so
  a caller who accepts the cost gets the walk under a budget instead of
  a refusal whose own report told them to pass an option that did
  nothing. For `claim-producer/2` the option buys the empty answer, not
  a walk -- that goal has none to buy.

- **`:allow-cost-unbounded` reached nothing at run time** (#334):
  `select` read the option as a literal at macroexpansion and handed it
  straight to the static refusal, so no running code could see it.
  `declare-functor-cost-unbounded` classifies a whole functor, but a
  functor can be cheap or unbounded *per goal* -- cheap with an argument
  bound to an indexed value, unbounded with nothing bound -- and such a
  functor must refuse from its own body, where the caller's escape hatch
  was invisible; the condition's own report told the caller to pass an
  option that could not work. `select` now binds the exported
  `*allow-cost-unbounded*` for the query's dynamic extent, and
  `%refuse-cost-unbounded` reads it, so the static refusal and a
  functor's run-time one answer to one value.

- **`claim-identity-key`'s refusal could not be printed** (#335): the
  signal site passed `:name`, an initarg `unknown-claim-family` does not
  define, so SBCL accepted it silently and left `parent` unbound. The
  condition was of the right type -- `handler-case` and `typep` both
  worked -- and only *reporting* it signalled `unbound-slot`, inside
  whichever handler formatted it. It now passes `:parent`, and a test
  asserts the report rather than only the type; that branch had no test,
  which is how a wrong initarg survived.

- **A goal's head resolved through one shared `*package*` binding**
  (#322, second finding): `make-functor-symbol` now looks up an
  already-registered functor first -- the head's own package, then
  `graph-db`, where CL-inherited heads like `>` are registered -- and
  interns only when neither hits, so a goal list spanning two packages
  (the engine's globals and a schema's edge functors) compiles as one
  query. `<-` definitions are unaffected: `add-clause` passes a new
  `:define t` argument that skips both lookups and interns straight
  into `*package*`, exactly as before.

- **`def-claim-classes` derived its class names in `*package*`** (#323):
  a declaration read from another package minted a second
  `<parent>-binary` there and silently overwrote the family registry,
  orphaning every existing claim of the family. Names now derive in the
  parent symbol's package, and registering a family whose classes
  differ from the registered ones signals `claim-family-conflict`.

## [4.0.1] - 2026-09-02

### Fixed

- **Concurrent node creation could mint DUPLICATE node ids** (#298's
  root cause). `gen-v8-uuid` drew its 110 random bits from shared
  `random-state` objects, and `random` on a shared state is not
  thread-safe — concurrent draws can return identical sequences (590
  duplicate ids in 200,000 concurrent draws, measured). The second node
  of a colliding pair silently swallows the first in the vertex table:
  the lost concurrent inserts CI observed, and real data loss under
  concurrent writers. Id generation now takes a short lock
  (`generate-uuid-name` and `gen-v8-uuid` both), with a regression test
  minting 200k ids across 10 threads.

- **The type-index lost a concurrent insert at first touch of a type-id**
  (#298, second mechanism). `%ti-list`'s lazy cache populate was unguarded off ECL — two
  threads racing the first touch each deserialized their own `index-list`
  handle, a push through the losing handle was serialized over by the
  next push through the winner, and exactly one entry vanished (the
  observed 199-of-200, reproduced locally at ~1%). The populate is now
  double-checked under a per-index cache lock on every implementation;
  cache hits stay lock-free where the table is synchronized.
  A second mechanism with the same shape lived in the skip list (the
  spatial index's backend): mutators validated and spliced against a
  cached node OBJECT's pointer snapshot, and a reader deserializing the
  same address could clobber the cache with a pre-update snapshot — a
  consistent-but-stale view passes validation and the splice orphans a
  newer neighbour. `add-to-skip-list` and `remove-from-skip-list` now
  validate and splice against `get-node-pointer`, a fresh heap read
  under the held stripe locks.

- **The transaction registry raced its own cleanup** (#318).
  `transaction-manager`'s txn-id table was a bare unsynchronized hash
  table, and `cleanup-transaction` / the read-snapshot teardown removed
  entries with no lock held while the commit path traversed it under the
  manager lock — SBCL's concurrency detector caught it once in CI and a
  local loop reproduced it at ~1%. A torn traversal during validation can
  skip a conflicting commit (a lost update — the very anomaly the failing
  regression test guards), and plausibly explains #298's lost concurrent
  inserts. All three registry accessors now take the manager's recursive
  lock and the table is synchronized on every implementation.

## [4.0.0] - 2026-09-02

### Added

- **`examples/`** (#316): `example.lisp` moved here and extended with the
  4.0 index surface (`:unique`, `def-index`/`index-lookup`/`index-range`/
  `map-index`, `:vector-index` + `vector-search`); new
  `example-spacetime.lisp`, a runnable claims walkthrough (Chapter 18);
  `runtime-schema-example.lisp` moved from `docs/`.

- **Temporal claim families** (#296): `(def-claim-classes f :g :temporal t)`
  turns a claim family into a state series. The validity extent's START
  joins both identity tuples (`extent-sexp-start-key`, the start bound as
  fixnums — a timestamp object is never `EQUAL` to its re-read twin and
  nanoseconds-since-epoch is a bignum off SBCL), so "X in state A during
  [a,b]" and "… during [c,d]" are two claims and the daily rewrite of an
  ongoing run is an update of one. Live claims sharing a base tuple must
  have pairwise **disjoint** validity — `extents-disjoint-p`: every
  possible Allen relation is `:before`/`:after`, so `:meets` (closed
  intervals share the boundary instant) and an ambiguous pair are both
  refused — enforced at commit through the commit view with its own
  condition, `extent-disjointness-violation`; `check-extent-disjointness`
  is the audit. A temporal claim must carry an extent (constructor +
  named `:required` constraint). `def-disjoint-membership` holds **per
  instant** for such a family, and `claims-touching` gains `:at instant`
  / `:during extent` validity filters, orthogonal to `:current`. Design:
  `docs/superpowers/specs/2026-09-01-temporal-claim-families-design.md`.

- **CI runs the spacetime, geos, algorithms and gui suites** in addition
  to main/concurrency/ACID (`.github/workflows/test.yml`; docs/ci.md).
  The gap: the lanes were fixed at the three suites that existed when CI
  was set up, while new work landed almost entirely in the optional
  subsystems, so a green check did not cover it. The stress and perf
  suites stay deliberately manual.

- **`(with-transaction (:graph g) …)`** (#175): selects `g`'s transaction
  manager *and* binds `*graph*` to `g` for the body — the multi-store idiom
  in one form, instead of a `let` around `(transaction-manager g)`. Binding
  `*graph*` is deliberate: a body committing to one store while its reads
  default to another is the node-escape class (#53). The `()` and explicit
  manager forms are unchanged; the macro dispatches on the literal keyword,
  so no existing caller changes meaning.

- **Disjointness over vertex types, as a schema lint** (#157 unit 4a).
  `def-disjoint` declares that no node instantiates two of a set of
  classes. Because a node's class is fixed at creation, the answer is
  decided by the class graph alone, so it is checked at `def-disjoint`
  time against every defined node class, again whenever a node type is
  defined later (a new `*node-type-definition-hooks*` list in
  `%install-node-type`, run for source and runtime schema alike), and by
  `check-disjointness` — never on the commit path. A declaration that the
  class graph already contradicts (a class that is a subtype of another in
  the set, or one that inherits from two) is an error at definition, not
  a silent no-op. `:name` is mandatory and is the identity; the set is
  canonicalised so either argument order is one declaration. Sixth
  registry. Claim-asserted membership (4b) is a different feature,
  built separately (see the membership disjointness entry); `def-node-type` / `def-vertex` now agree that the superclass
  list is single-inheritance by convention only.

- **Domain and range constraints on edges** (#156, ontology unit 3).
  `def-domain-range` declares the classes an edge type's endpoints may
  have — `:domain` for `from`, `:range` for `to`, each a class or a list,
  subtypes admitted, a subtype edge inheriting the rule — enforced at
  commit on every create of such an edge. The endpoint is read through
  the commit view, so both endpoints created in the same commit as the
  edge are found in the writes rather than missed in the store, and an
  endpoint deleted in the same commit is absent. A **missing** endpoint
  (`:dangling` — `make-edge` accepts a raw id nothing answers to) and a
  **wrong-typed** one (`:wrong-type`) are distinct reasons, never one
  condition. `check-domain-range-constraints` is the audit pass. Fifth
  schema registry, same identity rule. With `def-cardinality`, this is
  what `def-edge`'s endpoint comments meant.

- **Cardinality constraints on edges** (#155, ontology unit 2).
  `def-cardinality` bounds how many edges of a type a vertex may have —
  `:min` / `:max`, `:direction :out` (edges from it) or `:in` (edges to
  it), subtypes counted as `outgoing-edges` counts them — enforced at
  commit on the vertex's own writes and on every create or delete of such
  an edge. The count is read through the commit view: the store's
  adjacency index overlaid with the transaction's edge writes, so a vertex
  created *with* its edges in one commit is one answer, an edge created
  and deleted in one commit counts zero, and deleting the last edge below
  `:min` is refused. `check-cardinality-constraints` is the audit pass,
  returning `(values violations checked spec-count)`. A pre-existing
  violation blocks the vertex's later unrelated updates, as unit 1's
  `:required` does — audit before declaring. O(degree) per constrained
  vertex per commit. Fourth schema registry, same identity rule as the
  other three (`%spec-identity`).

- **A slot can be declared write-once, or constrained by a named
  transition** (#158, ontology unit 5). `def-value-constraint` gains
  `:write-once t` — settable at creation or while still NIL, never revised,
  never cleared — and `:transition <name>`, a schema function of
  `(old new)` deciding whether a change is legal; write-once is its
  degenerate case. Enforced at commit on every write path, including
  `rest-put-vertex`, which writes raw slots past every accessor guard and
  was the live hole #148 recorded. The evaluator reads the pre-image
  through a **commit view** (`make-commit-view`, `view-old-node`) — the
  transaction's writes overlaid on the store, store-only for the audit
  pass — built once per commit and shared by every constraint family
  (evaluator design note, #109). `check-value-constraints` returns a
  fourth value: how many specs are transitions and therefore could not be
  audited; zero violations over those is not a clean graph. The spacetime
  substrate declares its transaction stamp as `transaction-extent-step`:
  start immutable, end closeable once (#162's retraction), re-openable by
  a later re-assertion — so #148's "known limitation" is closed.

- **Claims can be retracted, and registration retracts the regions a
  subject has left** (#162). `retract-claim` closes a claim's transaction
  period at `:at` — `[recorded, retracted)`, standing `:asserted` — and
  never deletes: the record of what was believed stays, `claim-current-p`
  is NIL for it, and `claims-touching` gains `:current` to filter it. A
  claim predating the transaction-time axis closes as `[unknown, at)`;
  retracting twice is a no-op. `register-node` now retracts the subject's
  current claims (same producer and relation) for every region in neither
  its registrations nor its unmeasured list, and reports the count as a
  **fifth value**; an unmeasured region keeps its claim and an unevaluated
  scan retracts nothing. A subject returning to a region re-opens the
  retracted claim with a fresh stamp rather than duplicating it. Before
  this, a subject that shrank, moved or was corrected left its old
  region's claim standing with its old fraction, reading as live.

- **`register-node` returns its registrations as a fourth value** (#165):
  the `(:region node :fraction double)` list `register-geometry` computed
  and the claims were written from. A caller that needs the regions bound
  by *this* scan — an agreement test against a coded key, say — took them
  by running `register-geometry` a second time over the same geometry
  (two spatial scans and two GEOS refinements per subject), because
  reading them back off the claims would fold in stale ones from an
  earlier extent (#162). Fourth rather than the third the issue sketched:
  #164's `unmeasured` holds the third slot because it is the value a
  caller must not ignore. An unmeasured region appears in neither list.

### Removed

- **`demo/` (social-shopping)** (#317): untouched since 2024-10, predates
  2.0, and cannot load against the 4.0 API — it taught a dead API while
  presenting as example code. `examples/` is the example surface now;
  git history keeps the demo.

- **`assign-transaction-id`** (#173), a generic with no callers whose
  method allocated from the per-store counter — the policy #168 replaced
  with `tm-next-epoch` (the image-level clock, per-store counter as the
  fallback). A plausible-looking dead function that described the *old*
  policy; `tm-next-epoch` is the named extension point.

### Changed

- **The peer type table refuses a type whose class is not loaded** (#200),
  on the scoped auth-ok path, with `peer-type-class-not-loaded-error`
  naming the type and store. `supers` comes from CLOS, so a registered type
  with no class in the hub image shipped an empty field — on the frozen
  wire grammar (#199) indistinguishable from a type that roots at
  vertex/edge, so every device placed it at the root and dropped it from
  its parent's closure. Since #206 the session table is one store's own
  schema, an unloaded class there is that store's deployment fault, and the
  blast radius is its sessions; the unscoped whole-image table stays
  tolerant as before.

- **`make-memory-graph` refuses a location carrying `.dirty`** (#250), with
  `store-not-closed-cleanly-error` before any side effect — the same rule
  disk `make-graph` has had since #246. It used to supersede the marker and
  create over the live or crashed store beneath it. `open-memory-graph` is
  unchanged: an open rebuilds from the journal, so there the marker is
  recovered, not refused.

- **Query bodies no longer intern client-supplied JSON keys** (#284).
  `decode-dsl-json` decodes with string keys and turns only the DSL's own
  vocabulary into keywords; the REST `/query` route and the GUI builder both
  use it. Before, cl-json's default decoder interned every object key it
  met, so an unauthenticated caller could grow the image's `KEYWORD`
  package one bogus field per request. Exported, since a tenant decoding a
  DSL body itself wants the same guard.

- **Query results render `NIL` as JSON `null`, `T` as `true`, and a stored
  object as an object** (#282). `%query-value->json` tested `symbolp`
  before anything mapped `NIL`, so an empty slot came back as the string
  `"NIL"` on both the REST pattern-query surface and the GUI builder, and
  `T` as `"T"`; the GUI's `%json-value` printed a stored alist's pairs as
  Lisp text. Client-visible, hence in a major: a client that special-cased
  the string `"NIL"` sees `null` now.

- **The query DSL resolves names as the engine spells them** (#281).
  `%dsl-keyword` folded every name through `camel-case-to-lisp`, which
  inserts a hyphen before each digit, so a schema with `foo-bar2` or
  `node-3d-point` had GUI-emitted names its own query endpoint refused. A
  lowercase kebab name is now interned verbatim; a name carrying an
  uppercase letter still takes the legacy camelCase fold (`minAge`).

- **Checked query preconditions are a typed condition** (#286).
  `query-precondition-error` (with `query-param-error` as its DSL subclass)
  replaces the bare `SIMPLE-ERROR`s for "no secondary index on X.Y", the
  index-arity mismatch and "not a spatially indexed class". REST answers it
  `400` with the reason on both query surfaces; the GUI's Prolog endpoint
  admits *only* this class (and no-applicable-method) as the client's, so a
  plain `simple-error` from engine code is a `500` again — the residual the
  #279 classifier recorded is closed.

- **`extents-disjoint-p` is cl-temporal-extent's now** (kraison/cl-temporal-extent#1).
  `graph-db/spacetime` drops its copy and re-exports the library's, with
  `extents-intersect-p` beside it; the two rules (`:meets` is not disjoint,
  an ambiguous pair is not disjoint) are unchanged and now live where the
  algebra does. The library floor is declared: `cl-temporal-extent` >= 0.2.0.
  The one behavioural difference is at the edge: the library version takes
  two extents and refuses NIL, so `claims-touching`'s own NIL guard is what
  keeps "a claim with no extent is never excluded" true, as before.

- **`geometry-contains-point-p` stays native by decision** (#99, closing
  the characterised inconsistency 3.0.0 shipped). The even-odd ray-cast is
  the hot predicate behind `find-nodes-within` / `geo-within/3`, ~77x
  cheaper than the GEOS bridge and dependency-free, so it does not gain a
  GEOS `:around`. Its half-open boundary rule — a point on an edge shared
  by two areas is inside exactly one of them — is now documented as the
  contract (docstring; manual, *The point-in-polygon boundary convention*),
  with GEOS's DE-9IM `contains`/`intersects` named as the route for OGC
  boundary semantics. No behaviour change.

- **`snapshot`'s integrity sweep is opt-in** (#119): `:check-data-integrity-p`
  now defaults to `NIL`. The sweep deserializes every node a second time —
  measured on the deployed tenant as the larger half of a snapshot's
  allocation — for a check the snapshot itself does not need, and it ran on
  every routine snapshot including `close-graph`'s. Pass
  `:check-data-integrity-p t` to opt in, or run `check-data-integrity`
  directly; `replay` still verifies restored data by default. Alongside it,
  `backup-literalize` now shares unchanged structure instead of copying
  every cons of every node's data alist — data with no specialized vector
  (the common case) allocates nothing in the printer walk.

- **A GEOS failure on one region no longer refuses the whole registration
  scan** (#164, option 2). `register-geometry` now catches `geos-error`
  around each candidate region's own measurement: that region is dropped
  and named in a **new third value**, `unmeasured` — a list of
  `(:region node :error string)` — while every other region registers and
  `evaluated-p` stays true. `register-node` passes the list through and
  writes no claim for those regions; nothing is ever written at fraction
  0. The whole-scan refusal (`(values nil nil nil)`) remains for no-GEOS
  with an extended subject and for a `geos-error` inside the candidate
  query, where the candidate list itself is unknown. ⚠ **An evaluated
  scan with a non-empty third value is partial** — a caller that keeps
  coverage figures from `evaluated-p` alone now under-counts refusals and
  must read the third value; one that sweeps stale claims against
  `registrations` must exclude the unmeasured regions. Measured
  motivation: 10 unrepresentable pairs in 1.3M cost 1,560 claims across
  ten consecutive days of a series. Option 3 (representing
  `GEOMETRYCOLLECTION`) is split out as #291.

- **A claim's `relation` and `producer` are canonical strings, enforced at
  commit** (#160). Both are components of the `def-unique` identity tuple
  and are compared with `equal`, so `:registered-at`, `"registered-at"`
  and `"Registered-At"` were three *different* claims — a tenant that
  changed spelling would have written a parallel identity space rather
  than updating anything, and nothing signalled. `def-claim-classes` now
  emits a `:check` on each slot: `canonical-relation-p` (non-empty,
  lowercase, `[a-z0-9-]`) and `canonical-producer-p` (the same plus `/`,
  the deployed path-like `"tenant/rule"` convention). Both predicates are
  exported. A keyword or a case/whitespace variant now aborts the
  transaction on every write path, not only through `make-<name>`.
  Measured against the full deployed corpus before enforcing (352,689
  claims, 5 relations, 2 producers — all already canonical), so no
  migration. Engine tests that passed keywords were rewritten.
  Downstream: a tenant whose *tests* pass keywords will start failing at
  commit; its data is unaffected.

### Fixed

- **`%oh-fd-count` no longer resolves `/proc/self/fd` symlinks** (#314):
  ECL/Linux parsed a pipe fd's target (`pipe:[8398]`) as a `pipe:` host
  pathname and errored, failing all seven OPEN-HYGIENE ABORTED-* tests
  (first ECL/Linux execution of that region — #310 masked it before).
  `:resolve-symlinks nil` (`:follow-links nil` on CCL) counts every fd,
  which also lets a leaked socket move the counter (GH #224 M1 caveat
  shrinks). Test-only.

- **ECL/Darwin-arm64: files created through `%POSIX-OPEN` got mode 000**
  (#306). CFFI's ECL backend drops `open(2)`'s variadic MODE on Apple
  arm64 (the same ABI split #218 fixed for SBCL), so the type registry's
  and system clock's files were born unreadable and every graph open in
  the image then failed EACCES. ECL now compiles a direct C `open()`
  call (`ffi:c-inline`) — correct ABI by construction; other
  implementations unchanged. The exact-mode regression test now runs on
  ECL too (its own c-inline `stat`).

- **`%COPY-DIRECTORY-TREE` could truncate the live store to zero bytes**
  (#307). When the directory walk returns truenames but the caller's
  root is unresolved (macOS `/var` → `/private/var`; ECL's walk resolves,
  and any SBCL caller passing an unresolved symlinked location hits the
  same), `ENOUGH-PATHNAME` fell back to absolute paths and the shadow
  copy degenerated into copying every store file onto itself —
  `:supersede` truncating each to 0. Both roots are now truenamed before
  the walk and a non-relative relativization is a hard error, never a
  self-copy. Regression test copies through an explicit symlinked root
  and asserts both directions.

- **The restore planner lost generations under a symlinked root** (#311).
  `%RETIRED-DIRS-FOR` reported scanned generation directories as
  truenames while the `:swap`/`:restore` journal records carry
  caller-form paths, so on ECL/macOS keyed comparisons never matched:
  existing generations planned as `AUTHORED-GENERATION-MISSING`. Scan
  entries are now rebuilt from the caller-form location string.

- **spacetime: same-second assert/retract signalled `INVALID-EXTENT` on
  whole-second clocks** (#308). ECL's `local-time:now` ticks in whole
  seconds (Linux and macOS alike), so closing a transaction extent in
  the same second as its start made a zero-width interval. `%ST-NOW`
  makes the substrate's stamps strictly monotonic per image (ties bump
  1 ns); caller-supplied stamps are untouched.

- **GUI Prolog error taxonomy holds on every implementation** (#309).
  Three ECL-only misclassifications: (1) ECL reads `1e999999` as
  `single-float` infinity instead of signalling, so the query ran and
  died at JSON encoding as a 500 — read forms are now screened for
  non-finite floats and answer the same 400 refusal as an unreadable
  literal. (2) ECL signals a bare `SIMPLE-ERROR` for
  no-applicable-method (deliberately a 500), so ill-typed goals reaching
  the whitelisted read generics answered 500 — `OUTGOING-EDGES`,
  `INCOMING-EDGES` and `INVOKE-GRAPH-VIEW` now define
  `NO-APPLICABLE-METHOD` methods signalling `QUERY-PRECONDITION-ERROR`,
  which the classifier admits portably. Direct Lisp callers of those
  three generics now see `QUERY-PRECONDITION-ERROR` instead of the
  implementation's own condition on an ill-typed call. (3) The
  oversize-body test accepts a client-side stream error mid-send as the
  refusal observed at the transport layer (ECL's client hits EPIPE
  before it can read the 413; the status-code assertion stays pinned on
  SBCL).

- **ECL: an initform-only persistent slot read NIL on the freshly
  created node** (#312). ECL constructs a node's concrete class directly
  (the #47 CHANGE-CLASS-leak workaround), and the caller's DATA alist
  then replaced everything `MAKE-INSTANCE` had initialized — so the
  added-slot initform pass `CHANGE-CLASS` performs on the pooled-buffer
  implementations never ran on the create path. Explicit initargs and
  the reopen path were unaffected (the deserialize path re-applies
  defaults at materialization, which is why the GH #128 tests never saw
  it). `%MAKE-VERTEX`/`%MAKE-EDGE` now run the initform pass by hand on
  ECL (`%APPLY-MISSING-INITFORMS`, through the persistent-slot funnel
  under `*INITIALIZING-NODE*`); on-disk bytes are unchanged and
  identical across implementations. New main-suite regression pins the
  fresh-node direction the reopen tests cannot see.
  (#313), whose over-existing-target behavior is implementation-defined:
  ECL (like CCL) signals "already exists", so every torn-tail recovery
  on ECL died instead of truncating. Now `%POSIX-RENAME` (rename(2):
  atomic, replaces), the engine's established idiom; the stale comment
  claiming ECL's `RENAME-FILE` overwrites is corrected.

- **Test infrastructure portability for the ECL matrix** (#310, #307,
  #167, #313): `%DIRECTORY-FILE-HASHES` shells out to
  `sha256sum`/`shasum` (ironclad's ECL digest path is bignum-slow and
  shadow stores are ~1 GB apparent size); the detach-tests helpers
  truename their roots; `%FILE-REAL-BYTES` gained an ECL `st_blocks`
  branch; and `REHOME-AUTHORED-OP` / `%EDGE-OCCUPANCY-FILE` /
  `PIN-READ-EPOCH` are `notinline` so the suites' fdefinition spies
  observe them on ECL (same-file calls compile to direct C calls
  there).

- **`BYTES` was a derived cache of `DATA` with no invalidation on write**
  (#136). A persistent-slot `setf` updated the node's `DATA` alist and left
  its serialized `BYTES` stale, so every consumer that needed correct bytes
  — `apply-tx-write`, `update-node`, `save-node`, the create-set refresh —
  re-serialized by hand at its own call site, and the next path to forget
  would have logged and replicated stale data invisibly until a restart.
  One invariant now, in one place: every `DATA` mutation marks the node
  stale (`(setf data)`, the in-place branch of `(setf node-slot-value)`,
  `slot-makunbound`), and the `bytes` reader re-derives once on the next
  read; writing `bytes` asserts freshness. The four hand compensations are
  gone. Pinned by tests that read `BYTES` directly after a mutation; the
  slot-read hot path is unchanged (2e6 reads: 847 ms vs 883 ms before —
  `maybe-init-node-data` now reads `bytes` once instead of three times).

- **A refused re-homed op made peer push a poison-pill loop** (#151). When
  the hub's commit refused a device-pushed op — a unique, value,
  cardinality, domain/range or vector-dimension constraint — the error left
  `peer-receive-push` before `PUSH-ACK` advanced, so the device re-streamed
  the same op on every push, refused for the same reason, with every later
  op queued behind it. Deterministic refusals now share one superclass,
  `constraint-violation` (the spacetime disjointness conditions inherit it
  too; the bare vector-dimension `error` became `vector-dimension-violation`),
  and the hub treats one as a **rejection**: recorded durably
  (`rejections.dat`, `get-peer-rejections`), `PUSH-ACK` advances past the
  op, and the ack carries it under `:rejected` so the device records it as
  well and moves on. Anything else is still transient: it propagates and
  the op is retried, as before. New API: `get-peer-rejections`,
  `clear-peer-rejections`, the `peer-rejection` record; `migrate-graph`
  carries `rejections.dat` with the other sidecars (#289).

- **Spatial radius queries missed results across the antimeridian and at
  the poles** (#287). `map-spatial-index-radius` built its longitude span
  at the query latitude and truncated it to `[-180, 180]`, so a window
  crossing the dateline lost its far half and a window touching a pole
  never spanned all longitudes — a query *at* the pole returned nothing.
  Silent, from every surface (GUI builder, REST DSL, `find-near/5`). The
  span is now sized at the band's poleward edge, a band that touches a
  pole covers every longitude, and a span crossing ±180 is scanned as two
  windows sharing one dedup table. The #279 clamp is unchanged: a polar
  query is still a latitude band, not the whole globe. Tests assert against
  `geodesic-distance` ground truth, since the loss was invisible at the
  cell level.

- **`open-lhash` reset the persisted location; `delete-lhash` on a copied
  graph deleted the ORIGINAL's files** (#143). `struct.dat` cl-stores the
  whole lhash struct, `location` included, and `open-lhash` mmapped from
  the passed path but left that slot pointing at wherever the lhash was
  *created*. A `cp -a` rehearsal copy therefore read from the copy and
  deleted through the original — silently, and pointing the wrong way.
  The slot is now reset to the opened location; the invariant is stated in
  both docstrings. Audit: `lhash` was the only cl-stored structure carrying
  a filesystem path, and no engine path calls `delete-lhash` today.

- **`migrate-graph` silently dropped a store's peer-replication sidecars**
  (#289). Snapshot + replay carried nodes only; `lamport.dat`,
  `field-stamps.dat`, `node-origins.dat`, `conflicts.dat` and `applied-ops/`
  were left behind, and the next `open-graph :peer-role` recreated each one
  empty — a reset Lamport clock and an empty applied-op index, visible only
  at the next sync. They are now copied verbatim after the replay (their
  keys are node ids, which survive it) and named in the migration log; a
  non-peer store carries nothing.

- **Type-id seeding tests were red on macOS (the arm64 advisory lane's 11
  failures)**: the fixture compared raw `merge-pathnames` namestrings
  against the seeding report's `truename`'d ones, which diverge wherever
  the scratch root crosses a symlink — macOS's `$TMPDIR` always does
  (`/var/folders` → `/private/var`). Reproduced on Linux via a symlinked
  `TMPDIR`; the fixture now canonicalizes through the same
  `%seeding-location` the engine uses. Engine behaviour was correct.

- **Skip-list mutators could deadlock under concurrency** (#294). The
  optimistic insert locked each level's predecessor bottom-up — deadlock-free
  on per-node locks, but these are *striped* (`mod addr n-locks`), and stripe
  order is not list-position order, so two inserts could take two stripes in
  opposite orders (caught once by SBCL's deadlock detector in CI). Removal
  additionally locked the victim before the preds, and `lock-skip-node`'s
  reentrancy shortcut returned an already-owned stripe without re-grabbing
  while the caller released everything — a double release on stripe
  collision. All mutators now collect their nodes' stripes, dedupe **by
  stripe**, sort, and acquire in ascending stripe order (`%grab-stripes`);
  remove marks and splices atomically under the locks. The new mixed
  add/remove hammer test then exposed two more defects in the same
  structure: **remove freed the node's heap memory immediately**, crashing
  concurrent lock-free walkers that still held its address (H&S traversal
  is only safe because unlinked nodes remain readable stepping stones) —
  frees are now deferred and reclaimed at `close`/`delete`, with a
  snapshot+replay rebuilding clean regardless; and `update-in-skip-list`'s
  grow path called remove+add while holding the node's stripe, a
  self-deadlock under non-reentrant locks — it releases first now.

- **A truncated snapshot can no longer be silently restored** (#127,
  breaking #146's silent data-loss chain). Three layers, each sufficient
  alone: `snapshot` now writes in a `txn-log/in-progress/` subdirectory
  and renames the file up only after completion — same dot-free
  basename, so `rename-file`'s type-merging cannot mangle the final
  name and the historical `txn-log/snap-*` glob keeps working — so an
  interrupted writer leaves no `snap-` file; `backup` writes a format
  header first and a completion trailer last, making every new snapshot
  verifiable; and `find-newest-snapshot` — which picked by
  `file-write-date` alone, so a truncated file won *because* it was
  newest — refuses a header-without-trailer file with
  `snapshot-refused-warning` and falls back to the next newest complete
  one. Legacy trailer-less snapshots (every file in the field) are
  accepted with the same warning's `:legacy` reason, since refusing them
  would break every existing store's replay. The replay reader treats
  the markers as content-free.

- **Opening a graph whose schema file was never loaded now fails
  clearly, and strands nothing** (#144). `schema.dat` persists type
  *metadata* for type-id stability — never CLOS classes — so the schema's
  `def-vertex` / `def-edge` forms must be loaded before `open-graph`. An
  image that hadn't died deep in `gc-heap`'s node sweep with a bare
  `class-not-found-error`, and the stranded `.dirty` turned the next open
  into a recovery prompt for a store that was never corrupt. The reopen
  now pre-flights the restored schema before `.dirty` is written and
  signals `schema-classes-not-loaded`, naming the graph, every missing
  type at once, and the actual cause.

- **A schema withdrawal that matches nothing is now loud** (#152). Every
  `undef-*` macro — index, unique, value-constraint, cardinality,
  domain-range, disjointness — warns `schema-withdrawal-matched-nothing`
  when no declaration matched, with the hint that bites in practice: a
  declaration emitted by a macro has its `:name` interned in *that*
  package, and the same characters read elsewhere are a different symbol.
  Previously the withdrawal returned NIL and nothing else happened, so the
  failure surfaced later as an unrelated test looking wrong. The
  `unregister-*` functions stay silent and boolean for idempotent callers.

- **A refused or retried commit no longer pins the prune floor** (#150).
  `%commit` runs inside `call-with-transaction`'s cleanup form and
  signals — `validation-conflict` on every retry, and each
  pre-durability refusal (unique, value, cardinality, domain/range) — and
  `cleanup-transaction` came *after* it in the same cleanup list, so it
  never ran: the transaction stayed in the manager table as
  `:committing`, `minimum-start-transaction-id` counted it, and committed
  records accumulated behind that floor for the life of the image. Every
  OCC retry leaked one. `cleanup-transaction` is now its own protected
  step. Pre-existing; found by #149's review, and materially more
  reachable now that declarative constraints refuse ordinary writes.

- **Two allocation tests were flaky in the full suite** (#174).
  `sb-ext:get-bytes-consed` is process-wide, so a reaper, replication or
  peer thread allocating inside the measured window was charged to the
  code under test — only ever upward — and `point-in-ring-packed-conses-
  nothing` (2.6× its 64-byte budget once, against a 47 KB regression it
  guards) and `do-geometry-coordinates-zero-allocation` (exactly 0 bytes,
  one window) could fail on a loaded host. Both now take the minimum over
  five rounds, the idiom `node-class-tests` already used.

- **Concurrent registrations of one subject no longer kill the batch**
  (#161). `register-node`'s idempotency lookup runs outside the
  transaction and OCC cannot see a phantom, so two registrations of the
  same subject could both take the insert branch; `def-unique` caught the
  second at commit and the violation propagated — harmless serially, fatal
  to a parallel backfill (one failed subject partway through). The upsert
  now reads that violation as "someone else won": it re-reads and updates
  the winner with this scan's values. A violation whose re-read finds
  nothing is re-signalled. Eight threads registering one subject now all
  succeed against one claim.

- **An overlay of two VALID geometries could answer with a
  `GEOMETRYCOLLECTION`, and `register-geometry` then refused the whole
  subject** (#164). Two polygons that overlap in an *area* and separately
  meet at a point or along an edge intersect in `POLYGON + LINESTRING`.
  The VG `geometry` type has no collection kind, so `wkt->geometry`
  signalled, and `register-geometry`'s `geos-error` handler — which wraps
  the entire region loop — returned `(values nil nil)`. Measured on a
  quiesced copy of deployed data: 10 of 1,312,704 pairs, but because the
  same shapes recur daily it cost **1,560 claims across ten consecutive
  days** of a time series, where a missing claim reads as a definite
  negative rather than as "unknown".

  This is distinct from #163, which was `GEOSMakeValid` answering that way
  for an *invalid* ring. Here nothing is repaired — `%repaired` succeeds
  because there is nothing wrong with either input — and the collection
  arrives one step later, out of `geometry-intersection`.

  **`%geos-overlay` now reduces a collection result to the union of its
  highest-dimension parts**, extending to the overlay path the treatment
  #163 gave the repair path.

  ⚠ **Highest dimension, not "the polygons".** The measure a caller takes
  follows its subject: `spacetime`'s `%measure-fn` uses area for a polygon
  and *length* for a `LINESTRING`. Keeping only areal parts would hand a
  line subject an empty geometry — length 0, read as a mere touch — and
  silently drop a real overlap. The dimension below the top one is the
  boundary contact, and it carries none of the measure.

  ⚠ **Empty is a result here, not a failure**, unlike
  `%geos-repaired->geometry`, which signals when a repair kept no area. An
  overlay legitimately answers "they share nothing", and callers depend on
  reading that as measure 0 (#105). A repair that repaired nothing and an
  intersection that intersected in nothing are different facts.

  The five remaining `GEOSGeomTypes` constants are now defined in
  `geos/geos-ffi.lisp` alongside the three #163 added.

- **Chapter 17 stated two things about multi-store transactions that #168
  had already made false** (#93). It said a cross-graph transaction "would
  need a global ordering across independent counters", and that a
  cross-graph read instant "would need an epoch shared by every transaction
  manager, which is not implemented" — the image-level epoch clock shipped
  in #168 and both claims outlived it. Corrected to say what is actually
  missing: a *durable* prepare record (the prepared temp file is flushed,
  not fsynced, and recovery ignores it by design), a decision record, and
  an in-doubt recovery protocol. The read-instant paragraph now says the
  epoch exists and what is missing is an API applying one chosen epoch to
  every participating store. Chapter 17 also gains **the supported
  multi-store write pattern** — resolve foreign endpoints before opening
  the transaction, write the regenerable store last, make each write
  idempotent on a stable identity tuple, reconcile forward — which the
  manual previously replaced with a bare "that coordination is not
  atomic" warning. Documentation only; no behaviour change.

- **A spatial query's cost was quadratic in a client-supplied radius,
  and independent of the data** (#279). `map-spatial-index-radius`
  turned `radius-m` into a degree span with no clamp, and
  `geohash-covering` — which *walks* a `(1+nlon)x(1+nlat)` grid —
  skipped its `max-cells` budget entirely whenever a `:precision` was
  supplied, which every query path does. `+spatial-query-max-cells+`
  bounded the covering's **answer**, never its **work**. On a
  *five*-node index, `(find-near ?n place 0 0 2e10)` took 24.6 s and
  `4e10` took 99.5 s — firing a 30 s query deadline 69 s late, because
  `%tick` runs at goal boundaries and cannot preempt inside the call.
  Extrapolating the measured 4.05x-per-doubling, a legal literal of
  `1e15` was on the order of millennia.

  Fixed in the engine rather than by withholding the predicate from the
  GUI, because the same path is reached by a `def-query` taking a
  radius parameter and by any `select` over client data — excluding it
  from one surface would have left the defect live everywhere else. The
  radius is now clamped to the planet per axis before it becomes a
  degree span (per axis, so a polar query stays a latitude *band*
  rather than collapsing to the whole globe), and `geohash-covering`
  clamps its box to the globe and lowers an explicitly requested
  precision until the grid fits. Neither can lose a result: no geohash
  cell exists outside the globe, a coarser cell still covers the box
  and callers scan it as a prefix range, and the exact
  `geodesic-distance` refinement still applies the true radius — a
  radius past half the circumference simply means "every node". The
  insert path is provably unaffected: `%bbox-cells` and
  `%geometry-cells` now pass their own `:max-cells`, and the precision
  they already compute fits it, so the new check is a no-op there and
  `spatial-index-remove` still recomputes exactly what
  `spatial-index-insert` wrote. Measured after: 2e10 → 0.025 s, 4e10 →
  0.025 s, 1e15 → 0.027 s, all returning the whole-globe result set.

- **The Prolog editor tab never appeared** (#279).
  `CodeMirror.overlayMode` is *not* part of CM5's `lib/codemirror.js` —
  it is `addon/mode/overlay.js`, which was never vendored. Building the
  `vg-prolog` mode therefore threw during editor construction,
  `enableProlog`'s exception was swallowed into a `console.warn`, and
  the *Builder | Prolog* sub-tab nav — revealed on that function's last
  line — stayed hidden. A GUI started with `:allow-prolog t` looked
  exactly like one started without it. Fixed by vendoring
  `codemirror-overlay.js` and loading it before the mode is used.

  Hardened, because that failure mode was the real defect: the sub-tab
  nav is now revealed as soon as the *server* advertises the capability,
  before anything is loaded, so a load failure leaves the nav visible
  with the Prolog tab disabled, relabelled *Prolog (unavailable)*, the
  reason in its tooltip and in the pane, and the message in the roster's
  error strip. "Not enabled" and "enabled but broken" are now
  distinguishable. `createRosterPane` returns its `showError` so the
  frame can use it.

  A new test, `codemirror-entry-points-are-vendored-and-loaded`, reads
  every `CodeMirror.<x>` call out of `js/prolog.js` and asserts each is
  defined in a vendor file `js/main.js` actually loads. It is derived
  from the source rather than hand-listed, and it fails on both ways
  this goes wrong: calling an API that lives in an unvendored addon, and
  vendoring a file without loading it.

- **An unbound result variable returned 500** (#279). `{"query":"(= ?x
  ?y)"}` — eleven characters, whitelisted predicates only, default
  configuration — answered `500` and logged an `UNEXPECTED SERVER
  FAULT`, as did `(var ?x)` and `(atom ?x)`. These are idiomatic Prolog:
  `var/1` and `atom/1` exist precisely to be called on an unbound
  variable, and unifying two fresh variables legitimately succeeds with
  both still unbound. An unbound variable reaches the encoder as a `var`
  **struct** (`prologc.lisp:97`) whose `:print-function` renders it
  `?1` — so it looks like a symbol in a backtrace but is not one,
  matched neither `node-p` nor `symbolp`, fell through
  `%query-value->json`'s identity branch and reached cl-json raw
  (`JSON:UNENCODABLE-VALUE-ERROR`). Fixed as **semantics, not
  classification**: it is a legitimate answer, so it now renders as JSON
  null and returns 200. A *bound* variable is dereferenced first, so
  only a genuinely unbound one becomes null.

  Fixed in the shared `query-dsl.lisp`, so REST's `/graph/:g/query` —
  which had the identical defect, reachable with a `"select"` variable
  that appears in neither `"match"` nor `"where"` — is fixed with it.
  The same change also stops cl-json's *guessing* encoder mangling a row
  whose values are all null: `(cons key NIL)` is not a dotted pair, so
  such a row was guessed to be a plain list and encoded as
  `[["x"],["y"]]` instead of `{"x":null,"y":null}`. Rows now go through
  `json:encode-json-alist`, which forces the object and still encodes
  each value with the ordinary encoder — a list-valued slot is still a
  JSON array, which the *explicit* encoder would not be. An empty result
  still encodes as `null`. A slot whose value is really `NIL` still
  renders as the string `"NIL"`; that is a different value class and
  stays #282.

- **Bignum and ratio coordinates overflowed on coercion** (#279).
  `geohash-covering`'s globe clamp coerced to `double-float` *before*
  clamping, so a coordinate or radius given as a bignum or a ratio
  signalled `floating-point-overflow` on the way in — letting an
  unauthenticated caller manufacture the very "unexpected server fault"
  alarm the ill-typed/fault split exists to keep trustworthy. All the
  clamps now bound with *rational* limits and coerce afterwards; CL
  compares a rational against a float exactly, so `(min 180 <bignum>)`
  is `180` and the overflow cannot arise. Applied at every place a
  caller's number enters: `geohash-covering`,
  `map-spatial-index-radius`, `find-nodes-near`, `find-nearest-k`, and
  the three Prolog geo predicates `geo-distance/5`, `geo-near/5` and
  `geo-within/3`, which reach the trigonometry without touching the
  index at all. Thirteen bignum/ratio shapes across every geo and
  spatial functor now answer cleanly.

- **The GUI decoded a request body before checking its size** (#279).
  Both POST endpoints — the builder's `/query` (#278) and the new
  `/prolog` — read and JSON-decoded an arbitrarily large body before
  any length check applied: 32 MB cost ~7.3 s of CPU and 32 MB of
  transient allocation on each, unauthenticated. The check now sits in
  the dispatcher, on `Content-Length`, ahead of ningle — the only place
  it *can* sit, since lack parses an `application/json` body while
  building the request. Bodies over
  `graph-db.gui::*max-request-body-bytes*` (64 KB) are a `413`; a
  resource-budget breach stays a `400`, since there the request is tiny
  and it is the query that is expensive.

### Added

- **GUI free-text Prolog, behind an opt-in `start-gui :allow-prolog`
  flag** (#279, tracker #272). The Query tab grows a second surface —
  a *Prolog* sub-tab beside *Builder* — that exists only when the
  server advertises it, and a new endpoint `POST
  /api/graphs/:name/prolog` that accepts a raw query string. **The
  default is off**, and `:allow-prolog` is enforced *at the endpoint*,
  before the graph is even resolved (`403 prolog-disabled`): the UI
  hiding a tab is decoration, not the control. A new server-level `GET
  /api/capabilities` tells the frontend which it is, and — when on —
  carries the functor inventory the editor dims unknown heads against.
  `start-gui` is idempotent, so it sets the flag only when it actually
  starts a server; restart to change it.

  The read guard is the substance, and it runs entirely before the
  Prolog compiler sees anything: (1) the flag; (2) a **character screen
  ahead of `read`** — length (4096) and nesting-depth (32) caps,
  balance, and a refusal by name of the package marker, every `#`
  reader macro, backquote and comma. The package marker has to be
  refused *textually*, because by the time `read` has resolved
  `graph-db::anything` it has already interned it. Inside a string or a
  `|…|` name none of those characters is syntax, so a literal
  `"#.(…)"` is data and passes. (3) A read with `*read-eval*` nil, a
  readtable with `#`/backquote/comma disabled, and `*package*` bound to
  a **scratch package made for that one request that uses nothing**.
  (4) A **whitelist walk that rebuilds the form out of canonical
  symbols** — a symbol survives only as a registered functor *of that
  arity*, a control construct, a vertex/edge type or slot of *this*
  graph, a `?variable`, or `t`/`nil`; goal heads must be symbols,
  because a string head reaches `prolog-compiler-macro`, which interns
  it into `GRAPH-DB`. (5) The existing rails, through
  `query-dsl.lisp`'s own runner: `:effects nil`, one MVCC snapshot,
  the inference/time/row bounds. (6) `delete-package` in an
  `unwind-protect`, so every symbol a hostile query interned leaves
  with the request.

  The whitelist is **derived from the live image**, not hand-listed:
  `(name . arity)` pairs enumerated out of `*prolog-global-functors*`
  and `*user-functors*` (so a graph's edge functors come along for
  free), control constructs out of the `prolog-compiler-macro` property
  on `GRAPH-DB`'s symbols. Enumerated, never probed — `make-functor-
  symbol` *interns*, so asking the registry about a client's
  `name/arity` would create it; names are matched as strings. Two
  things are withheld on purpose: the runtime meta-call family (`call`,
  `catch`, `findall`, `bagof`, `setof`), each of which hands a term to
  `%solve` and lets it build a functor symbol from that term's *run-
  time* head; and a variable where a control construct expects a goal
  (`(not ?g)`), which is the same hazard by another door. Together
  those close `%solve` to free text. A whitelisted but *effectful*
  predicate is not refused by the guard — it passes and `:effects nil`
  stops it at run time (`403`), and a runaway query hits the inference
  budget (`400 query-too-expensive`) rather than hanging.

  The answer is the *same* `{columns, rows, rowCount, limit,
  truncated}` envelope the builder's endpoint returns, so one results
  table, one limit semantics and one canvas handoff serve both
  surfaces. The editor is a vendored **CodeMirror 5** (5.65.21, MIT;
  CodeMirror 6 needs a bundler, which the no-build posture rules out)
  with a small overlay mode colouring `?variables` and dimming
  unrecognised heads, and a live paren-balance indicator beside Run.
  Its assets are injected only when the capability says the editor
  exists, so a default GUI never fetches them. 202 new adversarial
  checks over real HTTP cover reader-eval, package-qualified names,
  string heads, unknown functors and arities, meta-call escapes,
  effectful goals, the resource cap, both flag states, and that fifty
  hostile queries add no symbol to `GRAPH-DB` or `KEYWORD` and no
  package to the image.

  A third exclusion category, **cost-unbounded predicates**, withholds
  `regex-match/2`. All three lists name *engine* predicates and are
  matched two ways, independently: by **home**, only against
  `GRAPH-DB`-homed registry entries, so a schema declaring an edge type
  called `regex-match` (or `findall`, or `select`) keeps its own
  auto-installed functors; and by **routing**, refusing any head whose
  name a `GRAPH-DB` symbol carries a `prolog-compiler-macro` for,
  whatever package the head came from. The second is what makes the
  first safe — `prolog-compiler-macro` canonicalizes a foreign-package
  head *by name* back into `GRAPH-DB`, so home-scoping alone would
  exclude by home while the compiler routed by name, and a
  schema-package `call/2` would be admitted by the whitelist and then
  compiled by the engine's own `call` macro, re-opening `%solve-call`.
  Only `call` and `%commit` are both excluded and compiler-macro-backed,
  so the routing test refuses exactly those two and asks the image
  rather than a list. The query rails are enforced by `%tick`, which runs
  at inference and goal boundaries and *never inside a functor that is
  already running*, so a predicate that can burn arbitrary time in one
  atomic Lisp call is not preemptible by `*query-default-timeout*` or
  `*query-default-max-inferences*`. `regex-match/2` takes both the
  pattern and the subject from the client, so `(a+)+$` against a run of
  `a`s is ~2^n from a payload of a few dozen characters — 6.0 s at 26
  `a`s, 51.2 s at 29, the latter answering 200 well past a 30 s
  deadline that never fired. Exclusion rather than a watchdog:
  interrupting a worker mid-call could unwind holding the GUI's rw lock
  or with an mmap operation in flight. `valid-date-p/1` also runs a
  regex and stays — its pattern is a fixed anchored constant and its
  cost is linear in a subject the length cap bounds.

  A query that gets past the guard but hands a predicate arguments it
  cannot use is now `400 ill-typed-query` with a **generic** message,
  not the condition's own report: several whitelisted read functors
  raise conditions that are not `prolog-error` subtypes and whose
  reports name engine internals (a store's keyword name, a
  generic-function name, an ANSI section reference), and they were
  reaching the browser as 500s. The read path likewise stops echoing
  the implementation's reader-error text for a rejected numeric literal
  such as `1/0`. In both cases the detail goes to `log:error`, so the
  operator keeps it; the DSL's own `prolog-error` / `query-param-error`
  messages are still returned verbatim.

  The ill-typed conversion is **narrow**, so a genuine engine defect is
  never labelled the client's: only the two families client input was
  *measured* to produce become a 400 — `no-applicable-method` (an
  unbound variable reaching a generic that dispatches on node classes)
  and `simple-error` (how the query layer reports a precondition it
  checked on purpose, e.g. "No secondary index on …"). Everything else
  — `type-error` above all, which is the classic shape of a real defect
  — is a **500** with a fixed generic body, and the two log under
  distinct labels (`ill-typed query` vs `UNEXPECTED SERVER FAULT`) so an
  operator can grep them apart. Known residual: an internal `assert` or
  `(error "…")` in engine code is also a `simple-error` and is still
  counted the client's; the durable fix is a distinct condition class
  for validated query preconditions, which is an engine change (#286).

  Those three exclusion lists are the *only* hand-maintained part of
  the guard, and the one part that cannot notice the engine changing
  under it: the whitelist grows with the registries automatically, so a
  meta-calling or cost-unbounded predicate added tomorrow would be
  admitted to free text with no test failing. A tripwire closes that —
  `prolog-functor-inventory-is-pinned` pins the whole set of registered
  functor `name/arity` strings against a reviewed inventory committed
  in the test file, and fails on any addition or removal with a message
  that walks the reader through *both* questions the new arrival has to
  answer: does it reach `%solve`, and is its worst-case cost bounded by
  the graph or by the query's length.

- **GUI query workbench: a schema-driven builder, a results table and
  a result-to-canvas handoff** (#278, tracker #272). The cockpit's
  main region is now tabbed — *Explorer* | *Query* — and the Query tab
  builds a `match` / `where` / `select` query from the selected
  graph's own schema: vertex and edge types and their slots come from
  the existing `/types` and `/stats` endpoints, so the pane can only
  express queries the schema supports. **Every query variable is
  generated by the builder** (`?v1`, `?b1`, …) and picked from
  dropdowns, never typed; free text appears only in a literal slot or
  comparison value. The DSL's comparison arm interns an argument
  beginning with `?` as a query variable (its slot-`value` arm does
  not), which would silently turn a filter into a match-all, so the
  builder refuses a `?`-leading comparison literal and offers
  *compare against a bound variable* as an explicit second mode.
  `truncated` distinguishes a cut result from an exactly-full page:
  the endpoint asks the runner for one row past the reported `limit`
  and never shows it. Rows whose values are node ids are clickable
  and seed or additively merge into the explorer canvas (per row, or
  the whole result set), and switching or closing a graph resets the
  pane like every other. New endpoint `POST
  /api/graphs/:name/query` takes the same structured DSL body
  `rest.lisp`'s `/graph/:g/query` route accepts and answers
  `{columns, rows, rowCount, limit, truncated}` — read-only,
  snapshot-isolated and capped, on the GUI's `{error, message}` error
  contract (400 for a malformed query, an unknown type or a resource
  breach; 403 for a forbidden effect; 404 for a closed graph). The
  DSL's NDJSON streaming mode stays a REST-only affordance. The
  builder/results divider is draggable (arrow keys when focused,
  double-click to reset) so a long query can be read whole; the split
  is remembered in browser local storage and falls back to the default
  wherever storage is unavailable.

- **`query-dsl.lisp`: the structured query DSL is now a shared core
  file, not part of `rest.lisp`** (#278). `compile-pattern-query`,
  `run-pattern-query`, `emit-query-results`, the `%compile-*` /
  `%dsl-*` helpers, `*pattern-query-callback*`, the `*query-default-*`
  bounds and the `query-param-error` condition moved out of
  `rest.lisp` verbatim into a new `query-dsl.lisp` component of the
  `:graph-db` system, loaded before `rest`. `rest.lisp` keeps only its
  HTTP wrappers (`%request-query-dsl`, `call-rest-pattern-query`,
  `def-query`, the routes); REST's behaviour and its routes are
  unchanged, which the existing `rest-tests` / `rest-http-tests` in
  the main suite gate. The alternative — duplicating a query compiler
  for the GUI, or making `graph-db/gui` depend on the whole REST
  system — was worse. The file sits in `:graph-db` rather than
  `:graph-db/core` because `emit-query-results`' NDJSON arm sets a
  header on `ningle:*response*`, and core deliberately drops
  ningle/clack for the ECL/Android build.

### Changed

- **BREAKING (`graph-db/gui` wire format): schema names ship as the
  engine spells them, in kebab-case** (#277, tracker #272). Every JSON
  *value* naming a schema entity — vertex and edge type names, slot
  names, view names and classes, index owners and slots — was
  camelCased on the way out (`"guiPerson"`, `"peopleByName"`) and
  turned back with `camel-case-to-lisp` on the way in, for
  `/nodes?type=`. That round trip is not bijective: names with
  consecutive capitals or digits (`HTTP-URL`, `FOO-BAR2`) do not
  survive it. Those values are now the engine's own lowercase kebab
  spelling (`"gui-person"`, `"people-by-name"`, `"home-city"`), and
  `?type=` interns the incoming string directly — so a type name the
  API emits is accepted back verbatim. This is the naming prerequisite
  for the query workbench: what the UI shows is what a query types.
  JSON *keys* are unchanged and stay camelCase (`vertexCount`,
  `onDiskBytes`, `inEdgeCount`) — they are protocol, and nobody types
  them. The one deliberate exception is the node inspector's `slots`
  object, whose keys ARE slot names and therefore go kebab too.
  `rest.lisp` is untouched and keeps its own JSON conventions.
  Consumers are all in-tree — the bundled frontend (which renders
  these values verbatim; explorer node colors are derived from the
  type string and shift accordingly) and the `graph-db/gui-test`
  suite, both updated here. Any out-of-tree client of the GUI API
  must be updated.

### Fixed

- **Peer pull manifest accumulation is O(ops), not O(ops²)** (#260).
  The device writer loop accumulated the created-node manifest with a
  `pushnew ... :test #'equalp` list — a linear scan of 16-byte id
  arrays per state-create op, ~N²/2 compares on an N-node first sync.
  It is now an id-keyed hash table, keeping the ack bounded and
  duplicate-free across resumes (unacked creates are re-shipped after
  a dropped connection and the accumulator survives it); the ack list
  is materialized at the barrier, and its consumer folds it into a
  set, so semantics are unchanged. The `peer-apply` bench now measures
  the (now-cheap) accumulation it used to exclude (the #260 carve-out)
  — suite generation bumps to 5.

- **Watermark persistence no longer convoys commits** (#237). The #177
  monotonic fix made `persist-highest-transaction-id` re-read
  `transaction-id.dat` on every commit under one process-global lock;
  the #252 microbenchmarks measured that at ~89% of 8-graph commit
  latency (aggregate throughput *inverting* past 4 committers), and
  the #263 release comparison showed the same fingerprint in the wild:
  commit-per-op −34%, concurrent-rw −34%, restore-replay −21% since
  3.0.0. The durable watermark is now cached on the graph object (an
  already-covered id returns lock-free with no I/O; steady state is
  one compare + one write, the disk read happens once per graph
  object) and the lock is per-graph — each graph has its own watermark
  file, so the global lock protected nothing cross-graph and is
  removed. The raw test writer `%write-highest-transaction-id` keeps
  the cache mirroring disk, so fabricated rewinds stay honest.
  Monotonic semantics are unchanged.

### Added

- **`graph-db/gui`: the explorer frontend** (#271, epic #106). The
  cockpit's main region is now the Bloom-style neighborhood explorer:
  clicking a vertex-type row in the stats pane fetches the bounded
  node sample and shows a pick-list; picking a node seeds the
  cytoscape canvas. Double-click (or the inspector's Expand button)
  fetches `/neighborhood/:id` and merges it additively — dedup by id,
  never a canvas reset — settled by an incremental cose layout that
  pre-places new nodes around their anchor. Single-click opens the
  inspector dock (type, full id, slots table, in/out edge counts for
  vertices; type/from/to/slots for edges), fetched on demand from
  `/node/:id` with a stale-response guard. Right-click removes an
  element view-locally (connected edges drop with a node); Clear
  empties the canvas; switching or closing the selected graph clears
  canvas + inspector. Node colors derive deterministically from the
  type name (hash → hue, stable across sessions); edges carry
  direction arrows and show their type on hover. Server `truncated`
  flags surface as a status-bar notice naming the limit, beside a
  live node/edge count. Strictly read-only. The one vendored library
  is `gui/static/vendor/cytoscape.min.js` (3.34.2, MIT, UMD — loaded
  by a classic script tag, the sole window-global exception) with
  `VENDOR.md` recording version/source/license/upgrade; still no
  build step, no npm, no CDN. gui-test now pins the new assets'
  paths, content types and the vendored file's size. Also fixes a U1
  defect the explorer smoke surfaced: `/node/:id` for an edge id
  500'd once the id-keyed node cache made `lookup-vertex` return the
  cached edge — `api-graph-node` now branches on the object's class
  (edge card, not a vertex crash) and an edge id as neighborhood
  center is a clean 404; both paths gain gui-tests.

- **`graph-db/gui`: the cockpit frame frontend** (#270, epic #106).
  The placeholder page is now the real single-page frame: a roster
  pane (every known store with open/closed badge, recorded location,
  per-graph Open/Close buttons, manual Refresh — no polling; engine
  error text, including the dirty-store 409 report, surfaces verbatim
  in a dismissible error strip) and a stats pane for the selected
  graph (totals, per-type count table, views, indexes, human-readable
  on-disk size, schema summary). Plain HTML/CSS/ES modules under
  `gui/static/` — no build step, no framework, no external assets.
  The explorer canvas and inspector regions are placeholders U3
  (#271) fills. A new gui-test check pins each shipped asset's path
  and content type. The manual's GUI section now describes the served
  page and warns that a non-loopback `:bind` (e.g. a tailnet address)
  exposes the unauthenticated API and management verbs to that
  network; the `start-gui` docstring carries the same caveat.

- **`graph-db/gui`: the web cockpit's backend** (#269, epic #106).
  A new optional subsystem serving a JSON management/exploration API
  and static frontend assets over ningle/clack: `start-gui`/`stop-gui`
  (port 4270, loopback-bound by default), a store roster derived from
  the store registry + clock-journal `:attach` records (falling back
  to the open-graph table without a system directory), open/close
  management verbs (dirty stores answer 409 with the condition's
  report), per-graph stats, type inventory, bounded node samples, node
  inspection, and a snapshot-consistent `neighborhood` batch endpoint
  for the explorer. Reads resolve the graph by name per request — the
  GUI holds no graph state — and `rest.lisp` is untouched. Tested by
  the new `graph-db/gui-test` FiveAM suite over real HTTP (drakma).
  Manual: the "GUI cockpit" section beside Chapter 9.

- **The perf-vs-profiling split is documented** (#255). Chapter 19 of
  the manual (`docs/vivace-graph-v3-doc.org`) now states which
  measurement system answers which question — `tests/perf/`
  (throughput trends, "did it get slower?", baselines + `check-perf`)
  vs `profiling/` (where-time-goes, "why is it slow?",
  sprof/sb-profile harness) — and how to run each. New
  `tests/perf/README.md`; `profiling/README.md` and CLAUDE.md point at
  the chapter and at `docs/perf-baselines.md`.

- **Release-baseline measurement record** (#263). Three-tree perf
  measurement (v2.1.1 / v3.0.0 / experiment, each running its own
  suite; comparison over the byte-identical-verified intersection) on
  one host, medians of three interleaved runs: reads/scans/queries
  flat-to-better since 3.0.0, commit-heavy cells regressed 14-34% —
  the #177 watermark cost, corroborating #237's fix. Raw reports and
  the dated comparison live in `tests/perf/results/release-*` and
  `release-comparison-2026-08-27.md`.

- **Perf regression detection** (#253). Perf reports are now stamped
  with a suite generation (`*perf-suite-generation*`) and a sanitized
  host name; `bless-perf-baseline` copies a `:normal`-scale report to
  the committed per-host/per-generation baseline
  (`tests/perf/results/baseline-<host>-g<gen>.report`), and
  `check-perf` gates a run against it with per-metric-class tolerance
  bands (15% default, per-label overrides for known-noisy benches;
  missing labels fail, new labels are reported unbaselined). Comparing
  across host, generation, or scale is refused. Measurement-only
  remains the default (`:error-p t` opts into signalling). Ritual in
  `docs/perf-baselines.md`; first blessed baseline (host `linux-xen-1`, g4)
  committed.

- **`store-not-closed-cleanly-error`** (#246). The `.dirty` refusal is
  now a named, exported condition with a `store-not-closed-location`
  reader, signalled by both `open-graph` and `make-graph`; its report
  carries the recovery procedure (delete the marker and reopen —
  `open-graph` then runs recovery itself). Behavior change for callers
  that matched the old anonymous `error` by message text ("graph not
  closed properly"): handle the condition type instead. `handler-case`
  on plain `error` still catches it.

- **`type-registry-package-missing-error`** (#195). A type-registry
  record naming a package absent from the image used to re-signal as a
  generic "malformed type registry record" wrapping a reader error, so
  `make-graph`/`def-vertex` in an image that had not loaded every
  contributing package failed without naming the actual constraint.
  `%registry-load` now signals this named condition instead, carrying
  the missing package name and the registry file, with the remedy in
  its report (load the system that defines the package first).
  Torn-final-record tolerance is unchanged — a tail cut mid-symbol is
  still dropped with a log, whatever error it raises — and genuinely
  malformed records still signal the malformed-record error. The
  operational requirement itself is now documented in the manual's
  type-registry chapter. (Option 2 — lazy per-record interning — is
  deferred pending a format decision.)

- **`schema-graph-name-cross-file-style-warning`** (#198). Test files
  isolate reloads by clearing their graph name's entry in
  `*schema-node-metadata*` at load time; two files claiming one graph
  name therefore silently erase each other, with the failures landing
  in the innocent file. Registration now records which loaded file
  registered which types per graph name, and warns — naming BOTH
  files — when a registration finds that another file's types under
  the name have all vanished. Same-file reloads, REPL/runtime
  definitions, and a second file merely *adding* types stay silent on
  clean sequential loads; a warm-image reload of the owning file may
  warn transiently — its own clear discards the adder's types — until
  the later files reload too.

- **GC mark-phase enumeration regression test** (#194).
  `map-type-index-list-addresses` has been wrong twice (#166, #186),
  both times caught only by incidental tests. A new test pins the
  invariant by name against a store whose type-ids are sparse and
  non-contiguous (placed via `%registry-adopt`, the registry-assigned
  shape): every node of every type must survive `gc-heap`, verified
  down to the allocation table. Dropping any one id from the
  enumeration fails it.

- **#202 documented as policy.** The manual's renumbering section now
  states that reconcile-at-open's tolerance of an orphaned occupied id
  at/below the registry mark is a policy choice, not a reachability
  proof — a later `%registry-adopt` can bind another symbol to that
  id, after which registry-derived views (e.g. peer type tables)
  misread that store at that id; the remedy is the documented
  renumbering migration.

- **`compact-edges` `:policy` keyword** (#208, #209). The default
  `:conservative` compacts exactly what it always did (soft-deleted
  edges, provably-missing endpoints); `:policy :trust-tags` additionally
  compacts endpoints whose v8 tag the registry never assigned
  (`:unknown`) or whose tag resolves to an open store that lacks the
  vertex (`:absent-in-store`) — treating this system's tag space as
  authoritative. It is refused with `compact-trust-tags-on-peer-error`
  on a peer graph, whose tables hold device-minted foreign tags, and a
  `:detached` endpoint (registered store, not open) is never compacted
  under either policy; `:trust-tags` is likewise refused
  (`compact-trust-tags-no-registry-error`) when no store registry is
  loaded, since `:detached` is then indistinguishable from `:unknown`.
  `%active-endpoint-status` now returns the full five-way
  classification instead of collapsing everything non-provable into
  one `:unknown` bucket; `active-edge-p`'s visible behavior is
  unchanged. `compact-edges` (and `map-edges`' emit filters) now
  resolve endpoint liveness against the explicit graph argument
  rather than the dynamic `*graph*` — the wrong-graph audit's defect
  shape, latent here.

### Removed

- **`dso-lex` dependency** (#240). It was dropped from Quicklisp between
  the 2025-06-22 and 2026-01-01 dists, which made `graph-db/algorithms-io`
  (and with it `graph-db/algorithms-test`) unloadable on a current dist —
  the "Known issues" entry under 3.0.0 below. Its only use, the GML
  tokenizer `SCAN-GML`, is now a plain hand-rolled function with the same
  `(values class image remainder)` contract, including the silent-NIL
  result for an unterminated quoted string. `cl-yacc` (still in the dist)
  remains the GML parser. New lexer unit tests pin the token stream.

### Fixed

- **The memory constructors mirror the disk side's open hygiene**
  (#230). `make-memory-graph`/`open-memory-graph` now normalize a
  slashless `location` namestring at the boundary (the #222 shape:
  a file pathname used to scatter the `tx/` journal and `applied-ops/`
  sidecars into the store's *parent* directory), and both run under an
  abort guard (the #224 shape, `%abort-memory-graph-open`): a
  construction that fails partway closes the replication-log stream, a
  peer's applied-op-ids table and any restored vector segments,
  deregisters the graph, and removes the `.dirty` marker — but only
  when *this* call wrote it; a pre-existing marker (an earlier crash's
  record) is left in place. Once `graph-open-p` is set the guard
  unwinds through the normal `close-graph` path instead — which
  removes the marker regardless of provenance, harmless on a memory
  graph since opens never gate on it — and subsumes the constructors'
  previous attach-only unwind.

- **Memory peer-hub: the clock attach now precedes
  `start-replication`** (#238). Both memory constructors used to start
  replication before attaching to the system clock, leaving a
  microseconds-wide window in which a peer hub's live listener could
  re-home an inbound push with ids minted from the pre-attach local
  counter (the #180 bug class). The attach now runs between
  `(setf (graph-open-p ...) t)` and `start-replication`, so the window
  is gone — and a failed attach never has replication threads to tear
  down. The disk constructors already attached first and are
  unchanged.

- **`make-graph` refuses a `.dirty`-carrying location upfront** (#246).
  It used to create `heap.dat`, both linear-hash tables, `indexes.dat`
  and the three adjacency-index directories before dying on a raw
  `FILE-ERROR` when writing the marker — and that error then unwound
  into the GH #224 abort path, which deleted the operator's
  pre-existing `.dirty`, destroying the very evidence that recovery
  was needed. It now probes right after
  location normalization — before any side effect — and signals
  `store-not-closed-cleanly-error`, since a `.dirty` there means either
  a live holder or a crashed store, and creating over either is wrong.
  The memory-graph open path is unchanged (it deliberately supersedes
  the marker; see the manual's in-memory chapter, which now states that
  cross-process exclusion is the application's responsibility there).

- **`close-graph` no longer signals `FILE-ERROR` after a successful
  close when the `.dirty` marker is already gone** (#246). The final
  marker delete was unguarded, so a marker removed mid-session made a
  fully completed teardown report failure. The delete is now
  attempt-and-catch (no TOCTOU window): when the marker is absent, the
  close completes and signals `dirty-marker-already-gone-warning` (a
  named, exported warning with a `dirty-marker-already-gone-location`
  reader) — a missing marker at close time is itself a signal something
  odd happened, but the close did succeed.

- **Unregistered CLOS mixin superclasses no longer break the peer type
  table** (#216). `%peer-type-direct-supers` emitted every non-base
  direct superclass name, so a plain-CLOS mixin that `def-vertex`/
  `def-edge` never registered appeared in a row's SUPERS with no row of
  its own, and `%peer-validate-type-table-rows`' closure check refused
  to encode the table — on the hub's auth-ok path and the device path
  alike. Unregistered superclasses are now spliced out of SUPERS,
  replaced by their nearest *registered* ancestors (a node type may
  inherit through such a mixin from a registered type, and dropping the
  mixin outright would sever that chain on the wire). The validator
  itself stays strict: a dangling SUPERS reference is still a refusal.

- **Legacy v5 cross-store edges are no longer filtered as inactive**
  (#208). `active-edge-p` (and so `map-edges`/`edge-exists-p`) now
  falls back to the all-open-stores scan for an untagged v5 endpoint
  that misses the local table — but only when another store is
  actually open, keeping the single-store hot path's short-circuit
  (the scan measures ~3.5 µs per open store). `resolve-node-graph`'s
  docstring and `dangling-edge-warning`'s report now state the
  resolver trust boundary: a store tag indexes THIS system's registry,
  so a foreign-minted id resolves unsoundly (#209).

- **`remove-from-index-list` looped forever on a lazily-deleted cell**
  (#242, found on #208). Deleted pcons cells stay in the chain (removal
  only flags
  them), but the walk never advanced past one, so any removal that met
  an earlier removal's cell spun forever. Latent since the beginning —
  reachable only through `compact-edges`, which had zero test coverage;
  exposed by its first tests on this unit.

- **Clock/journal hygiene batch** (#184, #178, #177, #183, #179, #180,
  #176, #212, #234):
  - `JOURNAL-APPEND` reads the epoch *inside* the clock lock, and
    attach (watermark raise + `:ATTACH` record) and detach (lease +
    `:DETACH` record) each hold the clock lock across both steps, so
    journal records always land in `:EPOCH` order (#184). Lock
    ordering is manager → clock, never the reverse.
  - `JOURNAL-APPEND` normalizes its `:STORE` property to a keyword,
    and the restore scans normalize both journal-read `:STORE` values
    (tolerating pre-fix records) and live graph names when comparing —
    a graph named by a user-package symbol now round-trips through the
    journal and is found by `RETIRED-GENERATIONS`/`RESTORE-SYSTEM`
    (#178).
  - `PERSIST-HIGHEST-TRANSACTION-ID` is monotonic: it locks around the
    whole read-compare-write and never rewinds `transaction-id.dat`;
    the raw overwrite survives as the internal
    `%WRITE-HIGHEST-TRANSACTION-ID` for crash-fabricating tests
    (#177).
  - `GRAPH-SYSTEM-CLOCK` is now a reader-only export (writer internal:
    `%GRAPH-SYSTEM-CLOCK`), so `ATTACH-TO-SYSTEM-CLOCK`'s watermark
    and journal record cannot be bypassed by `SETF` (#183); the
    `TM-NEXT-EPOCH`/`TM-CURRENT-EPOCH`/`TM-PEEK-EPOCH` helpers are
    unexported (#179).
  - `MAKE-GRAPH :SLAVE-P T :REPLAY-TXN-DIR` under a system clock
    (explicit or via `*SYSTEM-CLOCK*`) is refused before any side
    effect — replay would mint ids from the local counter before the
    clock attaches (#180).
  - `MAKE-MEMORY-GRAPH`/`OPEN-MEMORY-GRAPH` take `:SYSTEM-CLOCK`
    (default `*SYSTEM-CLOCK*`) and attach like the disk constructors,
    so memory graphs no longer silently opt out of the image clock; a
    failed attach unwinds through the normal `CLOSE-GRAPH` instead of
    leaving a half-registered graph (#176).
  - A failed `ATTACH-TO-SYSTEM-CLOCK` after a successful reopen inside
    `SWAP-IN-SHADOW`/`%REOPEN-AND-RESUME` closes the just-opened graph
    before propagating, so the recovery path no longer dies on the
    stranded `.dirty` marker (#212). The other #212 shape — a missing
    `:SWAP` record after a post-rename journal failure — remains
    tolerated as warnings on both the write and read sides.
  - shadow-store's `policy.dat`/`lease.dat` and system-restore's
    manifest now use the shared `WITH-SIDECAR-OUTPUT`/`-INPUT`
    discipline instead of partial `*PRINT-READABLY*`/`*READ-EVAL*`
    bindings, surviving hostile ambient printer/reader bindings
    (#234).

### Changed

- **Domain-neutral example vocabulary** (#197). Production source, tests,
  the profiling suite, and the manual now use domain-neutral example
  vocabulary throughout; eleven dated design documents moved to the
  downstream application's private repository.

- **Test scratch space is now self-cleaning** (#214). All FiveAM suites
  route their scratch (per-test directories, loose files, each runner's
  system directory) through a new shared `GRAPH-DB/TEST-SCRATCH` system:
  everything lives under one lazily created per-run parent,
  `$TMPDIR/graph-db-test-run-<tag>/`, which each runner deletes whole in
  its unwind — a killed or crashed run leaks exactly one tree instead of
  hundreds of flat `graph-db-test-*` entries. Creating the parent also
  sweeps the temp root once per run parent for stale scratch (an exact
  whitelist of `graph-db-*`/`gda-*`/`vgseg-*`/`vgquery-*` name prefixes;
  symlinks are skipped, never followed) older than 24 hours
  (`SWEEP-STALE-SCRATCH`), so leaked trees from aborted runs no longer
  accumulate (1.2 TB was observed once). The age guard keeps concurrent
  runs on a shared host safe. Manual cleanup:
  `rm -rf ${TMPDIR:-/tmp}/graph-db-* ${TMPDIR:-/tmp}/gda-*` (plus
  `vgseg-*`/`vgquery-*` loose files).

- **`DEF-NODE-TYPE` now installs through a shared functional core**
  (#172). The macro's expansion keeps only the literal `DEFCLASS`; the
  generated helpers (`MAKE-<N>`, `LOOKUP-<N>`, `<N>-P`), the `<N>/2` and
  `<N>/3` Prolog functors for edge types, the `*SCHEMA-NODE-METADATA*`
  registration and the instantiation into an open default store all run
  in `%INSTALL-NODE-TYPE`, so a later runtime path can build a class
  from persisted metadata and get exactly the same installation. No
  behaviour change for source-defined types: the helpers are closures
  installed with `(SETF FDEFINITION)` instead of compiled `DEFUN`s, and
  the functor symbols are now interned in the class symbol's own
  package rather than the expansion-time `*PACKAGE*` — identical for
  every ordinary `DEF-VERTEX` / `DEF-EDGE`, where the class symbol is
  read into the defining package. Functors are still installed under
  both `FDEFINITION` and `*PROLOG-GLOBAL-FUNCTORS*` and exported, as
  `DEF-GLOBAL-PROLOG-FUNCTOR` did.

### Fixed

- **`CALL-WITH-READ-SNAPSHOT` could leak a registered transaction or a held
  read-epoch pin, wedging the reaper forever** (#181, #211). It acquired its
  transaction (`CREATE-TRANSACTION`, which registers the tx) and its read
  pin (`PIN-READ-EPOCH`) as two separate `LET` bindings *before* entering
  the `UNWIND-PROTECT` that releases them. A signal from either call left
  whatever the prior call had already acquired stranded: the tx stayed
  `:active` in the manager's table forever, so `MINIMUM-START-TRANSACTION-ID`
  never returned NIL again and the reaper's floor never advanced. #211's
  concrete trigger is a `%QUIESCE-TRANSACTION-MANAGER` flip (#170) landing
  in the window between the two calls, making `PIN-READ-EPOCH` signal
  `STORE-NOT-ACCEPTING-ERROR` after the tx was already registered. Fixed by
  acquiring progressively inside nested `UNWIND-PROTECT`s, each covering its
  resource from the instant it succeeds, so a later cleanup signal (e.g. from
  `REMOVE-TRANSACTION`) cannot skip an earlier one (`UNPIN-READ-EPOCH` no
  longer depends on `REMOVE-TRANSACTION`'s outcome at all). New suite
  `read-snapshot-leak-suite` reproduces both leak arms via `FDEFINITION`
  swaps and asserts the pre-fix failure mode is impossible.

- **`MAKE-GRAPH`/`OPEN-GRAPH` accepted a slashless `LOCATION` and scattered
  its sidecar files into the parent directory** (#222). Every sidecar built
  with `(MAKE-PATHNAME :defaults (LOCATION GRAPH))` -- `.dirty`, `heap.dat`,
  `schema.dat`, and the rest -- depends on `LOCATION` being a *directory*
  pathname; a trimmed namestring kept it as a *file* pathname instead, so
  those sidecars landed next to the store rather than inside it. Both
  functions now normalize `LOCATION` once, via `UIOP:ENSURE-DIRECTORY-
  PATHNAME`, before any use -- the same fix `%REOPEN-AND-RESUME`
  (`shadow-store.lisp`, #171) already applied locally, generalized to the
  entry points themselves so every caller gets it for free.

  ⚠ **Upgrade note.** A store originally *created* through a slashless
  `LOCATION` has `transaction-id.dat`, `lamport.dat` (peer graphs) and
  `pull-cursor.dat` (peer devices) -- among others -- sitting in its
  PARENT directory, not inside the store. After this fix, `OPEN-GRAPH`
  looks for them inside the store and will not find them: the
  transaction-id watermark and, on a peer graph, the durable Lamport
  clock and pull cursor all silently reset to their zero/absent
  defaults on the next open. Before upgrading a store you know was
  ever created or reopened with a trailing-slash-free `LOCATION`,
  manually move any of those files sitting beside the store directory
  (check the PARENT of `LOCATION` for `.dirty`, `heap.dat`,
  `schema.dat`, `transaction-id.dat`, `lamport.dat`, `pull-cursor.dat`,
  `policy.dat`) into the store directory itself first. A store that
  was always opened with a trailing slash is unaffected.
- **An aborted `MAKE-GRAPH`/`OPEN-GRAPH` leaked every fd it had already
  opened** (#224). Neither function had any teardown on a non-local exit
  partway through -- a `STORE-ID-COLLISION-ERROR` or any other failure left
  the heap, indexes, vertex/edge tables and ve/vev indexes already opened
  memory-mapped and open, and could leave the graph half-registered in
  `*GRAPHS*`. `MAKE-INSTANCE` evaluates its initarg value-forms before it
  runs, so a failure partway through that argument list left the
  already-opened ones reachable from nothing but a local variable; the
  open-sequence in both functions now binds each resource to a name and
  tracks it in a small mutable list *before* handing it to `MAKE-INSTANCE`,
  so the list has every fd-bearing resource open at the moment of failure
  regardless of where in the sequence it happens. Both functions now run
  their body under `UNWIND-PROTECT`, and a new `%ABORT-GRAPH-OPEN` best-
  effort closes (`IGNORE-ERRORS` per component, tolerating slots still
  unbound) everything the partial open acquired, and deregisters the graph
  from `*GRAPHS*`/the open-store vector if that ran before the failure. The
  signalled condition always propagates unchanged. The teardown also
  stops replication before closing anything else (a master's accept
  thread and listening socket must not outlive the mmaps they
  reference) and closes every vector segment `RESTORE-VECTOR-SEGMENTS`
  had already opened (each is marked dirty-on-disk the moment it
  opens, so leaving one open forces a full rebuild-from-nodes on the
  next open). One rule needs stating explicitly: the abort deletes a
  `.dirty` marker only when nothing that can mutate an EXISTING
  store's heap has run yet (`OPEN-GRAPH`'s recovery/rebuild steps,
  `MAKE-GRAPH`'s WAL replay for a slave). Once one of those has run,
  `.dirty` is deliberately left in place -- the store now genuinely
  needs recovery, and deleting the sentinel would let a later open
  adopt stale index roots against the now-mutated heap with no
  recovery pass to catch the mismatch.
- **Every line-oriented sidecar file (type registry, store registry,
  edge-occupancy hint, schema manifest, system journal) now shares one
  print/read control-set discipline** (#226). The writers previously
  bound only `*PRINT-READABLY*`/`*PRINT-PRETTY*`/`*PACKAGE*` and the
  readers only `*READ-EVAL*`, leaving `*PRINT-LENGTH*`, `*PRINT-LEVEL*`,
  `*PRINT-BASE*`, `*PRINT-RADIX*`, `*PRINT-CIRCLE*`, `*PRINT-CASE*`,
  `*READ-BASE*` and `*READTABLE*` to whatever a caller had ambient --
  these writers are reachable from arbitrary application code (e.g.
  `CREATE-VERTEX-TYPE`), so a caller with any of those rebound could
  write a truncated, elided, or wrong-radix line the tolerant readers
  would then silently drop. New `WITH-SIDECAR-OUTPUT`/`WITH-SIDECAR-
  INPUT` macros (`sidecar-io.lisp`) bind the full set; every named
  writer/reader in `type-registry.lisp`, `store-registry.lisp`,
  `type-occupancy.lisp`, `runtime-schema.lisp` and `system-clock.lisp`
  (`JOURNAL-APPEND`/`JOURNAL-RECORDS`, whose #191 corruption/torn-tail
  machinery is otherwise untouched) now uses them. Also fixes the
  multi-line-string hazard the issue named: a legal slot-spec option
  value (e.g. `:DOCUMENTATION`) containing a newline used to split a
  manifest record across two lines; the edge-occupancy and schema-
  manifest readers now read FORMS via `READ` (`READ-SIDECAR-FORMS`),
  which spans an embedded newline naturally, instead of `READ-LINE`
  splitting on it, while still tolerating a bad or torn record anywhere
  in the file by resyncing to the next line boundary.
- **A schema-manifest row that fails to `READ` -- most commonly a type
  row naming a symbol in a package this image does not have -- is now
  reported, not silently dropped** (#227). `READ-SCHEMA-MANIFEST`
  signals `SIDECAR-RECORDS-SKIPPED` (file, count, first bad byte
  position) once per read when any record was unreadable, as a
  warning, never an error -- the existing drop-and-continue tolerance
  is unchanged. `MATERIALIZE-SCHEMA`'s summary plist gains
  `:SKIPPED-UNREADABLE`, counted from the read pass that runs after
  `%MATERIALIZE-ORPHAN-PACKAGES` has had its chance to create a
  missing *outer* type-symbol package, so the count reflects what is
  still genuinely unreadable afterward -- e.g. #227's actual scenario,
  an *interior* symbol (a `:CHECK` function name) in an unrelated
  missing package, which the orphan-package pre-scan never looks at.
- **`%POSIX-OPEN` created files with an arbitrary permission mode on Apple
  arm64** (#218). `open(2)` is `int open(const char *, int, ...)`, and the
  `mode` argument was passed through a plain `CFFI:FOREIGN-FUNCALL` — as a
  *fixed* argument. On Darwin/arm64 variadic arguments use a different
  convention, so the callee read `mode` from where nothing had written it:
  `0140` and `0200` were both observed for a requested `0640`, on consecutive
  runs. When the resulting mode omitted owner read/write, the next ordinary
  `WITH-OPEN-FILE` on that path failed `EACCES` — and since the type registry
  (#186) and the system clock (#182) both create their files this way, **no
  graph in the image could be opened at all**, with a zero-byte file left
  behind that reproduced the failure on every subsequent run. Now routed
  through `CFFI:FOREIGN-FUNCALL-VARARGS`, which emits SBCL's variadic marker.
  x86_64 was never affected (the two conventions coincide there), which is why
  this reached a release: it presented as a broken developer machine rather
  than a defect. `open` was the only variadic call in `posix.lisp`; the rest
  (`flock`, `close`, `lseek`, `write`, `fchmod`, `rename`, `mmap`, `munmap`,
  `msync`, `getpagesize`, `gettimeofday`) have fixed signatures and are
  correct as written. Regression test asserts the created file's **mode** —
  every previous test asserted only that the fd was valid, which is exactly
  what a garbage mode still yields to its creator.

- **`SYSTEM-CLOCK-SUITE`'s graph-creating tests never bound
  `*SYSTEM-DIRECTORY*`** (#220), test-only. They passed under
  `(ASDF:TEST-SYSTEM :GRAPH-DB)` only because `RUN-TESTS` binds it for the
  whole run (#186); run standalone (e.g. bare `FIVEAM:RUN!`) 14 of them
  signalled `SYSTEM-DIRECTORY-REQUIRED`. Added a `WITH-CLOCK-SYSTEM-DIR`
  fixture, matching `TYPE-REGISTRY-SUITE`/`STORE-REGISTRY-SUITE`'s pattern.

### Added

- **A node type can now be defined at runtime, from data, and survive a
  restart as a live class instead of only as metadata** (#172, unit 7 of
  the namespaces epic, #110). `ENSURE-NAMESPACE` (name &key nicknames)
  creates a package -- no files, no store -- as the functional twin of
  writing a new `IN-PACKAGE`; `CREATE-VERTEX-TYPE` / `CREATE-EDGE-TYPE`
  (name slot-specs &key parents default-store keep-revisions) are the
  runtime twins of `DEF-VERTEX`/`DEF-EDGE`, building a class from a data
  slot-spec list through the same `%INSTALL-NODE-TYPE` path a macro
  expansion uses, so a runtime type is indistinguishable from a
  source-defined one once built (redefining an existing name, runtime-
  or source-defined, is ordinary CLOS redefinition, with the existing
  #196 divergence warning on slot disagreement). `DEFAULT-STORE`
  defaults to `NIL` -- "no default store" -- so a runtime type need not
  commit to placement at creation; its generated constructor then
  requires an explicit `:GRAPH`.

  A system-level manifest, `schema-manifest.dat` beside the type
  registry, records every namespace and type -- appended by both the
  source and runtime installation paths, so it describes the WHOLE
  schema, fail-safe like the #167 occupancy sidecar (no system
  directory, or a torn/damaged file, degrades to in-image-only rather
  than aborting a definition). `MATERIALIZE-SCHEMA` (dir &key
  namespaces) is the load-order answer this manifest exists for: a
  macro carrying its own `EVAL-WHEN`, placed in its own file between
  the static schema and any file with methods on a runtime type, that
  rebuilds every runtime-defined package and class from the manifest
  before those methods compile -- the twenty-year blocker on this
  feature. It is idempotent and **source wins**: a type whose class
  already exists is left alone, with the #196 warning on divergence.
  Nothing is evaluated -- the input is plists, the output is MOP
  calls -- and it fails fast, before building anything, naming every
  offender in one condition each: `MATERIALIZE-UNRESOLVED-FUNCTIONS`
  for a `:CHECK` name the image does not provide, and
  `MATERIALIZE-UNRESOLVED-PARENTS` for a row whose parent neither
  exists nor is itself being built in this call (a half-built
  materialization would otherwise leave stub classes that poison every
  later attempt). Returns `(:NAMESPACES n :MATERIALIZED n
  :SKIPPED-EXISTING n)`.

  Behaviour is the one thing that never crosses the metadata boundary:
  a closure does not serialize, so a runtime type that wants a
  constraint names a function the image registers by code,
  `REGISTER-SCHEMA-FUNCTION` (name fn) / `FIND-SCHEMA-FUNCTION` (name),
  and the metadata stores only that name. The sole v1 consumer is a new
  `:CHECK FN-NAME` slot option (accepted by `DEF-VERTEX`/`DEF-EDGE`
  slot-specs too, for parity), enforced where value constraints already
  are, NULL-exempt, violating with the existing condition's `:reason
  :CHECK-FAILED`; presence is verified at `CREATE-*-TYPE` time
  (signalling `SCHEMA-FUNCTION-UNRESOLVED` if the name is not yet
  registered) and again at `MATERIALIZE-SCHEMA` time, resolution
  happens at each check so a re-registration takes effect immediately.
  Restart never evaluates data -- this is the invariant the whole unit
  is built to hold.

  Two read-only visibility tools close the opacity gap a runtime type
  otherwise opens (a class with no source file, ungreppable): `DESCRIBE-
  SCHEMA` (&key namespace store since stream) is a plain-text dump,
  joining the manifest with live metas, grouped by namespace, one line
  per type (kind, default store, a `[source]`/`[runtime YYYY-MM-DD]`
  provenance tag) and one line per slot (name, type, `:CHECK` name);
  `:SINCE` filters by record time, so the dump doubles as a change log.
  `EXPORT-SCHEMA-SOURCE` (path &key namespace store) writes a generated-
  header comment plus literal `DEFPACKAGE`/`DEF-VERTEX`/`DEF-EDGE` forms
  reconstructed from the metadata -- a symbol foreign to the exported
  namespace prints package-qualified so it re-reads to the SAME symbol
  rather than interning a new one under the freshly created package,
  which would silently break an EQ-keyed lookup like a `:CHECK` name.
  This is the promotion path: loading the generated file is the
  ordinary source path, idempotent (same names, same registry ids), and
  turns a runtime type into a source-defined one for good. Export never
  runs implicitly and the engine never reads the file back.

  Not in this unit, deliberately: runtime type deletion/retraction,
  runtime `DEF-VIEW`/index/unique definition (those macros stay
  code-side), and an Emacs mode (the text dump is SLIME-usable as-is).

  Final-review fixes (#172, review round 3): the manifest dedup cache
  is now seeded from the on-disk file on a fresh image's first write,
  so a reopen no longer re-appends every type row with a new `:time`
  (previously `DESCRIBE-SCHEMA :SINCE` listed the whole schema after
  any reopen); `CREATE-VERTEX-TYPE`/`CREATE-EDGE-TYPE`'s symbol-argument
  path now refuses a CL-homed name before interning any slot into it,
  instead of hitting SBCL's raw package-lock error; `EXPORT-SCHEMA-
  SOURCE` now qualifies a bare symbol whose name shadows an external
  `COMMON-LISP`/`GRAPH-DB` symbol (e.g. a slot named `TYPE`), which
  previously round-tripped to the wrong symbol silently; `DESCRIBE-
  SCHEMA`'s `:SINCE` string now parses at UTC, matching the UTC dates
  it prints; and `ENSURE-NAMESPACE` refuses `COMMON-LISP`/`KEYWORD` (or
  a nickname of either) the same way `CREATE-*-TYPE` already does.
  `REGISTER-SCHEMA-FUNCTION`'s docstring and the manual now say
  explicitly that a `:CHECK` function must be pure: OCC retry can run
  it more than once per logical write.

- **A store adopts a foreign class at first write; lookup of a class
  registered in more than one store is deterministic** (#167). Writing a
  node of a class via an explicit `:graph` that names a store other
  than the class's declared default no longer requires that store to
  have seen the class before: the first such write finds the class's
  registered metadata, instantiates it into the target store under the
  schema lock, and saves that store's `schema.dat` — the type is then
  durably part of that store, surviving close and reopen like any type
  declared there from the start. This is the mechanism behind "one
  class, many stores" (cl-llm#20; #186). Because a class can be
  registered under more than one store simultaneously,
  `%find-registered-node-type` takes an optional preferred store and
  checks that store's own registration first before falling back to a
  full scan, so `:graph`-directed lookups resolve to the calling
  store's own meta rather than whichever store a hash-table scan
  happens to visit first.
  Edge classes additionally maintain a store-occupancy hint,
  `edge-type-stores` (name) — the list of stores known to hold a given
  edge class, or `NIL` for "no hint, sweep everything." It is updated
  at the same instantiation point that adoption uses, so both a
  class's declared-store write and a lazy cross-store adoption keep it
  current. The hint is a best-effort, append-only sidecar
  (`edge-occupancy.dat`, beside the type registry) that fails safe: a
  missing system directory, an unreadable or torn file, or a never-
  written class all answer `NIL`, and a failed append degrades to
  in-image-only for the session rather than aborting the write that
  triggered it. Nothing in this change consumes the hint for query
  routing — that is left to the ontology/cross-store query work.

- **New node ids are tagged UUIDv8, carrying a 12-bit store field** for
  O(1) cross-store resolution; existing v5 ids are unchanged and a v5
  id still resolves via a per-open-store scan, so there is no flag
  day. The tag is a stable numeric id from a new append-only
  `store-registry.log` in the system directory (one entry per
  graph-name, never reused). `resolve-node-graph` reports
  `:resolved`/`:detached`/`:unknown`; `lookup-vertex-anywhere` returns
  the vertex, an `unresolved-node` marker for a registered-but-closed
  store, or (with `:if-detached :error`) signals
  `store-detached-error`. `traverse` surfaces a cross-store endpoint or
  a detached-store marker in its results without walking past it —
  continuing across stores is left to a follow-on. `active-edge-p`
  resolves cross-store endpoints too, with two narrow, documented gaps
  (no cross-store scan for an untagged v5 endpoint; an unregistered tag
  counts as live) tracked as #208. `backup` now includes a dangling
  cross-store edge rather than dropping it, and warns with
  `dangling-edge-warning` naming the edge, the missing endpoint and its
  store; a backup with no cross-store gaps never warns. (#169)

- **Detach a store, bulk-load a shadow copy, and swap it in — all in-process,
  with only two brief unavailable windows.** `detach-store` quiesces a
  graph (refuses new transactions and read pins, drains in-flight ones),
  leases a range of its system clock's epoch space via
  `clock-lease-epochs`, journals `:detach`, closes it durably, and
  returns a `store-detachment` handle; `reattach-store` reopens it and
  rejoins the ambient `*system-clock*`. `shadow-store` takes a
  consistent copy for a bulk load while the store keeps serving reads:
  quiesce, close, recursive sparse-preserving copy to
  `<location>-shadow/` (reservations are unwritten holes, so an empty
  multi-gigabyte store copies in seconds, not by materializing every
  reserved byte), reopen the live store and resume service — left
  **read-only** (Kevin's ruling: a write during the shadow window signals
  `store-not-accepting-error` with reason `:shadow-load` rather than
  being silently dropped) until the caller calls `swap-in-shadow` or
  `abandon-shadow`. A copy failure reopens the original store and
  restores full service before re-signalling. `open-shadow-graph` opens
  the copy as an unregistered graph, under the live store's own name and
  store-id (so ids minted there resolve back to the live store), against
  a leased `(start . end)` epoch range persisted in `lease.dat`; its
  allocation cursor is always derived fresh from the shadow's own
  highest committed transaction id, never from a separately persisted
  cursor, and an already-exhausted range signals
  `epoch-lease-exhausted` immediately rather than wrapping or
  colliding. `swap-in-shadow` promotes the shadow: quiesce, close,
  rename the live directory to `<location>-retired-<epoch>` **first**,
  then rename the shadow into the live location — that second rename,
  not the best-effort `:swap` journal record after it, is what "the
  swap happened" means (a crash between the two renames is out of scope
  here, tracked as #171/#212) — and reopens the new generation.
  `discard-shadow` deletes a shadow tree (hard-gated on a `-shadow`
  suffix) and `abandon-shadow` combines that with restoring the live
  store to full service.

  **Recovery policy licenses a fast, non-transactional load.** A store's
  `policy.dat` (`store-recovery-policy` / `set-store-recovery-policy`,
  default `:authored`) records whether a crash mid-load can simply be
  repaired by redoing it (`:derivable`) or whether its writes are the
  only durable record (`:authored`). `make-graph :recovery-policy`
  writes `policy.dat` at creation; `open-graph :recovery-policy` is
  only a hint once the file exists — a disagreeing value signals
  `recovery-policy-mismatch-warning` (naming the location, the
  requested policy and the on-disk one) rather than overwriting it.
  `open-shadow-graph :fast-load t` suppresses the `.txn` file and
  replication log for the shadow's transactions, but only when the
  shadow's copied policy says `:derivable`; otherwise it signals
  `fast-load-requires-derivable` rather than silently keeping the
  store's only record on an unsuppressed WAL.
  **`presize-vector-segment`** turns a bulk load's
  vector-segment capacity hazard into an upfront allocation instead of a
  mid-apply failure discovered after some writes are already durable;
  `open-shadow-graph :expected-vectors n` applies it to every segment
  the shadow's graph object carries.

  V1 ships in-process only — no separate loader process — with the
  epoch lease already shaped to carry that later without a redesign.
  (#170)

- **Whole-system restore across a shadow swap.** `retired-generations`
  lists every `<location>-retired-<epoch>` directory a system's clock
  knows about, joined to its journal record where one exists (a
  directory with none is reported `:journaled nil` and warns
  `swap-record-missing-warning`, the #212 shape; a record with no
  directory is `:present nil`). Each generation carries its ERAS — the
  half-open `[from, to)` intervals of content it actually held, which
  keeps working across a restore-then-swap chain where a promoted
  directory is later retired again under a new name.
  `prune-retired-generations (clock floor &key discard-derivable
  dry-run)` deletes generations at or before `floor`; an `:authored`
  generation still inside the window is refused by name
  (`retention-required-error`) rather than silently discarded, and a
  `:derivable` one is kept unless `:discard-derivable t`.
  `plan-system-restore` / `restore-system (clock epoch &key
  require-exact rebuild timeout)` restore every affected store to the
  generation live at `epoch`, at generation granularity — the swap is
  the *generation* mechanism, and `snapshot`/`replay` remains the sole
  mechanism for content *inside* a generation (this does **not**
  supersede it; point-in-time rewind inside a generation is a separate
  follow-up). A retained generation frozen at or before `epoch` is
  exact; one frozen later is used anyway and reported `:exact nil`
  unless `:require-exact t` refuses instead. A `:derivable` store with
  no retained generation is rebuilt by a caller-supplied `(lambda (name
  graph) ...)`, cascading to any `:derivable` dependent whose edges
  point into the rebuilt store's tag (an `:authored` dependent is left
  alone and reported `:dangling n`). Every refusal — an authored
  generation gone, no rebuild callback, the store not open, a
  replicated/peer graph (v1 is plain-graph-only), an inexact result
  under `:require-exact`, or a stranded interrupted swap — surfaces as
  one `restore-refused-error` naming every `(store . reason)` before
  any rename happens, `:authored-generation-missing`
  `:no-rebuild` `:not-open` `:unsupported-graph` `:inexact`
  `:interrupted-swap`. A manifest (`(:restore t :requested ... :at ...
  :clock ... :stores (...))`) is written to `restore-<epoch>.manifest`
  and returned; `read-restore-manifest` reads it back with
  `*read-eval*` nil. `repair-interrupted-swap (clock name location)`
  fixes the one window `swap-in-shadow` (#170) cannot recover from
  itself — a crash between its two renames — by renaming the stranded
  generation back and journaling `:swap-aborted`; restore refuses to
  start against a store in that state and names the tool. (#171)

- Defining one class name in two stores with *different* slot sets now
  signals `divergent-node-type-redefinition` (a `style-warning`): both
  definitions name one CLOS class, so the last one loaded determines the
  slots and the earlier store's data becomes unreachable through the API
  (the GH #53 failure). Identical slot sets — the multi-store feature —
  stay silent. (#196)

- **A store's persisted type-ids are reconciled with the registry at open,
  or the open is refused** (#186). This is the invariant the rest of the unit
  assumed and nothing established. `instantiate-node-type` keeps a persisted
  id without telling the registry and mints a new one from a counter that has
  never seen that store's ids, so the ordinary upgrade — open an existing
  store under a fresh system directory, then ship one more `def-vertex` —
  minted an id the store already used and `update-node-type` overwrote it:
  every persisted node of the first type then materialised as the second,
  silently. `reconcile-schema-with-registry` now runs before the schema
  replay on every open. A type the registry has never seen, at an id nothing
  else claims, is **adopted** (a single-store deployment therefore needs no
  operator action at all); a type the registry gives a different id, or an id
  it gives to a different type, signals the new
  `graph-db:store-registry-conflict`, naming both sides and pointing at
  `registry-seed-from-stores`. It is also what makes the peer type table
  honest — the table is the registry while the wire carries store ids.

- **`graph-db:with-schema-frozen`** (#186) opens a store exactly as it stands
  on disk, replaying no schema and checking no ids. The supported way to
  *read* a store the registry contradicts — a class census, a backup, the
  before-and-after of an adoption run — which an ordinary open now refuses.
  Writes made through a frozen open go out under the store's own ids.

  **It may read such a store; it may not serve one.** `start-replication`
  signals the new `graph-db:frozen-graph-cannot-replicate` for a master,
  slave or peer graph opened frozen. Every transport puts raw type-ids on the
  wire, so a frozen hub would ship a type table built from the *registry*
  while its node heads carried the store's contradicted ids — and the damage
  would land on a remote peer, where no local guard can see it.

- **A replication handshake refuses a peer whose type registry disagrees**
  (#186). After `:auth-ok`, a device compares the hub's type table against
  this image's registry and signals
  `graph-db::peer-type-registry-conflict-error`, closing the session and
  naming every conflicting symbol package-qualified. Both directions are
  checked, because neither subsumes the other: *one name at two ids* (a node
  arriving under the hub's id would materialise as some other class here) and
  *one id at two names* (the hub's type is unknown in this image and its id
  already means a local type). This is deliberately not a reconciliation —
  agreeing at a handshake would mean rewriting every node of the losing type
  because a network event said so. A hub too old to ship a table sends no
  `:type-table` key and cannot be compared, so it is still trusted; that path
  is kept for pre-#186 hubs. See docs/vivace-graph-v3-doc.org, Chapter 16,
  "Type-ids on the wire, and the handshake that refuses a disagreeing peer".

- **The peer type-table encoder refuses a type-id the wire cannot carry**
  (#186). The registry assigns 32-bit type-ids while the table's `id` field
  is frozen at `(unsigned-byte 16)`. Previously only the reference *parser*
  enforced that, so a hub emitted a row its own parser could not read and the
  failure landed on the device. The encoder now signals at the hub, naming
  the type and the id. Widening the field is a change to a frozen external
  contract and is tracked separately as #199.

- **Adopting global type-ids on an existing system** (#186).
  `registry-seed-from-stores` seeds the type registry from stores that were
  each numbered from 1, and reports which of them must now be rewritten. It
  opens no graph: each store is read from its `schema.dat` and the allocation
  high-water mark in its `heap.dat` header. Stores are offered their ids
  **largest on disk first**, and each keeps every id it can, so the store
  that costs most to rewrite wins every contest — the cost of adoption is
  bytes replayed, not types moved. (Measured on a five-store system: 66
  vertex type names competing for 36 ids, and the store holding 59 of the 95
  types was among the smallest, so seeding by type count would have replayed
  ~4.9 GB instead of ~1.1 GB.) The returned `seeding-report` names the seed
  store, every id that moves, the stores to migrate, and any name a single
  store's history left holding **two** ids — a case no seeding policy
  exempts, since those must unify whichever store wins. See
  docs/vivace-graph-v3-doc.org, Chapter 17, "Adopting global type-ids on an
  existing system".

- **`migrate-graph` gains `:renumber-p`** (#186), default `nil`. `nil`
  preserves the source's type-ids exactly as #166 built it. `t` takes every
  type-id from the system registry instead, so a renumbered store's ids mean
  the same thing in every other store of the system; this is the migration
  half of the adoption procedure above. `migrate-graph` now returns
  `(values new-graph unified)`, where `unified` names each type whose several
  ids collapsed into one. #166's migration tests were renamed to say which
  mode they pin (`migrate-v1-graph-to-v3-without-renumbering`,
  `migrate-v2-graph-to-v3-without-renumbering`) — the type-id guarantee is
  mode-dependent now, and the renumbering path is the exact reverse of what
  they assert.

- **The image-level system clock** (#168). `open-system-clock` /
  `close-system-clock` open a durable, crash-safe epoch counter shared by
  every store attached to it, in place of each store's own per-graph
  `transaction-id` counter. `*system-clock*` defaults to `nil`; with no
  clock bound, `make-graph`/`open-graph` and every transaction-allocation
  path behave exactly as before #168. `make-graph` and `open-graph` gain
  `:system-clock` (default `*system-clock*`); attaching a store raises the
  clock above that store's own persisted history (its highest committed
  transaction id, and for a peer-graph, its pull-cursor too, since those
  are distinct number spaces) so the clock can never reissue an epoch that
  store has already used, and refuses while the store has an in-flight
  transaction. See docs/vivace-graph-v3-doc.org, Chapter 17, "The
  image-level system clock (optional)".

- **Epoch leases and the store lifecycle journal** (#168). `clock-lease-epochs`
  reserves a range `[start, end)` on a system clock and skips the clock past
  it, so a store being detached can allocate offline from its own range with
  no further coordination — the mechanism #170's shadow-generation swap will
  use. `journal-append` / `journal-records` keep a small append-only journal
  of store lifecycle events (`:create`, `:detach`, `:swap`, `:attach`,
  `:retire`) beside the clock's own counter file; `attach-to-system-clock`
  already appends an `:attach` record. `journal-records` reads with
  `*read-eval*` bound to `nil` — the journal is data and is never evaluated.
  Both are new, currently-unconsumed primitives that #170/#171 build a
  restore path on. See docs/vivace-graph-v3-doc.org, Chapter 17.

- **`peer-observe-epoch` observes the image clock** (#168). A pulled node
  carries the *hub's* commit epoch; when the pulling store has a system
  clock bound, that observation now raises the clock instead of the store's
  own `tx-id-counter` (which a bound clock leaves dead). Without a clock the
  original per-store counter path is unchanged. Consequence worth knowing:
  the image clock is therefore not purely local — a peer sync on one store
  can advance the whole image's clock, driven by another image's clock.

- **Cross-store read snapshots pin every participating store** (#168).
  `with-read-snapshot` composes by nesting, and each nested call now takes a
  read-epoch pin on its own graph's transaction manager for the snapshot's
  extent, so a cross-store composition ends up pinning every store it
  touches, not just the innermost or outermost one. Named cost: a long
  cross-store query delays reaping in every store it touched, for its full
  duration — the intended price of a shared instant across stores, not a
  regression.

- **Registration — binding a record's geometry to a registry's regions**
  (#138). `graph-db/spacetime` gains `register-geometry` and `register-node`,
  which turn a source's `:REGISTRATION` facet into one claim per region the
  subject overlaps. Registration is **partial and fractional, not boolean**: a
  point registers at fraction 1.0, a polygon at its share of each region by
  AREA, a line at its share by LENGTH — a line's area is zero, so an area ratio
  would give it 1.0 in every region it crossed.
  - **Both geometries are repaired with `geometry-make-valid` before
    intersecting, and `fraction` is clamped to 1.0.** An invalid ring can clear
    the spatial index's `intersects` refinement and then throw inside
    `GEOSIntersection`, which would refuse the *whole* subject and drop every
    region it genuinely overlaps — the host-dependent invalid-polygon case that
    partial coverage exists to report, turned into a total loss. The clamp
    holds `fraction`'s documented `[0,1]` contract — and is pinned by a
    DIRECT unit test on `%overlap-fraction`, because end to end it cannot be
    made to fire: with subject and region both repaired the intersection is a
    subset of the subject, so the ratio never exceeds 1 by more than float
    noise.
  - **`fraction` and `precision-m` join `+claim-shared-slots+`**, so every
    claim of every tenant carries them rather than a tenant declaring them in
    `:extra-slots`. A retrieval layer weighting expansion by overlap is
    domain-neutral and cannot know each tenant's accessor names. `precision-m`
    is a magnitude in METRES (or `nil`) and is **not** the `:space` facet's
    `:precision` keyword; `fraction` is a ratio defaulting to `1.0d0`.
  - **The `:REGISTRATION` facet carries a payload** where #132 stored an
    opaque value nothing consulted: `:registry` (which must name a
    `def-source` class, since a claim's object endpoint is
    `(object-namespace object-key)`), `:registry-namespace` (a KEYWORD),
    `:claim-class`, `:producer`, `:relation`, `:method`, `:rule-version`,
    `:precision-fn`, `:confidence-fn` and `:method-fn`. `:none` stays fully
    supported.
    ⚠ **`:method-fn` is REQUIRED, and that constrains the upgrade order.** A
    tenant already on an older engine must declare the key on every
    `:registration` facet — `NIL` where that source's method is a source-wide
    constant — and land that change *first*; taking this version before it
    fails `def-source` at MACROEXPANSION for every faceted class. Declaring it
    early is inert on the older engine, which accepts and ignores facet keys
    it does not know.
    `standing` is deliberately not a field: a registration is derived by
    computation, so every claim written carries `:inferred`.
  - **`geometry-geodesic-area`** (m², by spherical excess, holes subtracted)
    and **`geometry-geodesic-length`** (metres, haversine folded over
    consecutive vertices) are CORE geometry ops — neither needs
    `graph-db/geos`. Not to be confused with `geometry-area`, which returns
    SQUARED DEGREES and does need the add-on; a degree of longitude is a
    different distance at every latitude, so a ratio of two such areas is only
    accidentally right.
  - **A refusal is a first-class result.** Both functions return `evaluated-p`
    as a second value, and `(values nil nil)` means "the scan was never
    answered", never "no region here". Three things refuse: no GEOS for an
    extended geometry (the index falls back to an over-inclusive bounding box,
    so approximating would write false positives), a geometry GEOS rejects as
    invalid (which polygons those are is host-dependent), and an intersection
    whose kind this engine's `geometry` type cannot represent.
    `register-node` adds a fourth — a subject whose geometry is unset or
    unreadable. None of them signals, and the handler catches `geos-error` and
    nothing wider, so it cannot swallow a cross-graph node escape (#53).
  - **`register-node` is idempotent** on the full `def-unique` binary tuple,
    `producer` included, so a re-ingest updates its claim instead of doubling
    it; a region the subject merely TOUCHES has a zero fraction and is dropped
    rather than written. `:graph` is where the subject is read,
    `:registry-graph` where the regions live and the claims are written — only
    plain values cross between them. Manual: Chapter 18, "Registration:
    binding geometry to a registry".

- **The general ordered index is reachable from Prolog** (#102). Two *generating*
  predicates — `(find-by-slot ?node CLASS SLOT VALUE)` for equality and
  `(find-slot-range ?node CLASS SLOT START END)` for an ascending range — bind
  `?node` once per hit. Previously the index accelerated Lisp callers and was
  invisible to the query language: `node-slot-value/3` is a *filter*, not a
  lookup, so a query over an indexed slot generated candidates with `is-a/2`
  (every instance of the class) and tested them one at a time — O(instances)
  against an O(log n) index already maintained on every commit.
  - `?node` comes first, matching the other generating predicates
    (`find-within/3`, `find-near/5`) rather than the filtering `geo-*` ones.
  - A subclass argument resolves to the owning index; an unindexed slot
    **signals** (silence would make "no index" look like "no rows", and a scan
    fallback would make the cost unpredictable); a *declared but unbuilt* index
    correctly yields nothing.
  - Either range bound may be `nil` **or left unbound** for open-ended.
  - `find-slot-range` streams via `map-index`, so an early cut does not
    materialise the whole range.
  - Not included: making the **planner** index-aware, which is separate work.

- **Named schema declarations and retraction** (#139, #140). `def-index` and
  `def-unique` take an optional `:name`; a named declaration is identified by
  `(owner . name)` rather than `(owner . slot-names)`, so **re-declaring the name
  replaces it whatever the slots became**. Unnamed declarations keep slot-name
  identity and behave exactly as before. New `undef-index` / `undef-unique`
  withdraw a declaration by name or by slots; withdrawing something never
  declared is a no-op.
  - **Why naming, rather than an unregister keyed by slots:** a macro that emits
    schema on a caller's behalf cannot name what a *previous version of itself*
    emitted, so slot-name identity gives it no way to express "this changed
    shape". Both specs stayed live — the stale `def-unique` rejecting writes the
    current schema permits, the stale `def-index` built and maintained for
    nothing, with no retraction path anywhere in the image.
  - `def-source` and `def-claim-classes` now name every spec they emit (one
    unique for the former; two uniques and three indexes for the latter).
  - **Registration replaces in place**, so `*schema-index-metadata*` and
    `*schema-unique-metadata*` hold one entry per logical declaration rather
    than one per *evaluation* — both tables are scanned linearly and previously
    grew forever in a long-lived image that reloads schema.
  - **The sidecars are reconciled against the live schema at open.**
    Maintenance is spec-driven while reopen was sidecar-driven; those agreed
    only while a spec could never go away. Without this, a withdrawn index would
    be reopened, left unmaintained, re-saved at close, and still be *readable*
    via `index-lookup` — a stale index that answers queries, which is worse than
    the useless one retraction removes. Reconciliation fails safe towards
    keeping: positive evidence is required to drop a record, never the absence
    of evidence to keep it.
  - Not included: reclaiming a retired index's heap pages (#147).

- **`claims-by-producer`** (#145) — the non-destructive counterpart to
  `delete-claims-by-producer`, returning every live claim a producer wrote across
  both arities. Same contract as the sweep: parent claim class, the producer index
  (so O(matching), not a scan), `unknown-claim-family` on an unregistered class,
  and `NIL` for a producer that has written nothing. Swept claims are not
  returned. Fills the audit direction `claims-touching` cannot serve — that one
  answers only for an endpoint the caller already names, so it structurally cannot
  find a claim nothing justifies, which is the same orphan case the uniqueness
  constraint cannot catch. Purely additive; nothing existing changes behaviour.

- **Multi-slot (tuple) keys for `def-index` and `def-unique`** (#107). Both macros
  now accept a *slot list* — `(def-index claim (ns key rel) :app)`, `(def-unique
  claim (ns key) :app)` — giving an ordered index or a uniqueness constraint over
  the tuple, keyed left to right; a bare symbol still works unchanged, as the
  arity-1 case of the same machinery. Query a tuple index with a value list:
  `(index-lookup graph 'claim '(ns key rel) (list "ops" "e1" "at"))`.
  - `:canonicalize` on a multi-slot index takes a *positional list*, one entry
    per component (`nil` = identity); a single function designator still applies
    to a single-slot index exactly as before. A positional list whose length
    doesn't match the index's arity now **signals** rather than silently
    truncating or padding — nothing shipped relied on the old behavior.
  - **Footgun, pre-existing and unchanged by this work**: the arity check above
    applies only to a *list*. A bare function designator (`string-downcase`,
    not `(string-downcase nil nil)`) is legal on a multi-slot index too, and is
    silently applied to component 0 only — every other component stays
    identity, with no signal. Use a positional list, padded with `nil`, to
    canonicalize more than the first component.
  - `index-lookup` takes `:prefix t` for a value list shorter than the index's
    arity (a prefix scan); without it, a short list **signals** rather than
    silently returning a wider result than asked for. Too many components
    always signals, `:prefix t` or not, on both `index-lookup` and
    `index-range`.
  - **The null asymmetry, worth stating plainly**: an ordinary index *stores* a
    null component under a sentinel, so the row stays findable by a prefix scan
    of its populated components; a `def-unique` constraint instead *exempts*
    any tuple containing a null component, matching SQL's NULL-never-equals-
    NULL. Two rows agreeing on every populated component but both `nil`
    elsewhere therefore do not collide.
  - `def-unique`'s build is **strict** (signals on a pre-existing duplicate)
    only when a constraint is newly declared against an already-open graph;
    it is **tolerant** (logs and keeps the first) when reconciled at graph
    open, matching the existing single-slot `:unique` split — multi-slot
    extends that policy rather than introducing a new one.
  - The peer pull-apply paths (`apply-peer-authored-op`,
    `apply-peer-create-writes`) maintain multi-slot indexes and constraints the
    same as the local-commit path, since all three route through the same
    apply functions — verified directly rather than assumed, with dedicated
    peer-suite coverage.
  - **No rebuild and no on-disk storage-version change** for existing
    single-slot indexes or constraints — a single-slot index is simply the
    arity-1 case of the tuple machinery. Manual: Chapter 8, "Multi-slot (tuple)
    indexes and unique constraints".

### Fixed

- **`migrate-graph` no longer pollutes the type registry** (#186). Creating
  the destination graph ran `update-schema`, which interned every one of the
  graph's types and assigned them real ids; `migrate-graph` then installed
  the source's schema over the top, discarding those ids and leaving the
  registry permanently holding entries at ids no store uses. Opening the
  *source* had the same effect for any type declared in the image but absent
  from that store — and wrote a registry id into a store whose every other id
  was per-graph. The schema replay is now suppressed for both of
  `migrate-graph`'s opens, since it installs the schema it wants by hand in
  either mode; a `:renumber-p nil` migration therefore leaves the registry
  untouched, which is the only answer consistent with preserving the source's
  own ids. One consequence for the record: `migrate-graph` no longer rewrites
  the source's `schema.dat` at all.

- **`open-system-clock` let two processes both allocate epochs for the same
  system directory, silently** (#182). The image-level clock (#168) had no
  cross-process exclusion: two images opening one clock directory both read
  the persisted ceiling, both reserved a block, and both started issuing
  epochs from overlapping ranges — destroying the one property the clock
  exists to provide, that no two transactions in the system share an epoch.
  `open-system-clock` now takes an exclusive, non-blocking `flock(2)` on
  `system-clock.lock` (a sibling of `system-clock.dat` and
  `system-journal.log`) before touching the ceiling file, and signals
  `system-clock-in-use` (with a `system-clock-in-use-location` reader) when
  the lock is already held. Non-blocking is deliberate: a blocking wait
  would present as a startup hang with no diagnostic. `close-system-clock`
  releases by closing the fd — there is no `LOCK_UN` path — and the kernel
  releases the lock automatically if the holder dies, so a crashed process
  leaves no residue for the next opener to clean up.

  **No recovery step, deliberately.** The counter is already crash-safe:
  `%write-clock-ceiling` persists `ceiling + block-size` before any id in
  that block is issued, so a crashed process's successor simply resumes
  above the persisted ceiling and never reissues. A `.dirty`-style marker
  or other recovery path would force manual intervention for a condition
  the ceiling protocol already handles correctly, so none was added.

- **The memory-graph native image (`VGMI`) packed `type-id` at 2 bytes and
  truncated silently; format bumped to v8** (#187). `ni-uint` writes with
  `ldb`, so a `type-id` above 65535 lost its high bits with no signal — 70000
  was restored as 4464, yielding either a node built against the **wrong
  class** or a `NIL` type lookup. Six sites were affected: the node record
  (both the live-node and `LZNODE` arms, plus its reader) and all three index
  key codecs (`type`, `ve`, `vev`).

  Unreachable while type-ids were per-graph and handed out from 1, but #166
  widened the on-disk field to 32 bits and #186 makes ids global, so this was
  the last 16-bit narrowing on the path. It mattered more than the equivalent
  assumption on the replication wire (`peer-streaming.lisp`), which validates
  and **signals**: this one failed silently, and a memory graph's image is its
  **only** durable copy — the journal is cleared on every checkpoint.

  **v5, v6 and v7 images still open.** Record and key layouts are parsed
  positionally, so `%read-memory-image` selects the type-id width from the
  version and threads it through the record reader and all three key readers;
  reading a v7 image at v8's width would shift every field after the type-id.
  Writers always emit 4 bytes. The width is a defaulted parameter on each
  codec rather than a duplicated set of `*-v7` functions.

  `ni-type-id` replaces the bare `ni-uint` on every type-id write and
  **signals `memory-image-type-id-too-wide`** rather than truncating, so the
  silent-narrowing class of bug is gone and not merely this instance of it.


- **`recreate-graph` (restore/replay) minted ids from a per-store scalar,
  bypassing both the transaction manager and any bound system clock**
  (#168). Reached via `replay` (snapshot and backup restore) and
  `migrate-graph`. Under a shared clock this could reissue an epoch some
  other store had already committed at — exactly the collision a system
  clock exists to prevent. Restore now allocates through `tm-next-epoch`,
  which draws from the system clock when the graph has one and otherwise
  falls back to the store's own counter (unchanged behaviour with no clock
  bound).

  **Behaviour change, independent of any clock:** the watermark restore
  persists afterward is now the last id actually used, not one past it —
  the old code always wasted one epoch on the trailing `+1`, including on
  an empty snapshot, which bumped the watermark for zero work. This brings
  `recreate-graph` in line with `apply-transaction` (which persists the id
  it actually used) and a fresh transaction manager's own `(1+ (max ...))`
  re-seeding; it closes a gap that was always wasted, it does not shift
  any restored node's id. Anyone who read a restored store's persisted
  highest-transaction-id and expected it one past the last restored id
  will now see it one lower. Separately, under a bound clock, restored ids
  also stop being dense from a fresh store's own zero — they draw from the
  clock's shared, current position instead, which is the point of the fix.

- **`GEOSMakeValid` returning a `GEOMETRYCOLLECTION` refused the whole
  subject** (#163). A repair that splits its input across dimensions — the
  polygonal area plus the zero-width slivers the repair shed — comes back from
  GEOS as a `GEOMETRYCOLLECTION`, which `wkt->geometry` has no kind for, so
  `geometry-make-valid` signalled. `spacetime::%repaired`'s `ignore-errors`
  then handed back the **unrepaired** ring, `geometry-intersection` threw on
  it, and `register-geometry`'s `geos-error` handler returned
  `(values nil nil)` — losing every region the subject genuinely overlapped,
  the exact loss the repair was added to close.

  **`geometry-make-valid` now keeps the collection's polygonal components and
  returns their union**, which is what `GEOSMakeValid` callers are expected to
  do: the linear components are degenerate slivers, the polygons are the
  repaired area. Valid geometry is untouched — `GEOSMakeValid` answers it with
  a `POLYGON`/`MULTIPOLYGON`, which takes the same path it always did — and
  without the add-on the base method still signals
  `geos-required-for-operation`.

  **A repair with no area in it signals `geos-error`** rather than yielding an
  empty polygon. Nothing was repaired, and "covers nothing" is a
  *measurement*: `%overlap-fraction` reads a zero-measure subject as fraction
  1.0 in *every* candidate region, so fabricating one is the same fault
  inverted. `%repaired`'s contract — something usable, else the original — is
  what the caller wants there. ⚠ The test is on the **emptiness of the
  result, on both paths**, not on whether any polygonal component was found:
  `POLYGON EMPTY` has the type id of a polygon, so a component-count test alone
  passes it through inside a collection, and a *top-level* one is not a
  collection at all. No reachable input is known for either — `GEOSMakeValid_r`
  defaults to linework mode, which keeps degenerate linework as lines rather
  than collapsing it to an empty polygon, and the structure mode that yields
  empties is not bound — so covering both is defensive consistency, not a live
  bug; a guard with a gap in it reads as covered.

  Three bindings are new in `geos/geos-ffi.lisp`: `GEOSGeomTypeId_r`,
  `GEOSGetNumGeometries_r` and `GEOSGetGeometryN_r`. ⚠ `GEOSGetGeometryN_r`
  returns **internal storage owned by the parent collection** — unlike every
  other geometry the bindings hand back, it must NOT be destroyed. The fold
  over the extracted parts frees only the intermediate unions it creates
  itself.

  Measured on the deployed data that found it: 7 of 4,196 subjects took this
  path and lost every region. Regression tests cover the repair
  (`tests/geos/makevalid-tests.lisp`) and the registration it broke
  (`tests/spacetime/register-tests.lisp`).

- **Every `LOCAL-TIME:TIMESTAMP` before 2000-03-01 was silently corrupted on
  read** (#153). `SERIALIZE` writes `day-of` — which is negative before
  local-time's epoch — through `LDB`, but `DESERIALIZE-HELP` read it back with
  `DESERIALIZE-UINT64`, so a day of `-61` returned as `18446744073709551555`
  and the timestamp came back with a nonsense year. No error was signalled at
  write or at read.

  **Read-side only, so no migration is needed.** The bytes on disk were always
  a faithful two's-complement representation; only the read was wrong.
  Deploying the fix recovers every affected timestamp already stored. Anything
  that had already *derived* a value from a corrupted read is not recovered.

  `DESERIALIZE-UINT64` itself is untouched — the rest of the storage layer uses
  it for pointers, sizes and packet lengths, which are genuinely unsigned. The
  timestamp codec now sign-extends its `day` field alone; `sec` and `nsec` are
  normalised non-negative by local-time.

- **Multi-slot index/constraint defects found by the whole-branch review** (#107).
  All five were reproduced before being fixed, and each carries a regression test
  confirmed to fail against the unfixed code.
  - **A memory graph carrying any `def-unique` was unopenable after a clean close.**
    The checkpoint image's unique-index dump had no multi-slot branch — it wrote the
    singular slot name, which is `nil` for a tuple index — and the reopen fed that to
    the single-slot resolver, ending in `(fdefinition nil)`. Since the image is the
    only durable copy of a cleanly-closed memory graph (the journal is cleared at
    checkpoint), this was data loss. The dump now records the slot *list*, and the
    loader dispatches on its shape, exactly as the on-disk sidecar already did. An
    image written by the broken code is skipped with a warning and its constraint
    rebuilt, rather than failing the open.
  - **A lazy memory graph reopened with a `def-unique` silently absent** whenever the
    image did not carry it, because the open-time install sat inside the
    `(unless (lazy-p graph) …)` block. It now runs on the lazy path too — the same
    trade `rebuild-unique-indexes` already makes, since a constraint that stops
    enforcing is worse than materializing its owner's blobs. It scans per owner type,
    so unrelated classes stay unmaterialized.
  - **`regenerate-secondary-indexes` silently emptied every `def-index`-only index.**
    Its guard consulted only the MOP `:index` slots — and every multi-slot index is
    `def-index`-only, there being no MOP surface for a tuple — so the rebuild no-opped
    after the delete and an empty sidecar was persisted. Lookups then returned empty
    instead of signalling. The guard now consults the `def-index` registry the way its
    `:unique` counterpart already did, and `regenerate` runs `install` after `rebuild`
    as `open-graph` does, so a declared index whose owner has no live node is
    recreated rather than dropped.
  - **An all-null query prefix returned wrong answers.** The query-side key builder
    computed its "every component is null" gate over the components *given* rather
    than over the index arity, conflating an all-null prefix — a real query, since the
    write side stores a null component under a sentinel and the row does sit there —
    with "no key at all". A prefix lookup missed those rows and a range bound went
    open-ended. The write side was always correct.
  - **A failed strict `def-unique` left a half-built, live constraint.** The index was
    published before the scan and the strict path signalled on the *first* duplicate,
    so the constraint covered only the prefix scanned before the error and duplicates
    in the un-scanned tail committed unchecked. The strict signal is now deferred to
    the end of a complete scan, so the constraint left behind is whole (keep-first on
    the duplicate) and enforcing; a scan that dies for any other reason unregisters
    what it created, so the build can be retried.
  - The secondary and unique sidecar readers' `handler-case` now spans the per-record
    loop, not just `cl-store:restore`: a sidecar can deserialize cleanly and still
    hold a record shape this build does not know, and that must degrade to rebuild
    like a torn write rather than failing `open-graph`.

- **A failed snapshot no longer aborts `close-graph`** (#120). `close-graph` deregisters
  the graph from `*graphs*` and *then* snapshots, with nothing guarding the call — so a
  snapshot that signalled left every mmap open (heap, indexes, vertex/edge tables, vector
  segments), `.dirty` still on disk forcing recovery on the next open, and no way to reach
  the graph by name to retry. The on-disk data was intact the whole time.
  For a disk graph the snapshot is a *logical backup*; durability is the heap/lhash mmaps
  plus the transaction journal, so losing one snapshot only means the next `replay` starts
  from an older snapshot plus more journal. The close now completes and the failure is
  reported rather than swallowed: `close-graph` returns `(values graph snapshot-problem)`,
  logs at `:error`, and `warn`s once the teardown is done.
  The handler is on `serious-condition`, **not** `error`: SBCL's `heap-exhausted-error` is
  a `storage-condition`, which is not an `error` subtype, and heap exhaustion on a large
  graph is the failure this exists for (#119). Application code guarding a snapshot with
  `(handler-case … (error (e) …))` has the same gap.
  `snapshot` reports integrity problems by *returning* `:data-integrity-issues` rather than
  signalling, and `close-graph` discarded its return value entirely — so such a graph closed
  with no snapshot taken and no indication of it. That is now the same second value.
  Deliberately unchanged: the three `save-*-index-roots` calls above the snapshot still
  abort the close. Those sidecars write atomically (temp + rename, #63), so a failure leaves
  the *previous* sidecar naming the *previous* roots; closing past that and clearing `.dirty`
  would let the next open adopt roots that no longer match the index, with no recovery pass
  to catch it. A missing snapshot costs replay time; a stale index root is silently wrong.
  The memory-graph path is also unchanged — it overrides `snapshot` to `nil` and checkpoints
  in a `close-graph :before` method, where failure *should* be fatal because the image is
  that graph's only durable record.

- **A slot mutation made after `MAKE-<TYPE>` in the same transaction was
  discarded** (#135). `MAKE-<TYPE>` serializes `BYTES` once at construction;
  a `SETF` between construction and commit updated `DATA` alone, and
  `MAYBE-INITIALIZE-BYTES` only fills an *empty* `BYTES`, so the
  construction-time value was what persisted. The value read back correctly
  for the rest of the session — the node cache serves `DATA` — and came
  back `NIL` after reopen. The `tx-update` path had always re-serialized
  for this reason; the create path never did.
  The fix went through two iterations, caught by a subsequent whole-branch
  review: refreshing `BYTES` in `APPLY-TX-WRITE (tx-create)` fixed a disk
  graph's own heap, but `%COMMIT` serializes the durable record (the `.txn`
  file, and — for a graph that journals its own feed — the replication log)
  in `PREPARE-TX-PERSISTENCE`, which runs *before* `APPLY-TRANSACTION`. So
  the journal and replication log still carried the pre-mutation bytes,
  permanently, no crash required — worst on a memory graph, which keeps
  every committed `.txn` as its durable journal until a clean-close
  checkpoint (the Android/ECL production backend). The refresh now runs in
  `PREPARE-TX-PERSISTENCE`, over the transaction's create-set, before that
  record is written; `APPLY-TX-WRITE (tx-create)`'s own copy was removed,
  returning that apply path to master's shipped behavior, which never
  re-serialized there either.

- **`COPY` of a node created in the same transaction corrupted the graph**
  (#135). It built a `tx-update` whose `OLD-NODE` was a pending create.
  The transaction committed, the graph closed, and `OPEN-GRAPH` then
  *succeeded* — the damage was in the node, not the graph: reading a data
  slot back signalled `DESERIALIZATION-ERROR` (`Deserialization failed
  for #(0 0)`). The exact mechanism is not established — an earlier
  explanation (a race with `ARCHIVE-NODE-VERSION`) was disproven by
  tracing the apply order, and no replacement has been confirmed. It now
  signals the new `COPYING-UNCOMMITTED-NODE` at the `COPY` instead of
  committing.
  The create-set membership check this guard (and the slot-mutation guard
  below) relies on was itself keyed by node id, not node identity — any
  instance carrying a re-created id (`MAKE-<TYPE>` accepts `:ID`) passed,
  letting exactly the shared-cache mutation this branch exists to stop
  through. Both guards now check by `EQ` against the create-set's
  registered node.

- **`interface.lisp` was missing an ASDF dependency on `transactions`**
  (#135), the file that defines `%COPY`, `COPYING-UNCOMMITTED-NODE` and
  `NODE-CREATED-IN-TRANSACTION-P`, all used by `COPY` above. The gap
  predates this branch — master's `interface.lisp` already called
  `UPDATE-NODE` (also defined in `transactions.lisp`) from `SAVE` — and it
  built only because `graph-db.asd` happens to declare `transactions`
  earlier in the component list; `graph-db/core`'s `:depends-on` now says
  so explicitly.

- The schema's bare (keyword) type-name lookup was package-blind: two
  same-named types in different packages silently clobbered one alias
  entry, and REST/DSL callers got whichever class was defined last. A bare
  name now resolves only when unique and signals
  `ambiguous-node-type-name` otherwise; the alias key is no longer
  written, and stale aliases in old `schema.dat` files are ignored.
  (#190)

- A torn final record in the system-clock journal (a power loss
  mid-append) made every record unreadable, since the reader signalled
  on the incomplete form. The reader now drops a torn tail — truncating
  it atomically and signalling the `system-journal-torn-tail` warning —
  and returns the intact history; damage anywhere other than the tail
  still signals, as `system-journal-corrupt`. The writer is unchanged:
  per-record fsync was considered and rejected in the issue. (#191)

### Changed

- **BREAKING: a `make-<type>` constructor's `:graph` default is now the
  class's declared store, not the ambient `*graph*`** (#167). The
  trailing argument to `def-vertex`/`def-edge` is documented from here
  on as the class's *default store*; omitting `:graph` places the node
  there, not wherever `*graph*` happens to be bound at the call site.
  If that default store is not open and no `:graph` was passed, the
  constructor now signals the new `default-store-not-open-error`
  (naming the class and the store) rather than silently writing into
  `*graph*` — placement determines recovery policy (which store's WAL,
  backup schedule and detach boundary a node falls under), so a quiet
  substitution would change a node's durability story without saying
  so. Single-package/single-store code is unaffected: there, `*graph*`
  already *is* the declared store on every call. The behaviour change
  reaches only code that relied on `*graph*` differing from a class's
  declared store to place nodes elsewhere without passing `:graph`.
  `lookup-<type>` and the generic `make-vertex`/`make-edge` keep their
  existing `*graph*` behaviour; they take ids or explicit types, not
  class policy.

- **BREAKING: peer wire protocol bumped 1 -> 2; a v1 device is now
  refused, not misparsed** (#206, #201). This is a wire-generation
  change — every peer device and hub must move together. The v2
  contract, in four points: (1) the peer wire now carries v3 node
  heads (33-byte vertex / 73-byte edge, #166's on-disk format) instead
  of the old v1 layout; (2) the type table's `name` and `supers`
  fields are downcased, **package-qualified** names
  (`package:symbol`), so two same-named types from different packages
  no longer collide on the wire (#201); (3) the type table the hub
  ships in `:auth-ok` is now **scoped to the replicated store's own
  schema**, closure-completed over `supers` so no row's superclass
  reference dangles; (4) the device auth plist **must** carry
  `:peer-protocol-version` — absent (a v1 device) or mismatched
  refuses the connection with `peer-protocol-mismatch-error`, checked
  hub-side before the schema-compatibility gate and before any
  mutation. A stale-but-present node-head size is refused too
  (`node-head-size-mismatch-error` in `transactions.lisp`), as defense
  in depth below the version gate. The wire *grammar* (4-field
  `kind,id,name,supers` type-table rows; `:` still unreserved) is
  unchanged. Coordinates with a device-contract issue in a
  private downstream repository.

- **The hub resolves its type registry on the thread that starts
  replication** (#186). A hub serves each device connection on a new thread,
  and a new thread does not inherit dynamic bindings, so a session calling
  `ensure-type-registry` read the *global* `*system-directory*` — `nil`, so
  auth-ok failed on every connection and the device saw a closed socket, or
  worse, another system's directory. `start-replication` now captures it on
  the caller's thread (`peer-type-registry` on the graph).

- **A store that owes a renumbering says so at open** (#186). An id the
  store occupies but its own name lookup no longer returns — orphaned
  metadata, with nodes still on disk under it — is tolerated when it sits at
  or below the registry's high-water mark, and now emits a `log:warn` naming
  the type and both ids instead of passing silently. Above the mark it is
  still refused: the registry would hand that id to another type and there is
  no way to reserve it. The tolerance is a policy choice about
  already-orphaned metadata rather than a proof of safety — see #202.

- **Seeding breaks a size tie on the store location** (#186).
  `registry-seed-from-stores` ranked stores by heap high-water mark with a
  `sort` that is not required to be stable, and equal marks are ordinary
  (fresh or empty stores), so two images could rank one store set differently
  and seed two different registries.

- **The out-of-process harnesses set a system directory** (#186). Every
  script under `tests/replication/`, `tests/peer-replication*/`, the
  profiling modules and the `example.lisp` / `test.lisp` / `test-mop.lisp`
  scratch files called `make-graph` without one and had been failing
  outright since a system directory became mandatory; none of them is in the
  FiveAM suite, so its green hid this. Each peer harness process now takes
  its *own* system directory under `REPL_WORK`, which is what makes them
  faithful: hub and device are separate images with separate registries that
  agree because both evaluate one `schema.lisp`.

- **The peer type table is the image's type registry, not one graph's
  schema** (#186). The `:type-table` string the hub ships in its `:auth-ok`
  plist now names every type this system has assigned an id, because type-ids
  are image-level and a device may be sent an id belonging to any store.
  `peer-type-table-string` takes a registry (defaulting to this image's)
  rather than a graph. The wire *grammar* is unchanged — it is a frozen
  external contract parsed by non-Lisp peers — only what fills it. Two
  consequences, both intended: a type the hub's own graph does not
  instantiate still appears in the table, and a type name that cannot be
  encoded now fails every device connection in the image rather than only
  sessions for the store that declared it. A third consequence is not
  intended and is tracked as #200: a registry entry whose class this image
  never loaded emits an empty `supers` field, which the wire cannot tell
  apart from a type that genuinely roots at `vertex`/`edge`.

- **The downcased-name collision error names the packages, and no longer
  advises a rename** (#186). Pooling every store's types into one table
  widened that collision surface: two types that never shared a schema now
  share one namespace, and same-named symbols from two packages are no longer
  exotic. The error prints both symbols package-qualified — the package is
  the only thing that distinguishes them — and says the fix is a retirement
  or rename, which for a type with nodes on disk is a store migration rather
  than an edit.

- **The renumbering migration mints in a deterministic order** (#186).
  `renumber-schema` iterated survivors with `maphash`, so two images
  renumbering one store into two empty registries could assign different ids
  — a disagreement the new handshake guard would then refuse, though nothing
  about the two systems actually differed. It now mints in package-name then
  symbol-name order. This makes a single migration reproducible (and so
  verifiable by re-running it); it is *not* a substitute for distributing the
  registry, and images that opened different stores still disagree.

- **BREAKING: type-ids are assigned system-wide, and a system directory is
  now mandatory** (#186). `graph-db:*system-directory*` names the directory
  holding this system's shared state; type-ids are assigned there, in an
  append-only registry (`type-registry.log`) keyed on the package-qualified
  type name, in place of each graph's own counter. One type name therefore
  means one id in every store of the system, and no two names share an id.
  Vertices and edges remain separate id spaces.

  **The special has no default and is required.** `make-graph` and
  `open-graph` signal the new `graph-db:system-directory-required` when it is
  `nil`. There is deliberately no per-graph fallback: two id regimes drifting
  apart unnoticed is the failure the registry exists to prevent, and a
  fallback would make the divergence invisible. Set it once, from your
  application's configuration, before opening anything:
  `(setf graph-db:*system-directory* "/var/lib/my-system/")`.

  Existing stores keep the ids already written into their nodes — reopening
  one replays its persisted schema and does not renumber. Adopting the
  registry for a system whose stores were numbered independently is the
  seeding-plus-renumbering procedure added below.

  A store's type-ids are now **sparse**: it holds the ids of its own types,
  wherever those landed in the system's numbering, not a dense run from 1.
  Code that enumerated types by counting from 0 to the schema's `next-*-id`
  must enumerate the schema's actual ids instead; `gc.lisp`'s mark phase did
  exactly that and now uses `list-vertex-types`/`list-edge-types`. The type
  index is sized by the highest id a store holds rather than by how many
  types it has.

- **BREAKING: a node class may now be defined for more than one graph**
  (#186). The cross-graph name check existed only because type-ids were
  per-graph; with a system-wide id space it has no job, so it and its call
  are gone. `duplicate-node-class-error` is no longer signalled by anything.
  The condition remains exported so existing handlers still compile. Note
  that both definitions define the *same* CLOS class, so the last one loaded
  determines its slots — keep them identical, or use different type names.
  See the manual, Chapter 17, "Class names are global, and one class may
  serve several stores".

- **The temporal algebra now lives in its own library**,
  [cl-temporal-extent](https://github.com/kraison/cl-temporal-extent) (#159).
  Bounds, extents, the Allen relations and the standing vocabulary never
  depended on the graph — the only occurrence of `graph-db` in any of those
  files was the `in-package` form — so they are now usable without loading a
  database engine. `graph-db/spacetime` depends on the library and keeps the
  claim record, the source-onboarding contract and endpoint resolution.

  **No consumer needs to change.** `graph-db.spacetime` `:use`s the new
  package and re-exports every symbol it previously exported, so code
  written against `graph-db.spacetime:make-interval`,
  `graph-db.spacetime:+standings+` and the rest compiles unchanged. The root
  condition keeps the name `spacetime-error` for the same reason.

  922 of the spacetime suite's 1169 checks moved with the code; the
  remaining 247 are the claim and source layers, and 247 + 922 accounts for
  all of them.


- **Writing a persistent slot now requires a node the current transaction
  may mutate** (#135) — a copy registered by `COPY`, or a node created in
  that same transaction. Anything else signals the new
  `MUTATING-UNREGISTERED-NODE`. The case this matters most for is not in
  the issue: `lookup-*` returns the **shared cached instance**, so `(setf
  (slot (lookup-thing id)) v)` mutated state every other reader and
  thread could see, was never persisted, and read back correctly until
  restart — wrong and invisible until a restart exposed it. Ephemeral
  and meta slots are unaffected; the guard only ever sees persistent
  slots.
  `MARK-DELETED` is deliberately exempt from the `COPY` half of this
  guard — it copies internally, and create-then-`MARK-DELETED` in one
  transaction was measured to work correctly before this change and
  still does.
  A consequence found while installing the guard: redefining a class to
  add an `:initform` persistent slot while instances are live made a
  plain *read* signal. CLOS runs `UPDATE-INSTANCE-FOR-REDEFINED-CLASS`
  lazily on the next slot access to an obsolete instance, and that wrote
  the new slot's initform through this same guarded path — on the shared
  cached node, with no transaction bound and nothing registered.
  `*INITIALIZING-NODE*` is now bound around it, matching
  `CHANGE-NODE-CLASS`; this never shipped, so it is not a user-facing fix,
  only a defect this branch introduced and removed before release.
  Both halves of the guard (the `SETF` check and `COPY`'s create-set
  check) treated a non-`TX` `*TRANSACTION*` — e.g. a `RESTORE-TRANSACTION`
  during snapshot replay — as `NO-APPLICABLE-METHOD` rather than behaving,
  since `COPIES` and `CREATE-SET` are readers on `TX` alone. Both now test
  `(TYPEP *TRANSACTION* 'TX)` first, matching `CREATE-NODE`'s existing
  guard, and trust a non-`TX` transaction unconditionally.
  Not addressed here: `SLOT-MAKUNBOUND` semantics are unchanged on both
  backends, including the pre-existing divergence where an `:initform`
  slot resurrects as its default after reopen on a disk graph but stays
  unbound on a memory graph. That gap is out of scope for #135 and is
  getting its own spec.

- **`type-id` widened from 16 to 32 bits; on-disk storage format bumped to
  v3** (#166, unit 1a, task 1). Every place `type-id` was written or typed
  widens together (no useful intermediate state): the node head (2 -> 4
  bytes; head grows 31 -> 33, edge head 71 -> 73), `ve-key` (18 -> 20
  bytes) and `vev-key` (34 -> 36 bytes), the CLOS `type-id` slot, and the
  schema's `next-vertex-id` / `next-edge-id` counters. Type-ids remain
  **per-graph** — no global registry, no distribution change; that is a
  separate issue (#186).
  A v1 or v2 graph cannot be opened directly by this build — `open-graph`
  signals, naming the version found and the version expected and pointing
  at `migrate-graph`, rather than silently misreading a 2-byte type-id as
  4 (which would otherwise corrupt every subsequent field in the head,
  and every adjacent record via the widened `ve-key`/`vev-key`).
  `deserialize-node-head-v2` (a byte-for-byte copy of the prior 31-byte
  reader) lets `migrate-graph` read a v2 source; see the next two entries
  for the type-index sizing this widening required and the migration
  path itself.

- **The type-index no longer pre-allocates a slot for every possible
  type-id** (#166, unit 1a, task 2). At the old 16-bit ceiling that cost
  ~1.1 MB per index per store; at the widened 32-bit ceiling the same
  scheme would cost ~73 GB. A type-index now starts sized for 4,096
  types and grows by doubling, in place — the mapping's base address
  never moves, so a concurrent reader is never at risk from a grow.
  Locking changed too: one mutex per type-id (65,536 of them per index
  per store, regardless of how many types were in use) is now 256 fixed
  stripes selected by `(mod type-id 256)`. **This is a real behaviour
  change, not a pure optimization** — two type-ids that land on the same
  stripe now serialize their pushes and removes against each other,
  where before they never contended.
  Fixed in passing: `gc.lisp`'s mark phase read the type-index's cache
  directly, which was only safe while that cache was eagerly populated
  at open. Under the new lazy population this marked nothing for a type
  not yet touched this session, and `gc-heap`'s sweep then reclaimed
  those nodes as garbage on the very first reopen after this change —
  caught before release by a dedicated close/reopen/gc test, not by any
  pre-existing coverage.

- **`migrate-graph` now carries a v1 *or* v2 graph to v3 through one
  version-detecting path** (#166, unit 1a, task 3). It reads the source's
  own stamped storage-version byte and opens it with the matching head
  reader, so the same call handles either source version — no second,
  parallel migration function.
  **Corrected a false claim in `migrate-graph`'s own docstring**: the
  source directory is not left byte-for-byte untouched. Producing the
  snapshot requires opening the source, and that open unconditionally
  rewrites `schema.dat` (same content, re-serialized — type-ids
  unaffected) and creates one new, empty `tx/replication-*.log` file.
  Those are the only two files that change; the source's data — its heap
  and every vertex/edge/index table — is untouched, and a pre-#166
  engine can reopen the source directly afterward and read every node
  with its type-ids intact. That is the actual rollback story
  (repointing at the old directory, not restoring from a snapshot), and
  it was verified by reopening a post-migration source with a genuine,
  unmodified old-version engine rather than assumed from the (now-fixed)
  docstring.
  A migration needs roughly 2x the source graph's disk space while it
  runs (source + intermediate snapshot + new graph), and every engine
  that will subsequently open the migrated graph — not just the one
  performing the migration — must already be built from a #166-or-later
  checkout.

## [3.0.0] - 2026-08-09

> **MAJOR.** Per this file's SemVer preamble, MAJOR is mandatory here on two
> independent grounds: the spatial-index changes below are a breaking public-API
> change *and* an on-disk format bump (the spatial sidecar goes to format v5, and
> the memory-graph image to v7). Existing on-disk graphs still open — the spatial
> index re-derives itself automatically at first open — but stale call sites and
> old Prolog arities do not.

### Added

- **Multi-graph support is now a defined, enforced contract** (#53). Running several
  graphs in one image was previously a configuration that mostly worked; it now has
  stated semantics and tests. See the manual, "Multiple Graphs in One Image".
  - A read-write transaction belongs to exactly one graph. Touching a node whose home
    graph differs — read or write — signals the new `cross-graph-transaction-error`.
    Previously a cross-graph read inside a transaction silently returned `NIL` for a node
    that exists, indistinguishable from "no such node".
  - Read-only snapshots are per graph and compose, so a cross-graph query holds one
    snapshot per participating graph. There is deliberately no single instant across
    graphs.
  - Nodes carry their home graph, so a node's heap resolves through its own graph rather
    than the ambient `*graph*`. A node read from another graph previously dereferenced its
    offset in the *wrong* memory-mapped file.
  - Node class names must be unique across all graph schemas; a collision signals the new
    `duplicate-node-class-error`. Previously the second definition silently replaced the
    first class's slots, leaving the first graph's stored data unreachable through the API.
    Redefining a type under the same graph name is unaffected.

- **Vector segment: a dense on-disk index for `:vector-index` slots.** A slot
  declared `:vector-index t` in `def-vertex`/`def-edge` gets a dedicated
  mmap vector segment, maintained automatically by the transaction apply path
  (create/update/delete) — no parallel write path or cache to keep in sync.
- `vector-search` (graph, class-name, slot-name, query-vector, k) — top-k
  nodes of `class-name` (and its subclasses) by cosine similarity against
  `slot-name`'s vector segment, as `(score . node-id)` conses. Returns `nil`
  when no segment exists yet (declared-but-never-written slot).
- `segment-scan` and `segment-score-subset` — lower-level segment query
  primitives (`vector-search` is built on `segment-scan`).
- `rebuild-vector-segment-batched` (graph, owner-name, slot-name &key
  batch-size progress-fn) — additive, resumable, batched (re)population of a
  `:vector-index` segment from live nodes; skips ids already present. The
  migration path for a corpus written before the slot was declared
  `:vector-index`, distinct from crash recovery's `rebuild-vector-segment`
  (full drop-and-rebuild), which `restore-vector-segments` still uses.
- `vector-segment-capacity-exhausted` — an exported condition (readers
  `vsce-owner`, `vsce-slot`, `vsce-path`, `vsce-required`, `vsce-reserved`,
  `vsce-needed-bytes`, `vsce-reason`) signalled when a vector segment must grow
  past its mmap reservation and cannot relocate to a larger one — see the
  "Changed" entries below for when that can still happen and what its report
  now advises.
- **Spatial index — a per-`(owner . slot)` index registry.** The graph's single
  spatial index becomes a registry of per-declaring-class, per-geometry-slot
  indexes, mirroring `:unique` / `:vector-index` / `:index`. `spatial-indexes`
  (graph accessor) is the registry keyed `(owner-name . slot-name)`, and
  `spatial-index-for` (graph, owner, slot) reaches one index. One spatial index
  is created per declaring class per geometry slot, lazily, on the first
  geometry-valued insert. A geometry slot on a *mixin* gives its subclasses ONE
  shared index — separated at query time by the required type filter, not by
  storage — which is narrower than "per class"; a class that overrides
  `node-geometry` is indexed under `(owner . NIL)` and is still scopeable by name.
  Motivated by a downstream application team's spatial-index change request
  (CR-1).
- **`:spatial-precision` slot option — per-index geohash precision.** A geometry
  slot may declare `(slot :type geometry :index t :spatial-precision N)`; that
  index is built on an `N`-level geohash grid instead of the graph default (7).
  This is the *only* precision-declaration surface (there is deliberately no
  separate per-index declaration macro). Changing a declared precision rebuilds
  that one index automatically at open (bounded to the owner's nodes), because a
  mixed-precision index would silently miss on query.
- **`audit-spatial-slots` (graph)** — a read-only, exhaustive sweep that reports
  every class carrying more than one geometry-valued indexed slot and names the
  winning slot, for wiring into a schema test suite (see the inert-slot warning
  under Fixed).
- **`geometry-empty-p` (g)** — true when a geometry holds no coordinates, i.e. the
  EMPTY geometry of its kind (the kind is preserved: an empty polygon is still
  `:polygon`). This is how a caller tells "nothing there" from "could not compute":
  an empty result is a real answer that a spatial op returns normally — the
  intersection of two disjoint polygons is empty — while a genuine failure signals.
  Testing `geometry-coordinates` yourself is not equivalent: the kinds do not
  represent emptiness alike (an empty linestring's coordinates are a zero-length
  vector, the rest are `NIL`), and a polygon or multipolygon can hold its emptiness
  one or two levels down. See #105.
- **New spatial maintenance and query entry points.** `rebuild-spatial-indexes`
  (all indexes, the migration/repair sweep), `regenerate-spatial-index`
  (one `(owner slot)` index — the manual recovery for a degraded index),
  `regenerate-spatial-indexes` (all — the spatial half of an index-backend
  switch), and `install-spatial-indexes` (adopts a changed declared precision at
  open; creates nothing). Per-index introspection: `spatial-index-max-cells`,
  `spatial-index-precision-counts`, `spatial-index-coarsest-precision`.
- **Prolog: scoped spatial functors `find-within/3`, `find-intersects/3`,
  `find-near/5`, `find-nearest/5`.** The scope rides in second position
  (`(find-near ?node scope lat lon radius)`); it accepts a class symbol, a list
  of class symbols, or `:all`, and type-filters the yielded nodes, so the `is-a`
  goal these queries once needed is gone.

- **General ordered indexes — index a slot by its value (`:index` / `def-index`).**
  The non-unique counterpart to `:unique`, built on the same machinery. Annotate a
  slot with `(slot :index t)`, or `(slot :index string-downcase)` to index a
  canonicalized value; or declare it away from the class with
  `(def-index user email :social-app :canonicalize string-downcase)`, which is
  declarative and idempotent like `def-view` and may even be evaluated before its
  graph exists. Query with `index-lookup` (equality), `index-range` and `map-index`
  (ordered ranges). An index on a class covers that class *and its subclasses*,
  rooted where it is declared. Maintained on the commit path and durable — its root
  is persisted in a sidecar and reopened by address, not rebuilt by scanning every
  node at open — on either ordered-map backend. Admin entry points:
  `rebuild-secondary-indexes`, `regenerate-secondary-indexes`. Manual: Chapter 8,
  "General ordered indexes".
  - *Not yet reachable from Prolog* — there is no index-backed generator predicate,
    so a Prolog query still generates candidates by type and filters them. Tracked
    in #102.

- **`:spatial-index-backend` — choose the ordered-map backend for spatial indexes
  independently of the rest of the graph.** A graph can keep `:index-backend
  :bplus-tree` for views and `:unique` while running spatial on the skip list,
  which measurements favour for spatial workloads (#91).

- **`:ephemeral` slot option now works** (#90). A slot declared `:ephemeral t` is
  per-instance state that is never written to disk — ordinary CLOS storage, absent
  from everything the node serializes. It had no effect at all previously: such
  slots were categorized persistent and stored like any other, and
  `ephemeral-slot-names` returned `NIL` for every node class. Nothing declared
  `:ephemeral` anywhere, so no existing graph changes. Give ephemeral slots an
  `:initform`: an unset persistent slot reads back as `NIL`, but an unset ephemeral
  slot is an unbound CLOS slot and signals. Manual: "Persistent, ephemeral and meta
  slots".

### Changed

#### Performance

- **A scoped spatial query now costs its results, not the whole index's
  population** (#104). Every candidate id the index returned was materialized into a
  live node *before* the scope's type filter could run, because that filter took a
  node and called `typep`. Where several classes share one index — the normal
  outcome of declaring a geometry slot on a mixin, and what
  `class-spatial-index-keys` documents — a scoped query therefore paid for every
  class in the index. Measured on a 296,932-point shared index: 206 results cost
  120 ms and 29,739 results cost 126 ms, while the same query against a per-class
  index of 5,004 points cost 18 ms. Cost tracked candidates, not answers, so the
  idiomatic modelling choice was the one that produced the floor.
  Each index entry now carries its node's type tag (its type-id plus a kind bit),
  and the scope's admitted tag set is applied *inside* the range scan: a candidate
  outside the scope is never deduped, never consed and never materialized. The
  dedup table is also created once per query and threaded through every index
  scanned, rather than one per index plus a second one over the results.
  `typep` still runs on the survivors and remains authoritative — the tag set is
  only ever a conservative pre-filter, skipped entirely for `:all` and for an
  untagged (pre-#104) entry.
  *Migration:* the spatial sidecar goes to **format v5** and the memory-graph image
  to **v7** (native) / **v5** (cl-store); both re-derive the spatial indexes from
  live nodes at first open. An index that somehow arrives untagged still answers
  correctly, just at the old cost.

- **A view's map/reduce source is compiled once, not once per node** (#89).
  `add-to-view` called `compile-view-code` on every node addition, and that
  read-from-string'd and eval'd the source unconditionally — invoking the reader and
  the compiler once per view per node to rebuild functions that had not changed.
  Measured on 2,000 vertices with one map-reduce view: **~3.6x faster writes and ~85%
  less allocation** (0.90 -> 0.25 ms/node, 227 KB -> 34 KB per node), on the write path
  every ingest pays. Memoized on the source, so a redefined view still recompiles.

- **Point-in-polygon no longer boxes every coordinate** (#86). The packed
  double-float path was allocating a fresh boxed float per coordinate; type
  declarations on a private kernel, with coercion at the public boundary, removed it.
  47 KB per call -> 0, and one profiler workload went from 300.6 MB to 33.1 MB.

- **Slot categorization is computed once per class, not per slot access** (#87).
  `persistent-p` / `ephemeral-p` / `meta-p` answers are fixed once a class is
  finalized, but the name lists were walked and freshly consed on every access —
  roughly 28 rebuilds per node materialized, 26.4 MB of throwaway lists in one
  profiler workload. Now cached per class, invalidated on redefinition.

- **The B+ tree stops re-reading the leaf page its descent just read** (#97).
  `%bpt-descend-leaf-addr` read the leaf to test its flag and discarded the buffer, so
  every caller immediately re-read the same page — one wasted full-page copy per point
  lookup, insert descent, delete descent and range-cursor open. Saves ~10 KB per
  spatial query at the measured shape. The larger cause — no page cache across a
  query's covering cells — remains open in #97.

#### Other

- **`*TRANSACTION*` is `NIL` inside a read-only snapshot** (`with-read-snapshot`,
  and `select`/`do-query` with `:snapshot t`). A snapshot now populates the new,
  exported `*read-snapshots*` instead of binding `*transaction*`, so code that
  read `*transaction*` to detect "am I inside a query" sees `NIL` there. Call
  the new exported `read-transaction` (&optional graph) to ask which transaction
  a read of a given graph actually resolves through — the read-write
  `*transaction*` when it covers that graph, else that graph's read snapshot,
  else `NIL`. Second-order effects of the same change: inside a snapshot,
  `copy` now signals `no-transaction-in-progress-warning` instead of silently
  joining the snapshot, `commit`/`rollback` now signal
  `no-transaction-in-progress` instead of no-op'ing, and `make-<type>` /
  `mark-deleted` now auto-wrap their own real, committing transaction instead of
  joining a snapshot that was never going to commit — a correctness fix, but a
  visible behavior change for any code relying on the old silent join.

#### Storage growth and segment behaviour

- **A vector segment now grows its reservation *in place* before falling back to
  relocating.** On exhaustion `%seg-ensure-reservation` first tries to claim the
  address range immediately after the current window
  (`extend-reservation-in-place`, `mmap.lisp`): one `mmap`, `m-pointer` never
  moves, nothing is copied or re-mapped, and no reader can observe anything at
  all.
  **How often it actually fires: less than the design assumed.** Measured with a
  production-sized (16 GiB) reservation on Linux 5.15 and 4.15, the claim failed
  at every size tried, because the default top-down `mmap` allocator places a
  `mmap(NULL, …)` window flush against the bottom of the existing mappings —
  `libssl.so.3` sat at the window's exact end on both hosts — so the range
  immediately *above* a newly created window is occupied by construction. The
  legacy bottom-up layout behaved identically, and Darwin likewise. It succeeds
  only for a window that happens to sit below a hole. Relocation (the entry
  below) therefore remains the workhorse; this is an opportunistic saving that
  costs one `mmap` on an already-rare path when it misses.
  The claim passes `MAP_FIXED_NOREPLACE` where the constant exists (Linux
  4.17+), which makes the kernel reject cleanly instead of placing the mapping
  somewhere useless. **The safety property is not that flag**, which older Linux
  and Darwin simply ignore, leaving the address an advisory hint: it is the
  unconditional post-hoc check that the address returned is exactly the address
  requested, with a `munmap` and a fallback when it is not. Plain `MAP_FIXED` is
  never passed and must never be added — it would evict whatever occupies the
  range. (Measured, since an earlier revision of the design asserted the
  opposite: Linux 5.15 honours the flag and returns `EEXIST`; Linux 4.15 ignores
  it and places the mapping elsewhere; in neither case is the occupant touched.)
  `*segment-extend-adjacent-on-exhaustion*` (exported, default `t`) switches it
  off, which is also what keeps the relocation tests genuinely exercising
  relocation. `*segment-adjacent-extensions*` and `*segment-relocations*` count
  which path ran. **Binding this knob to NIL by itself does not stop a segment
  from growing past its reservation** — it only removes the adjacent shortcut,
  leaving `*segment-relocate-on-exhaustion*` (below) to grow it by relocating
  instead. Getting the hard, pre-durability abort back requires BOTH knobs NIL;
  see the correction to that entry's description below.
- **A vector segment's mmap reservation is no longer a growth ceiling.** When a
  doubling would pass the reservation, the segment now reserves a larger
  address window, re-maps its file into it, and releases the old window —
  completing the "re-reserve + relocate under the write lock" step
  `docs/mmap-remap-race-plan.md` Phase 3 planned but never implemented. This
  moves `m-pointer`, which the lock-free read path otherwise depends on never
  moving, and is therefore **segment-only**: every public segment entry point
  takes the segment's own rw-lock, so `%seg-grow` has real exclusion over its
  readers. The heap (`allocator.lisp`) and linear hash (`linear-hash.lisp`) have
  no such lock — for them the reservation remains a hard ceiling, and the
  primitive is named `relocate-vector-segment-mapping` so calling it from either
  reads as wrong at the call site.
  `*segment-relocate-on-exhaustion*` (exported, default `t`) switches this
  behaviour off — but, since the adjacent re-reservation entry above shares the
  same exhaustion path and runs FIRST, this knob alone no longer restores the
  previous strictly-safe pre-durability abort: left at its default,
  `*segment-extend-adjacent-on-exhaustion*` can still grow the segment in place
  without ever reaching this one. **Both knobs must be bound to NIL** to get
  that abort back.
  `vector-segment-capacity-exhausted` now fires only when relocation is
  disabled or fails (address space exhausted), and carries two new slots —
  `vsce-path` (for the direct `segment-put` path, which has no owner/slot) and
  `vsce-reason` — with a report that says which of the two happened. Both
  `munmap`s on the relocation path (the rollback and the old-window release)
  check their return code and warn: a refused `munmap` leaks an entire
  reservation, in a long-lived process, on the one path whose failure mode *is*
  address-space pressure.
- **The pre-durability capacity check now *grows* the segment instead of
  rejecting the transaction** (`validate-vector-segment-capacity` →
  `ensure-vector-segment-capacity`). Once exhaustion became recoverable, a check
  that refused any transaction needing more than the current reservation was
  over-eager. Growing in the same manager-locked region, before
  `finalize-tx-persistence`, keeps wave 1's guarantee rather than weakening it
  to a heuristic: since commits are serialised under the manager lock, no other
  *commit* can consume the capacity in between, so `apply-transaction` cannot
  need to grow **absent a concurrent lock-free mutator**. One exists:
  `rebuild-vector-segment-batched` deliberately runs *without* the manager lock
  and raises `live-count` via `segment-put`. If it interleaves, apply's grow
  branch is reachable after all — but it then *relocates* and succeeds, so the
  wave-1 failure mode (a persisted node with no segment entry) returns only if
  relocation is switched off or genuinely fails at that moment. This is not a
  regression: wave 1's validate-only version had the identical hole. The
  reservation for the full target capacity is now pre-flighted **once**, before
  any doubling runs, so an unrecoverable transaction aborts having changed
  nothing at all and the diagnostic still names the owner and slot.
  Two accepted consequences, documented at the
  function: a transaction that fails later leaves an over-sized segment (harmless
  — capacity is not semantic, `live-count` and the id array are untouched), and a
  crash mid-grow leaves the segment dirty so `restore-vector-segments` rebuilds
  it (the existing path, made survivable above 131k entries by wave 1).
- **Vector segments now get their own address-space reservation floor,
  `*segment-min-reservation*` (16 GiB), instead of inheriting the general
  `*mmap-min-reservation*` (1 GiB).** The general rule — 8× the file's size at
  open, floored — was written for heap and index files, whose size is set by the
  schema and the workload, and of which a graph has 15–20. A vector segment is
  the first mapped file whose size tracks the *corpus*, so it reached that
  ceiling far sooner (roughly once per 8× of growth), and hitting it aborts a
  transaction. Both call sites now pass an explicit reservation —
  `create-vector-segment` and `open-vector-segment`, neither of which passed
  one before (both simply took `mmap-file`'s general default) — computed as
  `max(*segment-min-reservation*, *mmap-reservation-multiplier* × size)`, so a
  segment already larger than `floor ÷ multiplier` still gets proportional
  headroom rather than being capped at the floor. A reservation is `PROT_NONE`
  `MAP_NORESERVE` anonymous address space: no RAM, no disk, no Linux commit
  charge, so on 64-bit the larger floor costs nothing real — except `RLIMIT_AS`
  / `ulimit -v`, which counts reserved address space regardless of
  `MAP_NORESERVE` and can make a graph fail to open under a capped process
  (e.g. a systemd unit's `LimitAS=`). At dimension 1024, capacity only ever
  advances by doubling, so the largest power-of-two capacity whose file still
  fits under the 16 GiB floor is 2,097,152 slots, not the byte-exact
  4,177,983 (the next doubling, 4,194,304, needs 17,246,978,112 bytes, over
  the 17,179,869,184-byte floor). (When this landed, reaching the floor still
  meant `vector-segment-capacity-exhausted`; the *relocation* entry above then
  removed the ceiling outright, so today the floor is only the point at which a
  segment starts relocating.)
  `*segment-min-reservation*` is exported — it is the one knob that actually
  raises this ceiling, unlike `*mmap-min-reservation*`, which segment files
  no longer consult.
- **A missing vector-segment file is now rebuilt at open, not ignored.**
  `restore-vector-segments` used to skip a segment whose file was absent, so a
  graph whose segment file had been lost (or deleted by an operator expecting a
  rebuild) opened clean with a permanently empty vector index, no warning and no
  error, and `vector-search` returned nothing for a corpus that was entirely
  intact in the vertices. The vertices are authoritative, so the segment is
  rebuilt from them and the recovery is reported with a warning. A graph that
  has simply never stored a vector is *not* swept: an owner class with no nodes
  in the type index is skipped outright, so a declared-but-never-written
  `:vector-index` slot costs nothing at open.
- **An unclean (dirty-flag) segment rebuild at open now warns before it
  starts**, so a multi-minute rebuild of a large segment is not silent.
- **Snapshot/replay lost specialized vectors (issue #56).** `snapshot` → `replay`
  could not round-trip a graph whose nodes had a vector-valued slot that was not
  a byte vector: the restore readtable overrode `#(` to coerce *every* vector to
  `(unsigned-byte 8)` — necessary because node ids are byte vectors, fatal for
  anything else — so a `single-float` slot (e.g. a `:vector-index` embedding)
  aborted the restore with `The value 1.0 is not of type (UNSIGNED-BYTE 8)`.
  The snapshot text format now records a vector's element type explicitly:
  `backup` writes any vector whose element type is not `T` as
  `#V(<element-type> e1 e2 ...)` (e.g. `#V(SINGLE-FLOAT 1.0 1.25)`,
  `#V((UNSIGNED-BYTE 8) 37 22)`), and `#(...)` now reads back as a plain
  `simple-vector`. Strings are unaffected. `*print-readably*` was deliberately
  *not* used: SBCL's `#A((3) SINGLE-FLOAT ...)` is an SBCL extension, and a
  snapshot must restore on SBCL, CCL, ECL and LispWorks alike.

#### On-disk and wire formats

- **The snapshot text format changed, one-way compatibly.** Snapshots written by
  this version are **not** readable by older graph-db versions (they contain
  `#V` literals older readers do not know). Snapshots written by older versions
  **are** readable by this one: ids, and an edge's `from`/`to`, are coerced back
  to id byte vectors at the consumption site in `recreate-graph`. One thing old
  files cannot give back is the *element type* of a node's own vector-valued
  slots — that was never written down — so such a slot restores from an old
  snapshot as a plain `simple-vector`; re-snapshot afterwards to record the
  types. Nothing about the on-disk graph format changed.
- **BREAKING: every spatial query now takes a required scope as its first
  positional argument.** `find-nodes-within`, `find-nodes-intersecting`,
  `find-nodes-near`, and `find-nearest-k` gain a mandatory first argument — a
  node-class name, a list of class names, or `:all` — that both *selects* which
  per-`(owner . slot)` indexes are scanned and *type-filters* the results. The
  filter is what makes a scoped query correct when sibling subclasses share a
  mixin-owned index. A required positional argument makes every stale call site a
  compile-time warning on SBCL and ECL, which is the safest way to land a
  deliberate break. Requested by a downstream application team (CR-1): they
  needed to
  query one class's geometry without dredging up another's.
  *Known limitation:* a scope resolves the named class's own geometry slots, so
  scoping to a parent does not reach an index a *subclass* declares on an extra
  geometry slot of its own (a node stored there is still a `parent` by type, but
  the parent scope will not scan it). Scope to the subclass or use `:all`; the
  general fix rides with GitHub #60.
- **BREAKING: the spatial sidecar is now `spatial-indexes.dat`, format v5**
  (was `spatial-index.root`, a single plist). It records one entry per
  `(owner . slot)` index — address, precision, backend, insert cap, and precision
  histogram — and is written on every index creation and at `close-graph`. A
  pre-v5 graph (the old file present, or a stale `:format`) **re-derives its spatial
  indexes automatically at first open**: one `map-vertices` + `map-edges` sweep
  routes each node into the `(owner . slot)` index its geometry slot selects, so
  the contents come out identical to what the single index held, merely
  partitioned. **Index only — node data is untouched and nothing is re-fetched.**
  The old `spatial-index.root` is left in place, but **downgrade after migration
  is unsupported**: an older build would reopen it as a silently stale (or empty)
  index.
- **The memory-graph image bumped, and lost a per-open cost.** Both in-memory
  formats moved — the cl-store image (v5) and the native/lazy image the ECL
  device uses (v7) — so the spatial payload is now one structural record per
  `(owner . slot)`, carrying that index's precision, insert cap, and histogram,
  restored directly into its own `mem-skip-list` the way views are. This
  **removes** the rebuild-from-nodes that a memory-graph previously ran on every
  open: that pass filtered over *all* `:index` slots and so faulted in every lazy
  node blob of any class with any indexed slot — most of the corpus on a field
  device (issue #50 `:lazy` mode). Measured 0 of 11 nodes materialized on reopen,
  against 11 of 11 before. Known limitation: a changed `:spatial-precision`
  declaration is **not** adopted on a memory reopen (doing so would re-materialize
  exactly those lazy nodes); a memory index reopens at its persisted precision
  until a forced rebuild — correct, only over-covering, never missing.

### Removed
- **BREAKING: `spatial-index` (the single whole-graph spatial-index accessor).**
  There is no longer one index for it to name; use `spatial-indexes` /
  `spatial-index-for`.
- **BREAKING: the old singular, whole-graph spatial rebuild function.** There is
  no longer one index to rebuild; replaced by `rebuild-spatial-indexes` (rebuild
  every index) and `regenerate-spatial-index` (rebuild one `(owner slot)` index).
- **BREAKING: the previous unscoped Prolog spatial arities** — `find-within` and
  `find-intersects` at arity 2, `find-near` and `find-nearest` at arity 4.
  Replaced by the scoped `/3` and `/5` forms above. The old arities are removed
  rather than left to signal, so a stale query fails at goal entry with an
  unknown-functor error that names the problem, instead of binding a scope-shaped
  argument as an area.

### Fixed

- **`graph-db/algorithms` was unusable on its own.** The add-on depends on
  `graph-db/core`, but the `NODE-ORIGINS` NIL fallback for a plain graph lived in
  `peer-merge.lisp`, which is in `graph-db/replication`. `unique-constraint.lisp` is
  in *core* and reads `NODE-ORIGINS` off any graph, so a core-only consumer hit
  `no applicable method` on the first `:unique` code path — 52 of the 64 algorithm
  tests, every one of them that touched a graph. Loading the full `graph-db` system
  hid it entirely, since that pulls in replication. The fallback now lives in
  `graph-class.lisp`, beside the class it defaults for. Present since the
  `graph-db/replication` carve-out and shipped in 2.1.0/2.1.1; found by running the
  add-on's own suite as a release gate.

- **`wkt->geometry` signalled on every EMPTY geometry** (#105). The type keyword was
  read as "everything before the first paren", but an EMPTY geometry has no paren —
  so `"POLYGON EMPTY"` produced the keyword `"POLYGON EMPTY"`, matched no branch, and
  fell through to `Unsupported WKT geometry type`. The correct EMPTY handling was
  already there, sitting inside a dispatch that could never reach it. Since GEOS
  reports an empty result as `"POLYGON EMPTY"`, this fired on the **normal** case —
  `geometry-intersection` of two disjoint polygons — and through the shared
  `geos->geometry` path it hit `union` / `difference` / `buffer` / `make-valid` too.
  The type is now read as the first token.
  A caller could not distinguish "no overlap" from "could not compute": both a
  genuine zero-area result and the parse failure came back as an error, and a
  consuming app that wrapped the call in `ignore-errors` got the same answer either
  way by coincidence. An empty result is now an empty geometry of area 0, and only a
  real failure signals.
  `geometry-empty-p` (below) is the predicate for asking that question.
  Also fixed in the same branch: `"POINT EMPTY"` returned a point at **(0, 0)**.
  That line was unreachable before this fix, so nothing had exercised it — but null
  island is a real location, and `geometry->wkt` would have written it back out as
  `POINT (0 0)`, making the falsehood durable. An empty point now carries no
  coordinates, and round-trips as `POINT EMPTY`.

- **One sliver part in a multipolygon collapsed the whole spatial index's query
  precision to 1** (#103). A multipolygon's cell budget was split across its parts in
  proportion to each part's bounding-box *area*, floored at one cell. A part under
  `1/max-cells` of the total floored to a one-cell budget — and covering any real
  geometry in one cell means precision 1. Because a query never covers more finely
  than the coarsest cell stored (the clamp that keeps a capped insert findable), one
  small island in one admin boundary widened *every* query on that index. Measured on
  a real graph: 6 sliver parts across 5 of 1,780 places held the whole index at
  precision 1 while 100,253 of 100,265 cells sat correctly at precision 5.
  The budget is now a bound on a geometry's **total** cover, not a per-part
  allowance: every part is covered at one precision, the finest whose total fits, so
  a small part stays fine *because* it is cheap and only a genuinely oversized
  geometry coarsens anything. A geometry with more parts than the cap can hold at any
  precision — coarsening cannot help there, since each part costs a cell however
  coarse the grid — falls back to a single bounded cover of its envelope instead of
  collapsing to precision 1.
  *Migration:* a heap-backed graph re-derives its spatial indexes automatically at
  first open (this is what the sidecar's v5 bump is for). A memory-graph restores
  its spatial grid structurally from the image and so would have kept the cells the
  old budget wrote — but #104's image bump re-derives them from live nodes on the
  first open of a pre-v7 image, so a memory-graph now picks this fix up
  automatically too, with no `regenerate-spatial-indexes` call. Cells covering a
  single-part geometry are byte-identical either way.

- **A skip-list read could return a freed node's data, or loop forever** (#88). The
  direct-mapped node cache is validated by *address*, so anything that frees a node had
  to evict it first and did not. Wrong reads and unbounded traversal cycles, in any
  skip-list-backed structure.

- **A node created with an explicit `:graph` was written into the ambient
  transaction's graph instead** (#96). `create-node` reused the ambient
  `*transaction*` and ignored its `graph` argument, so the node was stamped with one
  graph and stored in another, silently — the mirror image of the read-side bug the
  multi-graph work exists to fix. Now signals `cross-graph-transaction-error`.

- **A `:vector-index` slot on an *edge* class was maintained but never rebuilt** (#57).
  Both rebuild paths swept `map-vertices` with the owner as `:vertex-type`, which
  matches nothing for an edge class, so the segment came back empty after any rebuild —
  invisible while the process stayed up, because the live path had already built it
  correctly in RAM.

- **A memory graph lost its vector segments on reopen** (#58). `open-memory-graph`
  never called `restore-vector-segments`, so the segment files were written by ordinary
  maintenance and then orphaned; `vector-search` returned nothing. (Still skipped for
  `:lazy` graphs, where a rebuild sweep would materialize every deferred node.)

- **An existing segment file could be silently destroyed** (#55). `%ensure-segment`
  keyed on table registration alone, so an unregistered-but-present segment file was
  *created over* — header rewritten, capacity free-marked, contents gone, no error and
  no warning. Reachable in practice: before #58, every memory-graph reopen left every
  segment file unregistered. It is now adopted rather than overwritten.

- **Index sidecars were written in place, and a torn one failed the whole open**
  (#63). The spatial, unique and secondary sidecars now write to a temporary file and
  rename into place. More seriously, only spatial could survive *reading* a damaged
  one — unique and secondary let the error propagate out of `open-graph`, despite both
  documenting a "fall back to rebuild" contract that nothing could reach. The nodes are
  authoritative, so they now warn and rebuild.

- **A stale memory-graph image could not be recovered, and the error advised
  destroying the data** (#65). The message told the operator to delete the image and
  reopen "to rebuild from the journal" — but a clean-close checkpoint clears the
  journal, and the memory backend has no heap, so `graph.img` is the *only* durable
  record and deleting it discards the graph. The message is corrected and v5 images now
  migrate on read (including `:lazy` graphs, materializing only geometry-bearing nodes).

- **A retried migration failed with a bare `FILE-EXISTS`** (#98). `migrate-graph`'s
  default snapshot path was keyed on the graph name alone — constant across runs, users
  and processes — and cleanup only ran on success. One aborted migration therefore broke
  every later migration of that name. The path is now per-run and cleanup is on every
  exit.

- **ECL: `gettimeofday` returned `NIL`, silently collapsing every snapshot name**
  (#100). It had arms for SBCL, CCL and LispWorks and none for ECL, so the whole body
  was empty. `txn-log` built its snapshot filename from it, so on ECL every snapshot of
  a graph formatted to one constant name — and ECL's permissive `:if-exists` default
  overwrote rather than erroring, so each snapshot silently replaced its predecessor.
  It also returned a single rational on SBCL against two values on CCL, so no caller
  could be correct everywhere.

- **ECL: hash tables the engine treats as shared were not synchronized** (#101). Every
  concurrently-accessed table is created `:synchronized` on SBCL and `:shared` on CCL;
  the ECL arms had no equivalent, because ECL once had none. Modern ECL does, gated
  here on a runtime probe. The reachable case was the secondary-index registry, read
  unlocked from the public query API while a commit could be inserting into it.

- **A vector segment could not grow past its mmap reservation without
  corrupting the transaction.** The growth attempt failed inside the apply path,
  after the transaction was already durable, so the segment and the nodes
  disagreed. The capacity a transaction needs is now validated *before*
  durability, under the segment's read lock, and an over-large transaction is
  rejected with `vector-segment-capacity-exhausted` and rolled back cleanly —
  nothing is journaled and the segment is untouched.
- **Automatic crash recovery of a vector segment could not complete above
  131,072 entries.** `rebuild-vector-segment` created the fresh segment at the
  1024-entry default, and a segment's address-space reservation is derived from
  its file size *at create time*, so a ~4 MB fresh file reserved only the 1 GiB
  floor and in-place doubling ran out of reservation at 131,072 entries — while
  `restore-vector-segments` calls exactly this rebuild whenever the segment's
  clean-shutdown flag is unset. A rebuild is now created at the corpus size, so
  its reservation is derived from a realistic file (and ~8 doubling-and-relocate
  passes disappear from every rebuild).
- **Spatial insert could blow up on a country-scale geometry, and coarsening it
  naively would silently lose nodes (CR-2).** An insert now caps its geohash cover
  at 16384 cells — a per-index, *persisted* bound, so insert and remove always
  compute the identical cell set and no entry is ever orphaned. Coarsening the
  stored cover is unsafe on its own, because geohash prefixes nest one way: a query
  covering a small box at a fine precision would sort *past* a coarsely-stored
  polygon and miss it. The query therefore clamps its covering precision to the
  coarsest precision actually stored, tracked by a per-index histogram
  (`spatial-index-precision-counts` / `spatial-index-coarsest-precision`). The
  clamp is **self-healing**: delete the oversized node and its cells decrement,
  the coarse level empties, and selectivity returns on its own with no rebuild. A
  `warn` fires on each *decrease* of an index's coarsest precision (rare, loud,
  and names the node, class, slot, bbox, and the recovery path); a `log:info`
  marks the recovery. The histogram is rewritten synchronously only when the
  coarsest precision decreases (the unsafe direction); an emptied level rides the
  ordinary close-time write, because reopening too-coarse merely over-covers.
  A multipolygon splits the cap across its parts in proportion to each part's
  bounding-box *area* (with a floor of one cell per part), so a small part keeps
  full precision and only a genuinely large one is coarsened — an equal 1/N split
  coarsened small parts needlessly and, past 16384 parts, collapsed the whole
  index's query clamp to precision 1.
  The spatial sidecar is no longer written on the commit path. It used to be
  written on an index creation and on a coarsest-precision decrease, which put
  `cl-store` file I/O under the transaction-manager lock, on the post-durability
  side of the commit — a commit-convoy point and a failure-injection point after
  the data was already durable. It is now written only at `close-graph` and by the
  rebuild/regenerate admin ops; a crash forces recovery, and `open-graph`
  re-derives every spatial index from the recovered nodes after the WAL replay, so
  the histogram/clamp is reconstructed from authoritative geometry rather than from
  an incremental write.
- **A class with two geometry-valued indexed slots silently indexed only one
  (CR-3.1).** A node reaches spatial maintenance, is indexed by its first
  geometry-valued indexed slot, and every other geometry slot was inert with no
  signal. A value-based warning now fires on the write path — sampled over a
  class's first 64 nodes, so it costs nothing steady-state — naming the class,
  every geometry slot found, and which one wins. `audit-spatial-slots` (above) is
  the exhaustive read-only counterpart for classes whose two-geometry nodes lie
  beyond the sampling window. (The declared-`:type geometry` form the request
  first asked for is not buildable: the engine cannot compare the type symbol
  reliably across application packages, so the check is value-based.)

### Known limitations

Shipping with 3.0.0, tracked rather than hidden:

- **The general ordered index is not reachable from Prolog** (#102). `index-lookup` and
  friends work from Lisp; a Prolog query still generates candidates by type and filters
  them, because no index-backed generator predicate exists yet.
- **A scan-then-write transaction serializes the graph** (#92). Every node a typed scan
  visits joins the read-set, so a scanning transaction conflicts with any concurrent
  writer touching anything it scanned; measured at the retry ceiling, meaning every such
  commit completes under the global lock. Correct, but it does not scale. Deliberately
  deferred to 3.1: the fix changes isolation semantics and did not belong in a release
  that already carries a format bump. Note that backoff and a higher retry cap do *not*
  help — the collision is deterministic, not probabilistic.
- **A `:lazy` memory graph still reopens without vector segments** (#58 covers the
  non-lazy case). A rebuild sweep would materialize every deferred node, defeating
  fault-on-access.
- **Two ECL growing-writes concurrency tests are intermittent** (#95). They pass in
  isolation (20/20) and fail only under a loaded multi-suite run; four attempts to
  reproduce them deliberately failed. Instrumented so the next natural occurrence
  identifies the cause rather than raising the question again.
- **CCL: a vector-segment writer starves against concurrent scanners** (#118). On CCL
  a `segment-put` writer contending with sustained `segment-scan` readers never
  acquires the write lock — measured stalling at 6 of 128 puts while three scanners
  reached 118,000 scans, so `SCAN-IS-SAFE-AGAINST-GROWING-WRITES` and its
  `SCORE-SUBSET` twin do not terminate. The cause is that CCL alone does not use this
  repo's `rw-lock.lisp`, whose FIFO writer queue makes writer starvation structurally
  impossible; it uses `ccl:make-read-write-lock`, which offers no writer fairness
  (`rw-lock.lisp:3-5`, `graph-db.asd:50`). Not a 3.0.0 regression — those shims long
  predate this release, and vector segments are merely the first suite workload with
  sustained reader/writer contention. In principle any CCL `acquire-write-lock` user is
  exposed, though only the segment path provokes it today. **SBCL and ECL are
  unaffected on both macOS arm64 and Linux x86_64**, where the same tests pass in
  milliseconds. CCL remains the least-supported platform (Linux x86_64 only).

- **`graph-db/algorithms-io` will not load on a current Quicklisp** — its `dso-lex`
  dependency was dropped from the dist somewhere between 2025-06-22 (where it is
  present) and 2026-01-01 (where it is not), so `quickload` fails with
  `System "dso-lex" not found`. This blocks the optional GML/Pajek import +
  Graphviz export add-on and, with it, `graph-db/algorithms-test`. **The core
  `graph-db/algorithms` add-on is unaffected** and loads normally — only the
  parsing-dependent I/O layer is out of reach, which is why it was kept a separate
  system. Nothing in `graph-db` itself depends on it. Found by validating the release
  on a host with a current dist; a checkout with an older local dist still loads it.

- **`geometry-contains-point-p` uses a different point-in-polygon implementation from
  every other spatial predicate** (#99). Characterized against GEOS across 45 systematic
  cases plus generative sweeps: they agree everywhere away from a boundary, and differ
  only in boundary *convention* (half-open ray-cast versus DE-9IM). No defect, but the
  inconsistency is deliberate to revisit rather than accidental.

## [2.1.1] - 2026-07-06

A bug-fix release.

### Fixed
- **ECL: cross-graph `edge-exists-p` / adjacency read the wrong heap.** A ve/vev
  index lookup for a graph other than the current `*graph*` deserialized its
  index-list against `(heap *graph*)` — the `deserialize-index-list` default — instead
  of the owning graph's heap. So a cold `(edge-exists-p … :graph B)` (or a generated
  `make-<type>`'s type-id resolution) while `*graph*` named a *different* graph walked
  the wrong heap and returned NIL, and the per-index cache was then poisoned with the
  mis-bound list. Fixed by binding `*graph*` to the owning graph at the
  `lookup-vev-index-list` / `lookup-ve-in-index-list` / `lookup-ve-out-index-list`
  read boundaries. It manifested on **ECL** (SBCL's cache/timing masked it in the
  regression test), but the underlying flaw was implementation-independent. Full test
  suite green on both SBCL and ECL.

## [2.1.0] - 2026-07-05

A large, backward-compatible feature release: a pluggable ordered-index backend
(an mmap B+ tree alongside the skip list), `:unique` slot constraints, offline-first
peer replication, an in-memory backend, idempotent views, a modernized Prolog engine
with a safe web query surface, and cross-cutting correctness fixes. Existing on-disk
v2 graphs open without migration.

### Added
- **Pluggable ordered-index backend — an mmap B+ tree (opt-in).** All heap-backed
  ordered indexes (map/reduce views, `:unique` constraints, the spatial index) are
  now built on a shared ordered-map protocol with two interchangeable backends: the
  skip list (default) and a new page-oriented (4 KB slotted-page) **B+ tree**
  (`bplus-tree.lisp`). The backend is a per-graph choice — `:index-backend
  :bplus-tree` on `make-graph`/`open-graph`, or the global `graph-db:*index-backend*`
  — and each index persists the backend it was written with, so a graph reopens
  every index on its own engine. On disk the B+ tree beats the skip list on every
  operation once warm (page-packed keys → far fewer cache-line and page misses,
  sequential in-leaf range scans, less space), with in-place cell edits and
  merge-on-delete rebalancing. Existing graphs migrate in place via
  `regenerate-all-views` / `regenerate-unique-indexes` / `regenerate-spatial-indexes`
  (or snapshot + replay). (Manual Chapter 3.)
- **`:unique` slot constraints (issue #6).** `def-vertex` / `def-edge` slots may
  carry `:unique t | equal | equalp | <canonicalizer>` (the value is the uniqueness
  key — identity, case/edge folding, or an arbitrary canonical form). Enforced at
  the commit boundary: a violation aborts the whole transaction with
  `unique-constraint-violation`; NULL-exempt (SQL-style); shared across subclasses
  of the declaring type; commits racing for the same value are serialized so exactly
  one wins. Backed by a persistent, per-graph unique index (skip-list or B+ tree;
  in-RAM map on a memory-graph) reopened with the graph — not rebuilt by scanning on
  open. (Manual Chapter 8. Distributed cross-device arbitration is tracked in #51.)
- **Peer replication — offline-first, hub-and-spoke sync (Chapter 16).** A
  bidirectional *peer* mode for mobile/edge fleets, alongside the existing
  master/slave replication: each device is synced only the authorized subset of the
  graph it may see (`:export-predicate`), authors locally while disconnected, and
  reconciles on reconnect. Closed-subgraph export + manifest reconciliation, node
  re-homing, per-node origin identity, Lamport clocks, and a pluggable
  conflict-resolution policy (`:origin` partitioning by default). Runs on both the
  on-disk and in-memory backends (verified SBCL hub ↔ ECL device).
- **In-memory backend — `make-memory-graph` (issue #50, Chapter 15).** An in-RAM
  storage backend that holds the whole graph as live Lisp objects, eliminating
  per-read deserialization and pcons-chain walking — lowest-latency reads when the
  graph fits in memory (aimed at mobile/ECL). Durable via the same journal plus a
  checkpoint image; eager or fault-on-access (lazy) open. The graph model,
  `with-transaction`, OCC validation, views, spatial, `:unique`, peer replication,
  and the Prolog engine all work against it unchanged.
- **Idempotent `def-view` (issue #49).** `def-view` is now declarative and
  idempotent: redefining a view with an unchanged definition is O(1) at open (no
  rescan), and a changed definition is diffed and rebuilt automatically via a
  two-phase registry. `open-graph` / `open-memory-graph` install views on open and
  accept `:regenerate-views t`; `regenerate-all-views` forces a full rebuild.
- **Streaming results: `select` `:callback` + NDJSON web responses (issue #44).**
  `select` accepts `:callback FN`, which hands each result row to `FN` as it is
  produced -- consing nothing onto a result list -- and returns the row count.
  An embedded consumer can stream an unbounded result set with constant memory.
  The web layer uses it: a query with `format=ndjson` (a parameter for
  `def-query`, a body field for the pattern query) streams each row as its own
  JSON object on its own line (`application/x-ndjson`) instead of buffering a
  JSON array.
- **ISO exceptions: `catch/3` + `throw/1` (issue #45).** `throw(Ball)` raises a
  ball and `catch(Goal, Catcher, Recovery)` recovers from one that unifies with
  `Catcher`, propagating others to an outer catch.  Only `Goal` is protected --
  a throw in the continuation after `catch/3` succeeds is not caught (the
  continuation-swallowing trap, handled with a per-frame marker).  Built-in
  errors now carry an ISO-style ball so they are catchable: an unknown predicate
  is an `existence_error`, an uninstantiated meta-call an `instantiation_error`,
  a non-callable goal a `type_error`.  The error vocabulary is keywords
  (`(:error (:existence-error :procedure foo/2) Ctx)`) so a ball unifies
  regardless of the query's package.  Resource (budget/timeout) and permission
  (effect-policy) errors are deliberately **not** catchable, so a bounded,
  untrusted query cannot `catch(Goal, _, true)` to swallow its own enforcement.
- **Prolog control-flow core (issue #45, Phase 0).** `not`/`\+`, `if` (the
  two- and three-argument `Cond -> Then [; Else]` soft cut), `once`, and `forall`
  are now first-class compiler constructs: they expand through `compile-body`, so
  they thread bindings and compose with conjunction and cut instead of routing
  through the runtime `call/1` functors.  Each opaque construct (`not`, `once`,
  the condition of `if`) is a proper cut barrier, while a cut in a `Then`/`Else`
  branch or in the tail after the construct still cuts the enclosing clause.
  A non-static (meta-call variable) sub-goal, e.g. `(not ?G)`, transparently
  falls back to the runtime functor, so existing behavior is preserved.
- **Compiled `call/N` and a runtime meta-call solver (issue #45, Phase 0.2).**
  `(call Goal Extra...)` now appends the extra arguments to `Goal` (call/N).
  When `Goal` is a static template the call compiles inline through
  `compile-body`, so it composes with cut and the control constructs (e.g.
  `(call (or ...))`, `(call (g-knows ?a) ?b)`).  When `Goal` is a variable, the
  new `%solve` runtime solver proves it -- handling conjunction, disjunction,
  call/N and atomic/compound goals.  `call/1` and the control runtime functors
  (`not`/`if`/`once`/`forall`) route through `%solve`.
- **All-solutions aggregation (issue #45, Phase 0.3).** New `findall/3` (collects
  every template instance in order, always succeeds, `[]` on no solutions).
  `bagof/3` and `setof/3` now **group by the goal's free (witness) variables** --
  the variables in the goal but not in the template and not existentially
  quantified -- yielding one solution per witness binding (and still failing when
  the goal has no solutions).  The `^` operator (`(^ Var Goal)`, nestable, accepts
  a single var or a list) marks variables as existential so they are not treated
  as witnesses.  `setof` sorts each group by the standard order of terms and
  removes duplicates.
- **Query resource bounds (issue #45, Phase 0.4).** Queries can now be bounded by
  a maximum inference count (`:max-inferences` select option / `*inference-budget*`
  / `*default-inference-budget*`) and a wall-clock timeout (`:timeout` seconds /
  `*default-query-timeout*`).  Exceeding either aborts the query with a catchable
  `prolog-resource-error`, so a runaway, non-terminating, or cyclic-recursive
  query fails cleanly instead of hanging or overflowing the Lisp control stack.
  Both default to nil (unlimited): trusted queries are unchanged, untrusted ones
  (e.g. the planned #44 web surface) opt in.  Solution count remains bounded by
  the existing `:limit`.
- **Effect partitioning / query effect policy (issue #45, Phase 1).** The
  side-effecting Prolog functors are now tagged by effect -- `:write` (graph
  mutation: `retract`), `:eval` (arbitrary Lisp: `lisp`/`lispp`/`is`/`trigger`),
  `:io` (`read`/`write`/`nl`) -- and check the per-query policy before acting.
  The `:effects` select option (or `*allowed-effects*` / `*default-allowed-effects*`)
  is `t` for all (the default) or a list of permitted tags; a disallowed effect
  aborts with a catchable `prolog-permission-error`.  Reads and pure logic are
  always allowed, so `:effects nil` is a safe read-only query mode (the basis for
  exposing queries to untrusted callers).  The check is transitive -- an effect
  reached through a user rule or meta-call is gated the same way.
- **Snapshot query mode (issue #45, Phase 1).** `select` accepts `:snapshot t`,
  which runs the query under a single consistent MVCC read snapshot: every read
  resolves at one epoch, so the result is stable against concurrent writers (a
  vertex committed after the query started is invisible to it).  Implemented as
  a lightweight read transaction (`with-read-snapshot` / `call-with-read-snapshot`)
  that registers active for the query's extent -- holding the reaper's retention
  floor -- and is discarded without commit or validation.  It inherits an
  enclosing transaction if one is already active.  Together with the resource
  bounds, the effect policy, and `:limit`/`:skip`, this gives a query surface
  safe to expose to untrusted callers.

### Changed
- **Unknown Prolog predicates are now noisy.** A goal naming an undefined
  predicate signals a `prolog-error` -- on both the compiled query path and the
  dynamic meta-call path -- instead of silently yielding no answers (the
  compiled path) or aborting with an opaque message (the old `call/1`).  This
  surfaces mistyped predicate names instead of letting them masquerade as empty
  results.  (A future `catch/3` + ISO `existence_error` will make this
  recoverable; see #45.)

- **`select-count` / `select` `:count`.** `select-count` (already exported but
  never implemented) now returns the integer number of solutions to a query
  without projecting or consing any per-solution bindings; the underlying
  `select` `:count t` option does the same and composes with `:limit` and
  `:skip` (so a capped or offset count counts the rows `select` would return).

- **`def-query` -- named parameterized queries over the web (issue #44).** A new
  `def-query` registers a server-authored, read-only graph query as a REST
  endpoint at `POST /graph/:graph/query/<name>`.  The author declares typed,
  named parameters (`:string`/`:integer`/`:number`/`:boolean`/`:keyword`),
  result variables, and the query goals; the client supplies only the
  parameters.  Each query runs through `select` with safe defaults the author
  may override -- read-only (`:effects nil`), and a result limit, inference
  budget, and wall-clock timeout.  A read-only query runs under a lightweight
  MVCC read snapshot; a query whose `:effects` permit side effects instead runs
  inside a `with-transaction`, so its writes flatten into one transaction that
  provides the same snapshot and commits on success (or rolls back if a bound or
  permission error aborts it).  Responses are a JSON array of objects keyed by the camelCase result
  names; a missing/malformed parameter is a 400, a resource-bound breach a 400,
  a forbidden effect a 403, and an unknown query a 404.  Parameter values are
  injected through a new pure `param/2` functor (and `*query-params*`), so
  injection works under the read-only policy.
- **Constrained JSON pattern queries (issue #44, tier 2).** Clients may POST an
  ad-hoc, read-only query as a JSON object to `POST /graph/:graph/query` -- no
  server-authored template and no client Lisp.  The body is a
  `{match, where, select, limit, skip}` document of typed pattern objects
  (`{vertex,type}`, `{edge,from,to}`, `{slot,name,bind|value}`,
  `{compare,args}`) compiled to a bounded `select`.  Type/edge names are
  resolved against the live schema (an unknown one is a 400), which also
  determines the package the query compiles in; only a fixed set of safe pattern
  kinds is expressible (no arbitrary predicate naming).  The query runs read-only
  (`:effects nil`), under one MVCC snapshot, with the client `:limit` capped at
  `*query-default-limit*` and the inference/time budgets applied; a malformed
  query or a bound breach is a 400.  Results use the same JSON array-of-objects
  shape as `def-query`.

### Fixed
- **Wrong-graph (`*graph*`) leaks across the core node/index/query layer.** A class
  of latent bug where code holding a specific graph resolved node ids or schema
  type-ids through the dynamic `*graph*` instead — so it operated on the *wrong*
  graph whenever `*graph*` differed (a reopened graph, a second open graph, a
  snapshot/replay target, or a slave/peer graph). Fixed in `map-view` /
  `invoke-graph-view`, `traverse`, `edge-exists-p`, the generated `make-<type>`
  type-id resolution, the `ve-index` index-list heap (a foreign-heap allocation that
  could corrupt adjacency), and `apply-transaction` (now binds `*graph*` to the
  target as a structural guard). Makes the snapshot/replay-into-a-fresh-graph idiom
  correct for graphs with views. A cross-graph regression test guards it.
- **REST procedure/query POST routes never worked over HTTP.** Their ningle
  handlers were quoted lambdas (`'(lambda (params) ...)`) -- a *list*, not a
  function -- so the server returned the list verbatim and the response was
  malformed, and the handler also referenced the route capture
  (`procedure-name`) as an unbound free variable instead of reading it from the
  params.  Replaced with real closures that pull the capture via
  `(get-param params :procedure-name)` / `:query-name`.  Surfaced by the new
  end-to-end HTTP tests (the existing tests exercised handlers in-process).
- **REST procedures were broken on ECL.** `*rest-procedures*` had `#+sbcl`/
  `#+ccl`/`#+lispworks` initforms but no `#+ecl` branch, so on ECL the variable
  was declared special but left unbound; `def-rest-procedure` and
  `call-rest-procedure` then failed with an `unbound-variable` error.  Added the
  `#+ecl` branch so REST procedures work on ECL like the other implementations.
- **`node-slot-value/3` swallowed downstream query errors.** Its `handler-case`
  wrapped `(funcall cont)` -- the continuation -- so an error raised by any goal
  *after* a `node-slot-value` (e.g. a `prolog-permission-error` from a denied
  write, or a `prolog-resource-error`) was caught and silently turned into a
  non-match.  The guard now wraps only the slot read; the continuation runs
  outside it so downstream errors propagate.
- **Prolog `if/3` else-semantics (issue #45).** `(if Test Then Else)` now runs
  `Else` only when `Test` has no solution; previously it also ran `Else` when
  `Test` succeeded but `Then` failed.  The runtime `if/3` functor (the meta-call
  path) was corrected to match.
- **Prolog `or` binding propagation.** A variable first bound inside a disjunct
  (e.g. `(or (= ?x 1) (= ?x 2))`) was lost across the disjunction's shared
  continuation because `=` had been optimized to a compile-time alias.  The `or`
  compiler macro now seeds its fresh variables so they bind on the trail at
  runtime and are visible to the continuation.
- **ECL spatial-index concurrency (issue #42).** The skip list guarded every
  operation -- reads included -- with one recursive lock on ECL, so concurrent
  spatial queries ran sequentially and timed out under high parallelism.  Replaced
  it with a per-skip-list reader/writer lock: shared read lock for readers (find,
  cursor scans, map, count), exclusive write lock for mutators.  Writers never run
  concurrently with readers (torn-read safety preserved); concurrent readers now
  run in parallel.  No-op on non-ECL (those keep the lock-free design).

## [2.0.0] - 2026-06-11

A major release: MVCC versioned nodes, a geohash spatial extension, a full
cross-implementation port (SBCL/CCL/ECL) with a comprehensive automated test
suite, and an ACID-compliance audit.

### Added
- **MVCC — immutable, versioned nodes (issue #19).** Each update now retains the
  prior version of a node in a heap-backed version chain instead of freeing it in
  place. Old versions are reclaimed by a lazy, epoch-gated reaper once no active
  reader or transaction can still observe them. Configurable retention via
  `:keep-revisions` (per node type, with a graph-level default), and
  snapshot-isolation reads for transactional lookups. As a bonus this dissolves
  the long-standing node-data read-after-free race at its source.
- **Spatial extension.** A geohash-backed, heap-resident spatial index answers
  proximity and area queries over nodes that carry a `geometry`. Declarative
  opt-in via a `:index t` geometry slot (`node-geometry` auto-wiring), bounding-box
  and radius queries, k-nearest-neighbour search, and geohash neighbour
  enumeration. Optional `graph-db/geos` integration adds exact topology, validity
  repair, and accurate distance via libgeos. (See Chapter 13 of the manual.)
- **ECL support.** The full `:graph-db` system — including the REST layer — builds
  and runs on ECL 26.5.5; the entire test suite is green on ECL (macOS arm64 and
  Linux x86_64), matching SBCL.
- **Automated test suite (FiveAM).** New `graph-db/test`, `graph-db/concurrency-test`,
  `graph-db/acid-test`, `graph-db/stress-test`, `graph-db/concurrent-stress-test`,
  and a `graph-db/perf-test` performance-benchmark system. Replaces the previous
  ad-hoc REPL-driven tests.
- **ACID-compliance audit** with dedicated regression tests (atomicity,
  consistency, isolation, durability) and broad concurrency coverage across
  SBCL/CCL/ECL.
- `migrate-graph` for upgrading a pre-MVCC (v1) on-disk graph to the v2 format via
  a logical snapshot + replay.
- This `CHANGELOG.md`.

### Changed
- **On-disk storage format bumped to v2.** The node head grows from 15 to 31 bytes
  (append-only: `commit-epoch` + `prev-pointer`). v1 graphs cannot be opened
  directly by v2 code — use `migrate-graph` (logical snapshot + replay). New
  graphs are stamped v2 automatically.
- Stable-address memory mapping: `extend-mapped-file` remaps in place
  (`MAP_FIXED`) so the base pointer never moves, enabling lock-free reads across
  SBCL/CCL/ECL.
- Project version 1.0 → 2.0.

### Fixed
- **Persistent-slot `slot-boundp` / `slot-makunbound` (issue #41).** These MOP
  generic functions were never specialized for the node metaclass, so they
  inspected the always-unbound backing CLOS slot; `slot-boundp` on a persistent
  slot was always NIL and `slot-makunbound` was a no-op on the value. Both now
  consult the data alist.
- **ECL concurrency regression from the #41 fix.** ECL's `change-class` invokes
  `slot-makunbound-using-class` on alist-backed persistent slots during node
  construction, which cleared a freshly-created node's data and triggered racy
  lazy re-materialization of the shared cached node (transient NIL slot reads). A
  dynamic guard (`*initializing-node*` / `change-node-class`) suppresses the
  destructive alist edit during (re)initialization; explicit `slot-makunbound` is
  unaffected.
- Numerous concurrency-correctness fixes surfaced by the new suites: rw-lock
  wakeup herd / FIFO behaviour, skip-list torn-read SIGSEGV on ECL (now
  serialized), insert lost-update ordering, schema class-lock rebuild on
  `open-graph` (issue #32), and replication socket/threading fixes.

### Known issues
- **ECL only**, under the high thread-count parallelism of many-core Linux hosts:
  `CONCURRENT-SPATIAL-INSERT-AND-QUERY` can deadlock (issue #42) and
  `FULL-SYSTEM-STORM` can flakily time out (issue #43). Both are timeouts, not data
  corruption; SBCL and CCL are unaffected, and ECL is green at lower parallelism.

### Compatibility
- ECL **26.5.5** is required (earlier releases such as 21.2.1 are no longer
  supported).
- CCL is supported on Linux x86_64 only; there is no usable CCL on Apple-Silicon
  macOS.
- LispWorks support is currently **untested** (no license access; the free
  Personal Edition's heap is too small to compile VivaceGraph).

[Unreleased]: https://github.com/kraison/vivace-graph/compare/v4.0.1...HEAD
[4.0.1]: https://github.com/kraison/vivace-graph/compare/v4.0.0...v4.0.1
[4.0.0]: https://github.com/kraison/vivace-graph/compare/v3.0.0...v4.0.0
[3.0.0]: https://github.com/kraison/vivace-graph/compare/v2.1.1...v3.0.0
[2.1.1]: https://github.com/kraison/vivace-graph/compare/v2.1.0...v2.1.1
[2.1.0]: https://github.com/kraison/vivace-graph/compare/v2.0...v2.1.0
[2.0.0]: https://github.com/kraison/vivace-graph/releases/tag/v2.0
