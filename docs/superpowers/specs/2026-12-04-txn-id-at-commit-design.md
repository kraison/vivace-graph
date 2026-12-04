# The transaction id in the .txn header, written at the commit point: design

**Issue:** kraison/vivace-graph#537. **Amends:** #422's design
(`2026-11-04-txn-header-id-design.md`), which wrote the id after the
commit lock. **Date:** 2026-12-04. **Status:** approved by Kevin
2026-12-04, with section 4's three calls as proposed.

## 1. Problem

#422 put a transaction's id in its `.txn` file's header so that
recovery need not trust the file name alone. It wrote the id after
the commit lock, by opening the file again through a stream. Two
things were wrong with that:

- **It cost about 120 microseconds a commit,** on commits of about
  550 (`docs/perf-baselines.md`, the 5.2.0 gate's check).
- **It protected nothing where recovery replays.** A process killed
  inside a commit dies before the id is written, so the file a
  recovery replays had header 0 and the file name was trusted after
  all. Kevin, 2026-12-04: that defeats the purpose.

## 2. Approaches

1. **Write the id at the commit point** (chosen). No `<id>.txn` ever
   exists without its id, and it measures as fast as writing none.
2. **Go back to trusting the file name:** remove the patch. No cost,
   and no cross-check anywhere.
3. **Patch only a file that is kept** (a memory graph's journal, a
   `.committed` file). Cheap, and the crash case stays on the file
   name. Declined by Kevin for that reason.
4. **The same patch through descriptor calls** (open, pwrite, close).
   Built first; it recovers about half, since each call costs about
   10 microseconds on the bench machine.

Measured on `linux-xen-1`, three variants interleaved, six runs each,
medians (the machine was busy, so only the columns compare):

| bench | stream patch | no patch | id at the commit point |
|---|---|---|---|
| commit-per-op-Ntxn, ops/s | 1,362 | 1,558 | 1,654 |
| commit-multigraph-n1, us | 752 | 633 | 591 |
| clock-commit-local, us | 731 | 632 | 588 |

## 3. Design

- **Prepare, before the lock.** The transaction's bytes are assembled
  in memory with header id 0 (`assemble-tx-bytes`; they are the BYTES
  slot a master appends to its replication log). The temp file is
  opened with `open(2)`, the bytes written with one `write(2)`, and
  the descriptor kept. A failure closes the descriptor and removes
  the temp file.
- **Under the lock.** Once the id is assigned,
  `finalize-tx-persistence` writes its eight bytes at the header's
  offset with one `pwrite(2)` and then renames the file to its id.
  The rename is still the commit point. A failed write of the id
  signals before it: the transaction is not committed.
- **After the lock, on every way out.** `%commit` closes the
  descriptor; a retry or a failure before the rename also removes
  the temp file, as before.
- **Recovery** is unchanged: it refuses a file whose non-zero header
  id differs from its name.

`patch-tx-file-header-id` goes. The temp file is created with mode
0640, as the store's other files are; the stream made it 0666 less
the umask.

## 4. Kevin's calls

- **Two tests change, because what they pin changes.**
  `crash-after-partial-apply` asserted that a crash inside the lock
  leaves header 0; it asserts the header is the file name's id.
  `a-patch-failure-after-the-commit-point-propagates` is replaced by
  `a-refused-id-write-leaves-the-transaction-uncommitted`.
- **`transaction-file-patch-error` stays exported and is never
  signalled:** removing it would break a handler that names it.
- **Recovery keeps accepting header 0:** a file left by a crash under
  5.1.0 or earlier has it, and an upgrade must replay it. Refusing a
  zero header from a newer engine needs a mark in the file, and is
  not in this unit.

## 5. As built

- **The final code measures as the spike did** (`docs/perf-baselines.md`,
  "#537"): `commit-multigraph-n1` 776 us to 608 against the released
  code, with 605 for writing no id at all.
- **One more call under the lock does not bring the convoy back.**
  `docs/concurrency-scaling-investigation.md` had found a header patch
  under the lock through a kept-open stream to be several calls and a
  CCL convoy. One `pwrite(2)` on a kept descriptor is not: commits on
  one graph from 16 and 64 threads are the same as before on CCL, ECL
  and SBCL.
- **Two tests beyond the approved list.** A temp file a killed
  process left under the name the next commit prepares is overwritten
  whole (sequence numbers start again in each process, so the name
  can recur: hence `O_TRUNC`); and a short `write(2)` is continued.
- **`tx-write-vector` is called once a write,** where the stream path
  serialized every write twice.
