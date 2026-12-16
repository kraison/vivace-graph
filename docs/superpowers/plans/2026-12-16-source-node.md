# Export the same-store source lookup: implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** `graph-db.spacetime:source-node`, the lookup write-time linking
uses, exported and usable inside a transaction (#647).

**Architecture:** a public function over `%same-store-candidates`
(`spacetime/link.lisp`), which already reads the index and the open
transaction's creates.

**Tech stack:** Common Lisp (SBCL), FiveAM.

**Spec:** the body of #647 (approved by Kevin, 2026-12-16, with
kraison/cl-llm#111's design).

## Global constraints

- Lisp: spaces only, 80 columns at most, terse comments pointing at #647.
- No host names in this public repo.
- `source-node` never signals for what it cannot find, and changes
  nothing that write-time linking or the sweep answers.

## Review focus

1. The open transaction belongs to another store: its creates must not
   answer for GRAPH. Test in Task 1.
2. A record deleted earlier in the same transaction: not returned. Test
   in Task 1.
3. A namespace with sources but none declared in GRAPH's schema: NIL,
   not an error (`%same-store-candidates` already handles a class with
   no index in GRAPH). Test in Task 1.

---

### Task 1: `source-node`

**Files:** modify `spacetime/link.lisp`, `spacetime/package.lisp`;
create `tests/spacetime/source-node-tests.lisp`, last in
`graph-db/spacetime-test`'s components in `graph-db.asd`.

**Interfaces (produces):** `(source-node graph namespace key)`, exported
from `graph-db.spacetime`, defined in `spacetime/link.lisp` after
`%same-store-candidates`. => the one live record, or NIL; with several,
NIL and `:ambiguous` as the second value. The candidates are
`%same-store-candidates` over `(%transaction-creates)` filtered to nodes
whose `graph-db::node-graph` is GRAPH, then without deleted ones.
Docstring: what it returns, inside or outside a transaction, same
store only, and the trap that `resolve-endpoint` is the cross-store
reader and refuses a transaction.

Fixture: as `tests/spacetime/endpoint-edge-tests.lisp` (a store with
`ee-thing` and `ee-twin`, two sources of one namespace); prefix `sn-`;
grep `tests/spacetime/` before naming.

- [ ] **Step 1: failing tests**, `sn-` names:
  - `found-by-key`: a committed thing: that node.
  - `none`, `unregistered-namespace`: NIL, no signal.
  - `created-in-the-same-transaction`: found inside that transaction.
  - `deleted`: deleted in an earlier transaction: NIL; deleted earlier
    in the same transaction: NIL.
  - `ambiguous`: two sources of one namespace with the key: NIL and
    `:ambiguous`.
  - `another-store`: the record only in a second open store: NIL, and
    a transaction open on that second store, which created the record,
    does not make GRAPH answer it.
  - `outside-and-inside-a-transaction`: the same answer.
  - `memory-backend`: found in a memory graph.
- [ ] **Step 2:** run; they fail (undefined function).
- [ ] **Step 3:** implement.
- [ ] **Step 4:** verify: `tests/run-system-tests.sh graph-db/spacetime-test` exits 0.
- [ ] **Step 5:** commit: `spacetime: export source-node, the same-store
  lookup, usable inside a transaction (#647)`.

### Task 2: documents (session)

- [ ] The manual's "Edges under claims" section: `source-node` beside
  `resolve-endpoint`.
- [ ] `CHANGELOG.md` under Unreleased; `docs/codebase-notes.md`: finding a
  record by key inside a transaction.
- [ ] Commit; coverage of the change read; `Ready for review:` on #647.
