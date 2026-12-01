# A head that states its period (#509, unit 1): implementation plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use
> superpowers:subagent-driven-development (recommended) or
> superpowers:executing-plans to implement this plan task-by-task.
> Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** a rule can state the validity of its conclusion from two
body variables, so that a rule over a relation's earlier value
derives in a temporal claim family.

**Architecture:** a third extent policy, `:stated`, and two slots on
the rule record naming body variables. The compiler resolves the
names to the guard's variables and refuses a bad pairing, which the
existing commit validator turns into a refused write. At run time
`%solution-extent` builds the extent from the row instead of from the
premises. Nothing else on the run paths changes: the dedupe key, the
reconcile and the forward step already key on the extent they are
given.

**Tech stack:** Common Lisp (SBCL to verify; no implementation
conditionals are touched), FiveAM, `cl-temporal-extent`.

**Spec:** `docs/superpowers/specs/2026-12-01-derived-claim-validity-design.md`,
§6 and the U1 lines of §11 and §15. Units 2 to 4 get their own plans.

## Global constraints

- Branch `stated-period-509` from `experiment`, in
  `.worktrees/stated-period-509`. One commit per task. No push, no
  merge: Kevin reviews the branch at the end.
- Lisp: spaces only, 80 columns hard, terse comments that point at
  the spec section.
- Run one test with `tests/rules/run-test.sh TEST-NAME`; the suite
  with `tests/rules/run-test.sh RULES-SUITE`, from the worktree. Give
  the worktree its own FASL cache:
  `export XDG_CACHE_HOME=$HOME/.cache/vg-stated-509`.
- Never run the full repository suite by hand; CI does on push.
- Test and helper names share one package (`graph-db/rules-test`):
  every new name starts `stated-` and `rg` finds no earlier use.
- `:premises` and `:none` behave exactly as before. Any existing test
  that needs editing, other than the one spec comparison named in
  Task 1, is a stop-and-report.
- Public repository: commit messages and comments say nothing about
  who consumes the engine.

## Review focus

Inputs the spec implies and no acceptance line names, most likely
first. Each has its test in the task named.

1. A value that returns to an earlier one (A, B, A): every change is
   concluded, and the return is one of them. Task 2.
2. `valid-to` NIL in some solutions and an instant in others of one
   rule: each claim gets its own end. Task 2.
3. A stored `:stated` rule after `close-graph` and `open-graph`: it
   compiles, runs and changes nothing. Task 3.
4. A rule switched from `:premises` to `:stated` by copy, setf, save:
   identity keys on the start, so a claim whose start is unchanged is
   kept with its new end, and none is left at the old version.
   Task 3.
5. A `:stated` rule that also has a `now` loss threshold: the claim's
   end is the stated end, not the flip instant. Task 2.

---

### Task 1: the record and the compiler carry the period

**Files:**
- Modify: `rules/schema.lisp` (the `rule` source and its constraint)
- Modify: `rules/compile.lisp` (`rule-spec`, `%register-def-rule`,
  `def-rule`, `rule-spec-of`, `compiled-rule`, `compile-rule`)
- Modify: `rules/package.lisp` (exports)
- Modify: `tests/rules/compile-tests.lisp:193`, only if its expected
  spec no longer compares equal for want of the two NIL slots
- Create: `tests/rules/stated-period-tests.lisp`
- Modify: `graph-db.asd` (`graph-db/rules-test` components: add
  `(:file "stated-period-tests")` after `"validity-tests"`)
- Modify: `docs/rules.md` ("The store's rule schema")

**Interfaces:**
- Produces:
  - record slots `valid-from`, `valid-to` on `rule`, each a string or
    NIL, initform NIL; accessors `rule-valid-from`, `rule-valid-to`;
  - `rule-extent-policy`'s constraint: `:one-of '(:premises :none
    :stated)`;
  - `rule-spec` slots `valid-from`, `valid-to` (strings or NIL), with
    readers `rule-spec-valid-from`, `rule-spec-valid-to`;
  - `def-rule` and `%register-def-rule` keywords `:valid-from`,
    `:valid-to`;
  - `compiled-rule` slots `valid-from-var`, `valid-to-var`: the
    guard's variable symbols, or NIL. Both are in
    `compiled-rule-vars` when set, so a solution row carries them.
  - All six accessors and readers exported from `graph-db.rules`.

**Resolving a name to a variable.** The guard reads head and body
into a scratch package, so the slot's text is matched to a body
variable by label, never read:
`(find text body-vars :key #'%term-label :test #'string-equal)`.

**Refusals**, each a `rule-compile-error` through `%refuse`, so a
write of such a record is refused at commit by
`%validate-rule-writes`:

| Condition | Reason text contains |
|---|---|
| `:stated` and `valid-from` NIL | `needs valid-from` |
| `valid-from` or `valid-to` set, policy not `:stated` | `only under :stated` |
| a named variable is not one the body binds | `is not a body variable` |
| `valid-from` and `valid-to` name the same variable | `the same variable` |

- [ ] **Step 1: write the failing tests** in
  `tests/rules/stated-period-tests.lisp` (header, `in-package`,
  `in-suite rules-suite`). Fixtures used by every task:

```lisp
(defparameter *stated-head*
  "(claim ?c rtt-claim \"host\" ?h \"changed\" nil nil)")

(defparameter *stated-body*
  "(claim ?new rtt-claim \"host\" ?h \"digest\" ?ons ?d2)
   (claim-current ?new) (claim-valid-from ?new ?start)
   (claim ?old rtt-claim \"host\" ?h \"digest\" ?ons1 ?d1)
   (/= ?d1 ?d2)
   (claim-valid-to ?old ?end) (instant< ?end ?start)
   (instant-offset ?start \"PT24H\" ?until)")

(defun stated-rule (g &rest args)
  "WRITE-RULE of the changed rule; ARGS override its keywords."
  (apply #'write-rule g
         (append args
                 (list :name "changed" :version "1" :family "rtt-claim"
                       :extent-policy :stated
                       :valid-from "?start" :valid-to "?until"
                       :head *stated-head* :body *stated-body*))))
```

  Tests:
  - `stated-record-reads-back`: `(stated-rule g)` returns a record
    whose `rule-extent-policy` is `:stated`, `rule-valid-from`
    `"?start"`, `rule-valid-to` `"?until"`; `rule-spec-of` on it has
    the same three values.
  - `stated-compiles-to-its-variables`: `compile-rule` on it gives
    `compiled-rule-valid-from-var` and `-valid-to-var` non-NIL, both
    members of `compiled-rule-vars`, with `%term-label`s `"?start"`
    and `"?until"`.
  - `stated-pairing-is-refused-at-commit`: each row of the table
    above `signals graph-db.rules:rule-compile-error`:
    `(stated-rule g :valid-from nil)`;
    `(stated-rule g :extent-policy :premises)`;
    `(stated-rule g :valid-from "?nowhere")`;
    `(stated-rule g :valid-to "?start")`. After each, no rule named
    `"changed"` is in the store.
  - `stated-def-rule-carries-the-period`: `%register-def-rule` with
    `:extent-policy :stated :valid-from "?start"` gives a
    `find-def-rule` spec with those values and `valid-to` NIL;
    `undef-rule` in an `unwind-protect`.

- [ ] **Step 2: run them and see them fail.**
  `tests/rules/run-test.sh STATED-RECORD-READS-BACK` and the other
  three. Expected: FAIL, unknown keyword `:valid-from` or an
  undefined accessor.

- [ ] **Step 3: implement** the slots, the constraint, the spec
  fields in every `%make-rule-spec` call that builds a rule's spec
  from a record or a `def-rule`, the two `compiled-rule` slots, and
  the four refusals in `compile-rule` after `body-vars` is known. A
  production's spec leaves both NIL.

- [ ] **Step 4: run the four tests, then the suite.**
  `tests/rules/run-test.sh RULES-SUITE`. Expected: all pass; the
  check count rises by the new checks only.

- [ ] **Step 5: document** the two slots and the third policy in
  `docs/rules.md`, "The store's rule schema": the record's slot list,
  the `one of` sentence, and one sentence that each slot names a body
  variable.

- [ ] **Step 6: commit.**
  `git add rules/schema.lisp rules/compile.lisp rules/package.lisp
  tests/rules/stated-period-tests.lisp tests/rules/compile-tests.lisp
  graph-db.asd docs/rules.md`, message
  `rules: a rule record states its period in two slots (#509)`.

---

### Task 2: the extent comes from the stated period

**Files:**
- Modify: `rules/run.lisp` (`%solution-extent`)
- Modify: `tests/rules/stated-period-tests.lisp`
- Modify: `docs/rules.md` ("Validity of a derived claim")

**Interfaces:**
- Consumes: `compiled-rule-valid-from-var`, `-valid-to-var`
  (Task 1); `%term-value`, `graph-db::%instant-arg`.
- Produces: under `:stated`, `%solution-extent` returns
  `(values extent nil)` where `extent` is
  `(temporal-extent:make-interval (exact-bound from) END :semantics
  :validity :standing :inferred)` and END is `(exact-bound to)`, or
  `(unknown-bound)` when `valid-to-var` is NIL or its value is NIL.
  Premises and thresholds are not consulted. It never returns
  DISJOINT-P true.

**Refusals**, each a `rule-run-refusal` with tag `:rule`, which every
run path already turns into a `:refused` report:

| Condition | Text contains |
|---|---|
| `valid-from`'s value is NIL | `valid-from is not an instant` |
| `valid-to`'s instant is before `valid-from`'s | `valid-to is before valid-from` |

A value that is neither NIL nor an instant is `%instant-arg`'s own
`query-precondition-error`, already reported as `:refused`.

- [ ] **Step 1: write the failing tests.** Seed helper:

```lisp
(defun stated-digest (g host digest from &optional to)
  "One rtt-claim: HOST's digest is DIGEST over [FROM, TO], TO open
when NIL.  Its own transaction; returns the claim."
  ...)

(defun stated-seed (g)
  "h1: d1 Feb 1-28, d2 Mar 1-31, d1 again from Apr 1.  h2: d1 from
Feb 1, never changed."
  ...)
```

  `stated-digest` writes `make-rtt-claim-binary` with subject
  `(:host . HOST)`, relation `"digest"`, object `(:digest . DIGEST)`,
  producer `"scan"`, standing `:observed`, extent `(interval from
  to)` or an interval with `(unknown-bound)` as its end. Dates are
  2026, through `ts`.

  Tests:
  - `stated-rule-derives-one-claim-per-change`: after `stated-seed`
    and `run-rule` of `(stated-rule g)`: report outcome `:derived`,
    derived 2, disjoint-premises 0. The two claims are both of h1,
    with extents exactly `[Mar 1, Mar 2]` and `[Apr 1, Apr 2]`
    (`extent-start` and `extent-end` compared with
    `local-time:timestamp=` on `bound-latest`). h2 has none. (Review
    focus 1: the April claim is the return to d1.)
  - `stated-claim-cites-its-premises`: `premises-of` each claim has
    exactly 2 members, the new value and the one it replaced. (The
    April d1 does not pair with the February d1: equal digests.)
  - `stated-open-end`: a store holding only h3 (d1 Feb 1-28, d2 from
    Mar 1) and the rule with `:valid-to nil`: derived 1, start Mar 1,
    end `bound-unknown-p`.
  - `stated-overlapping-periods-are-refused-until-the-union`: after
    `stated-seed`, the rule with `:valid-to nil` reports `:refused`,
    derived 0, and no claim of `"changed"` exists: the open March
    period overlaps the April one. The docstring says unit 2 of the
    spec turns this into one run and rewrites the test.
  - `stated-valid-to-nil-per-solution` (review focus 2): the body
    with `(claim-valid-to ?new ?until)` in place of its
    `instant-offset` goal gives the March claim the exact end Mar 31
    and the April claim an unknown end, in one run, derived 2.
  - `stated-ignores-thresholds` (review focus 5): the body with
    `(now ?t) (instant>= ?t ?start)` appended derives the same two
    extents as the first test.
  - `stated-bad-instants-are-refused`: on the body of the test
    above, `:valid-from "?until" :valid-to nil` (NIL for the open
    value) reports `:refused`, tag `:rule`, text containing
    `valid-from is not an instant`; on `*stated-body*`,
    `:valid-from "?until" :valid-to "?start"` reports `:refused`
    with `valid-to is before valid-from`, and `:valid-from "?h"
    :valid-to nil` reports `:refused`. After each, no claim of
    `"changed"` exists.
  - `stated-on-a-non-temporal-family` (ruling P7): family
    `"rt-claim"` with head `rt-claim`: derived 1 for h1 (identity
    ignores the extent), and that claim carries an extent.

- [ ] **Step 2: run them and see them fail.** Expected: derived 0
  with disjoint-premises 2 or more, since the policy falls through to
  the intersection.

- [ ] **Step 3: implement** the `:stated` branch at the top of
  `%solution-extent`, before `%premise-extent` is called.

- [ ] **Step 4: mutation check.** Delete the branch, run
  `STATED-RULE-DERIVES-ONE-CLAIM-PER-CHANGE`, see it fail, restore.
  Change `exact-bound to` to `unknown-bound`, run it, see it fail,
  restore.

- [ ] **Step 5: run the suite.** Expected: all pass.

- [ ] **Step 6: document.** In `docs/rules.md`, "Validity of a
  derived claim": a `:stated` paragraph (what it reads, what it
  ignores, the two refusals, the overlap refusal that stands until
  unit 2) and the changed rule as its example, copied from the
  spec's §6.

- [ ] **Step 7: commit.** `git add rules/run.lisp
  tests/rules/stated-period-tests.lisp docs/rules.md`, message
  `rules: :stated takes a derived claim's validity from the body (#509)`.

---

### Task 3: both modes, a reopened store, a changed policy

**Files:**
- Modify: `tests/rules/stated-period-tests.lisp`
- Modify: `rules/run.lisp` or `rules/forward.lisp` only if a test
  here fails, with the cause written in the commit message
- Modify: `CHANGELOG.md`, `docs/vivace-graph-v3-doc.org` (the rules
  chapter, "Rules, forward evaluation and productions"), and a dated
  pointer to the spec in
  `docs/superpowers/specs/2026-09-04-rules-as-producers-design.md` §8

**Interfaces:**
- Consumes: everything Tasks 1 and 2 produce; `enable-forward-rules`,
  `run-rules-is-quiet`, `with-rules-graph-dir`.

- [ ] **Step 1: write the tests.**
  - `stated-forward-step-agrees`: `(stated-rule g)`,
    `enable-forward-rules`, then `stated-seed` in commits. The same
    two claims as Task 2's first test; `run-rules-is-quiet`. Then one
    more commit closes h2's d1 at May 31 and writes d2 from Jun 1:
    one more claim, for h2, `[Jun 1, Jun 2]`; `run-rules-is-quiet`.
  - `stated-rule-survives-a-reopen` (review focus 3): with
    `with-rules-graph-dir`, seed, write the rule, run, close, reopen
    the directory, `run-rule` by name: derived 0, kept 2, swept 0.
  - `stated-older-rule-records-run-unchanged` (spec §11): a
    `:premises` rule written with neither slot (`write-rule` without
    them) has `rule-valid-from` and `rule-valid-to` NIL after a
    reopen and derives what it derived before it. Docstring: a slot
    added to a stored type reads NIL on a record that predates it,
    which is the state this fabricates.
  - `stated-policy-switch-keeps-by-start` (review focus 4): a
    `:premises` rule "seen", head `(claim ?c rtt-claim "host" ?h
    "seen" nil nil)`, body the first three goals of `*stated-body*`
    and its `instant-offset` goal, derives 4 claims after
    `stated-seed`, each with its premise's extent. Copy, set policy
    `:stated`, `valid-from` `"?start"`, `valid-to` `"?until"`,
    version `"2"`, save; one `run-rule` reports derived 0, kept 4,
    swept 0, every claim's end is its start plus 24 hours, and every
    claim's `claim-rule-version` is `"2"`.

- [ ] **Step 2: run them.** A failure is a defect in scope: fix it in
  the file that owns it, add the mutation that shows the test bites,
  and say what was wrong in the commit message. If all pass on first
  run, mutate `%solution-extent`'s `:stated` branch once more and
  confirm `stated-forward-step-agrees` fails.

- [ ] **Step 3: run the suite, then the build-warning check.**
  `tests/rules/run-test.sh RULES-SUITE` and
  `tests/check-build-warnings.sh`. Expected: all pass, no new
  warning.

- [ ] **Step 4: documentation.** `CHANGELOG.md`: one entry under the
  unreleased heading. The manual's rules chapter: the `:stated`
  policy beside the other two, in the manual's own words. The
  rules-as-producers design, §8: one dated line, "extended by
  2026-12-01-derived-claim-validity-design.md §6".

- [ ] **Step 5: commit.** Explicit paths, message
  `rules: :stated in forward mode, across a reopen and a policy change (#509)`.

- [ ] **Step 6: hand back.** Report the branch, the three commits,
  the suite's check count before and after, and anything in "Review
  focus" that behaved otherwise than written.
