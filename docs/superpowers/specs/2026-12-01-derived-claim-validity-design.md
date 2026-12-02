# Validity of a derived claim: one meaning, completed

Design for vivace-graph#509. Written 2026-12-01 for Kevin's approval.
"Decided" is Kevin's. Everything under "Calls I made" (§13) is
Claude's and stands until he corrects it.

**This revises two earlier decisions**, both for temporal families
only: the forward-rules design's §5.2, "one whose body has a loss
threshold is retracted at the flip instant", and ruling T4-R3, "the
first solution's extent is the one kept". §11 lists what changes for
a store that has rules today.

## 0. The problem

A rule's conclusion in a temporal claim family carries a validity
extent, and today that extent means three different things depending
on how the conclusion came about.

1. **Premises that never hold at once derive nothing** (#509's
   report). A rule that joins a relation's current value with an
   earlier one finds its two premises' extents disjoint, counts the
   solution under `disjoint-premises` and derives no claim.
2. **Several derivations of one head are refused** (#509's comment).
   A head that keeps fewer variables than the body binds is reached by
   several premise sets, each with its own overlap. They are two live
   claims of one base tuple with overlapping validity, which the
   family's commit validator refuses.
3. **A conclusion whose period has ended is retracted, even where its
   end is known.** `a-loss-threshold-retracts-at-its-flip-instant`
   (`tests/rules/forward-tests.lisp`) pins it: the extent's end is the
   flip instant, and when that instant passes the claim is retracted.
   For a derived claim "believed" and "holds now" are therefore one
   thing, and "what did this rule conclude as of last March" can only
   be answered from retracted claims.

The engine is closer than that list suggests. A rule whose body does
not restrict its premises to the open ones already derives a closed
period and keeps it current (§10, first measurement). What is missing
is a single meaning that all three cases follow.

## 1. Decided: the meaning

> A derived claim of a temporal family holds at every instant at
> which its rule concludes it from the claims believed now.

Stored, that is one claim per **run**: a maximal period over which the
rule concludes one base tuple (producer, subject, relation, object).

What follows from it:

- **One derivation** holds while all its premises hold: the
  intersection of their extents, as today.
- **Several derivations** of one base tuple hold while any of them
  does: the union, merged into runs that do not overlap.
- **Believed and holding are two things.** A run that has ended stays
  current, with a closed end. `claim-current/1` on a derived claim
  means "the rule still concludes this period from what is believed";
  whether it holds now is its validity.
- **Retraction means support was withdrawn.** A derived claim is
  retracted when there is no longer any instant at which the rule
  concludes it: a premise was retracted, the rule was retired.
- **The clock concludes nothing ahead of time.** A gain threshold
  derives nothing before its flip instant, as today; a loss
  threshold's flip instant, being already known, is written as the
  end. A premise whose own validity lies in the future passes through
  as it does today: the run is written with the start its premises
  give it.
- **A rule that reads the past is outside this meaning,** because its
  premises are not a state of the world at one instant. It says so,
  and states its conclusion's period itself.

It applies where the head's family is temporal and the extent policy
is `:premises`. A non-temporal head family and `:extent-policy :none`
behave exactly as they do today.

## 2. Goals, non-goals, anti-goals

**Goals**

- G1. A rule over a relation's earlier value derives in a temporal
  family, with a period its author states.
- G2. Several derivations of one head become runs, never a refusal.
- G3. The history of a conclusion's periods is read from current
  claims: `claim-current` and a validity test answer "what held at T,
  as believed now".
- G4. `run-rules` and the forward step agree, in the forward-rules
  design's sense: neither undoes what the other wrote, and
  `run-rules` after a step changes nothing. They do not see the same
  changes (§4.1).
- G5. A full pass does not read a relation's closed history to find
  what holds now (§10: one relation in the measured store is 98%
  history). §4.2 says how far the indexes of today carry that.

**Non-goals**

- Aggregates maintained from deltas.
- Recursive strata under the new meaning. They keep today's behaviour
  (§8.6).
- An index for interval joins. §10 says when one would be needed.
- Any change to non-temporal families.

**Anti-goals**

- A validity that depends on how many ways, or in what order, a claim
  was derived.
- Two modes that disagree, so that one undoes the other.
- A full pass whose cost grows with the store's history.
- A closed period that silently vanishes when its head is derived
  again.

## 3. Approaches

- **A. Only the fixes #509 lists.** A head that states its period, or
  a policy that takes one named premise's extent. Fixes gap 1. Gap 2
  stays a refusal and gap 3 stays, so a store ends up with two kinds
  of conclusion: those with a history and those without.
- **B. One meaning, completed** (§1). Fixes all three. Costs a merge
  of runs on the write paths, a run identity that moves when runs
  merge, and a full pass that has to be told apart from a rebuild of
  history.
- **C. Store no validity on derived claims; answer "as of" by running
  the rule as a query at that instant.** No change to what is stored.
  Each question is a run from scratch, and listing a conclusion's
  periods means sweeping every change point.
- **D. One stored claim per derivation, merged at read.** Breaks the
  temporal family's rule that no instant sees two claims of one base
  tuple, and moves the merge into every reader.

**Kevin picked B** (2026-12-01): it is the only one under which a
conclusion's history has one form, and C and D move the cost to every
read.

## 4. The mechanism: one reconcile per base tuple

Everything below rests on one operation, the **tuple reconcile**.
Given a rule and one base tuple:

1. Evaluate the body with the head bound to the tuple, **over all
   time**: as written, with no restriction to the present. A gain
   threshold stays a test and bounds the start; a loss threshold is
   not a test here and only bounds the end (§8.1).
2. Each solution has an extent: the intersection of its premises'
   extents and its thresholds' bounds, or the stated period (§6). An
   empty intersection drops the solution and counts under
   `disjoint-premises`, as today.
3. Merge the solutions' extents into runs (§7.1). A run's premises
   are the union of the premises of the solutions merged into it.
4. Reconcile with every claim this producer holds for the tuple,
   matched by extent start, which is what the identity keys on:
   - a run whose start a claim already has: the claim is kept, its
     end, rule version and provenance refreshed, and re-opened if it
     was retracted;
   - a run with a new start: a claim is constructed;
   - a current claim whose start no run has: retracted.

The head-bound evaluation, the keep/construct/retract logic and the
provenance reconcile all exist: this is the targeted path
(`%rederive-dependents`, `rules/run.lisp`) with a merge added at step
3 and "every claim of the tuple" as its sweep set.

Three things decide **which tuples** are reconciled:

- **The forward step.** The heads of the solutions a delta reaches
  through the rule's positive variants, and the derived claims that
  cite a lost or changed premise (`dependents-of`), as today. Each
  such tuple gets a tuple reconcile.
- **The full pass** (`run-rule`, `run-rules`, and the run
  `enable-forward-rules` does). The body is evaluated **as of the
  evaluation instant** (§8.2), which gives the tuples that hold now.
  That set is compared with the producer's current claims whose
  extent contains the evaluation instant. A tuple in one and not the
  other gets a tuple reconcile. A tuple in both is left alone, apart
  from the rule-version refresh a kept claim gets today. Both reads
  are a **selection**: they run under a snapshot before any write
  transaction opens, and nothing is written from them (§4.2).
- **The history pass** (§8.3). Every tuple the body derives over all
  time, and every tuple the producer holds a current claim for.

So closed runs are written by the tuple reconcile and are never
touched by a full pass.

### 4.1 What a full pass does not see

A change confined to the past, a premise back-dated into a period
already over, or a closed premise retracted, leaves every tuple's
"holds now" as it was. A full pass therefore does not notice it. The
forward step does, because the change is a delta, and so does a
history pass.

So **history is exact under forward mode, and after a history pass.**
A store that only calls `run-rules`, and a premise in another store
of a `:scope` (the forward step reads one store's commits), keep the
present exact and repair the past only when asked. §13 lists this as
the call most worth Kevin's check: the alternative is a full pass
that takes the changes since its last run from the touched-at index
(`claim-touched-after/4`), which is a fifth unit.

### 4.2 Selection and write are separate

The validity index answers nothing inside a read-write transaction
(`%validity-route`, `rules/facts.lisp`), and today a single-store
full pass evaluates inside its write transaction. So the full pass
splits in two:

1. **Selection**, read-only, under a snapshot, with no transaction
   open: the as-of-now evaluation and the read of the producer's
   claims that hold now. A concurrent writer can make it stale. That
   costs a tuple reconciled needlessly, or one missed until the next
   pass or that writer's own delta; it never costs a wrong write.
2. **Write**: the tuple reconciles, in one transaction as the
   targeted path is today, each re-deriving its tuple inside it. What
   is written is serialised against concurrent premises exactly as
   now.

How far today's indexes carry G5:

- The body's **first** claim goal, key unbound, is answered by the
  validity index: it reads the present.
- A **later** goal, its key bound by the join, reads that key's own
  claims and filters them. It costs that key's history, not the
  relation's.
- The **producer's claims that hold now** are read through the
  validity index on the head's relation when the head's subject
  namespace is a literal, and filtered to the producer. A head with a
  variable namespace falls back to `claims-by-producer`, which grows
  with the producer's history; `compile-rule` says so.

A keyed validity read would remove the second cost. It is not in
these units; U3's acceptance measures whether it is needed.

## 5. The units

Four, each its own branch and PR into `experiment`, in this order.

| Unit | What | Fixes |
|---|---|---|
| U1 | A head that states its period (§6) | gap 1 |
| U2 | The union across derivations, and the tuple reconcile (§7) | gap 2 |
| U3 | Ended periods stay current: loss thresholds as bounds, the full pass as of now, the history pass, `claim-valid-now/1` (§8) | gap 3 |
| U4 | `not` over a claim, under the meaning (§9) | gap 3 for rules with negation |

U1 before U2 leaves one known refusal: two stated periods of one
tuple that overlap (a value that changes twice inside the stated
window) are still refused until U2 merges them.

## 6. U1: a head that states its period

- `extent-policy` gains a third value, `:stated`.
- The `rule` record, `rule-spec`, `make-rule-spec` and `def-rule` gain
  `valid-from` and `valid-to`: each the name of one of the body's
  variables, as text (`"?start"`).
- Under `:stated` a solution's extent runs from `valid-from`'s value
  to `valid-to`'s. Premises and thresholds contribute nothing to it;
  the body's tests are tests and nothing more.
- `valid-from` is required under `:stated` and must be an instant in
  every solution. `valid-to` may be absent or NIL, which is an unknown
  end. A `valid-from` that is not an instant, or a `valid-to` before
  it, is a `rule-run-refusal` naming the rule: an author's error, not
  a solution to drop quietly.
- Naming either slot under another policy, or `:stated` without
  `valid-from`, is refused at commit, like the other constraints on
  the record.
- `:stated` on a non-temporal family attaches the extent and it plays
  no part in identity, as `:premises` does there (ruling P7).

#509's rule, with the period it means:

```lisp
(def-rule "changed" :version "1" :family f
  :extent-policy :stated :valid-from "?start" :valid-to "?until"
  :head "(claim ?c f \"ns\" ?k \"changed\" nil nil)"
  :body "(claim ?new f \"ns\" ?k \"rel\" ?ons ?d2)
         (claim-current ?new) (claim-valid-from ?new ?start)
         (claim ?old f \"ns\" ?k \"rel\" ?ons1 ?d1) (/= ?d1 ?d2)
         (claim-valid-to ?old ?end) (instant< ?end ?start)
         (instant-offset ?start \"PT24H\" ?until)")
```

The `now` test of the original body is gone: the period says when the
conclusion holds, so nothing has to stop holding at evaluation time.
With it goes the restriction of `?new` to the open value, so the body
says that `?old` ended before `?new` began; without that a
relation's first value would count as a change from its later ones.

`valid-from` and `valid-to` each name **one variable** the body
binds. Anything computed is computed in the body, as `?until` is.

## 7. U2: the union across derivations

### 7.1 Merging into runs

For a temporal head family under `:premises` or `:stated`, the
solutions of one base tuple are sorted by start and merged when they
**intersect or abut**. Extents are closed intervals and the stores'
convention ends one value a nanosecond before the next begins, so two
extents abut when the later start is at most one nanosecond after the
earlier end. An unknown end absorbs every later solution.

This needs `extent-union` in `cl-temporal-extent`, in its own PR as
`extent-intersection` was: for two extents that intersect or abut,
the earlier effective start and the later effective end; semantics
and standing as the caller gives them.

T4-R3 (keep the first solution's extent) no longer applies to a
temporal family: the run is the union, which does not depend on
order. It still applies to a non-temporal family, where an extent is
not part of identity and two disjoint periods cannot be one claim.

### 7.2 The paths

With U2 the forward step and the targeted path use the tuple
reconcile (§4) for a temporal head family. The full pass still
evaluates the body as written until U3; it groups its solutions by
base tuple and merges them the same way, so both modes agree.

### 7.3 Identity moves

A run's identity includes its start. When a new derivation extends a
run backwards, or two runs merge, a claim is retracted and another
constructed or extended. That is correct on the transaction axis: the
store no longer believes a run began at the old instant. Provenance
follows without help, since `derived-from` records are reconciled per
derived claim.

## 8. U3: ended periods stay current

### 8.1 A loss threshold bounds, and no longer retracts

In a sequenced rule (§8.6), `(now ?t) (instant< ?t ?d)` contributes
the end `?d` to the extent, as it does today, and is not a test in
the tuple reconcile. After `?d` the claim is still derived, still
current, and no longer valid. This is the sentence of the
forward-rules design that changes.

A gain threshold is unchanged: nothing is derived before its flip
instant, and its timer is what derives the claim at that instant.

### 8.2 The full pass is evaluated as of the evaluation instant

In a full pass of a sequenced rule every claim goal over a temporal
family is restricted to claims valid at the evaluation instant. Where
the goal already says `claim-current`, that is the fused
`claim-current-valid/10` the compiler writes today, so the validity
index answers it. Thresholds are tests, as today. Goals that read
validity as data (`claim-valid-from/2` and the others) are untouched.

The rule's author therefore writes a body with no "open only"
filters, and the engine decides when to read the present and when to
read all time.

### 8.3 The history pass

`run-rule` and `run-rules` gain `:history t`, and
`enable-forward-rules` passes it through: the body evaluated over all
time and every tuple reconciled. It is how a new rule is applied to a
store that already has a history, how history is rebuilt after a
rule's version changes, and the repair of last resort. Without it a
closed run keeps the rule version that wrote it, which is how a
reader tells rebuilt history from old.

### 8.4 `claim-valid-now/1`

A reader that wants "holds now" has no single goal for it: an open
end is NIL, and a threshold on `claim-valid-to/2` has no flip instant
for NIL. `(claim-valid-now ?c)` is true when the evaluation instant
is inside `?c`'s validity. The compiler records it as a gain
threshold on the start and a loss threshold on the end, so a
production over a derived relation hears `:added` when a run starts
and `:lost` when it ends, by a write or by a timer.

### 8.5 Timers

Gain timers are unchanged. A loss timer of a sequenced rule now leads
to a tuple reconcile that changes nothing; the builder may stop
scheduling it. Loss timers remain what drives `claim-valid-now/1`.

### 8.6 Which rules are sequenced

A rule is **sequenced** when its head family is temporal, its policy
is `:premises`, its stratum is not recursive, and its body holds only
claim goals, `claim-absent/7`, tests, thresholds and `not` over tests.
U3 applies to sequenced rules. Every other rule keeps today's full
pass and today's sweep, and `compile-rule`'s result says which a rule
is and why. A `:stated` rule is evaluated as written in every pass,
and its sweep in a full pass leaves alone any run that ended before
the evaluation instant.

## 9. U4: `not` over a claim

*Built 2026-12-02. The build narrows this section in one place: a
blocker is one claim goal and its tests, not a join of claims. That
and the plan's other calls are in
`docs/superpowers/plans/2026-12-02-not-over-a-claim-509.md`.*

Until U4 a rule with `not` over a claim goal is not sequenced, so its
conclusion is retracted when a blocker appears, as today.

With U4, in the tuple reconcile, a solution's extent is its positive
premises' intersection **minus** the union of its blockers' extents.
A blocker is a solution of the negated goals under the outer
bindings; its extent is the intersection of its claims' extents, and
a blocker with no extent blocks all time. What is left may be several
pieces, each a run. This needs `extent-difference` in
`cl-temporal-extent`. In the full pass the negated goals are
restricted to the evaluation instant like any other, so negation
there is ordinary.

**Currency stays the body's business** (#479). A blocker is whatever
the negated goals match, so a retracted blocker still blocks unless
the body tests `claim-current` inside the `not`, as `docs/rules.md`
tells authors today.

**A change under a `not` selects tuples; it does not go to the full
pass.** The forward-rules design sends it there because a negated
goal has no delta form that derives or retracts. It has one that
*selects*: the rule's body with the negated goals made positive and
restricted to the changed claim. Its solutions' heads are exactly
the tuples that blocker can block, and each gets a tuple reconcile.
That reaches a blocker written or retracted for a period already
over, which a full pass would not see (§4.1).

## 10. Measured

On a copy of a 940,000-claim store, SBCL 2.6.6, engine at 74c287f,
2026-12-01.

- **A closed period is already kept when the body does not ask for
  open premises only.** A clock-threshold rule over a relation with
  1,007 claims (26 open) derived 25 runs, one of them a period that
  had ended eleven hours later, current and with a closed end. 980
  solutions were dropped as disjoint. 0.23 s from scratch, 0.12 s
  again.
- **History is most of the store.** Of one relation's 99,400 claims,
  2,055 are open: 98% is closed history. A full pass that reads it
  all pays for it on every run and every start.
- **A three-way join over all of that history** derives 1,030 heads
  in 52.9 s from scratch. Restricted to open premises the same join
  derived 435 in 17.5 s. In the temporal family the unrestricted rule
  is refused for overlapping validity, which is gap 2.

What is not measured: the forward step under the tuple reconcile, and
the validity index's cost in a full pass (#500 is open on it). Both
are in the acceptance of the unit that introduces them.

### 10.1 Unit 3, before and after

The same copy, SBCL 2.6.6, 2026-12-01; before at 564a72b, after at
9f3e8cd; other suites ran on the host during both. Three rules with
no "open only" filter, heads in the temporal family: a clock rule
over the 1,007-claim relation, the three-way join, and a `:stated`
rule over a relation's earlier value.

| | Before | After |
|---|---|---|
| Clock rule, from scratch | 0.60 s | 0.63 s |
| Clock rule, again | 0.08 s, 6,042 inferences | 0.05 s, 334 inferences |
| Join, from scratch | 62.6 s, 1,030 runs | 7.0 s, the 435 that hold now |
| Join, again | 14.7 s | 0.4 to 0.7 s |
| Join, `:history t` | | 52.4 s, the other 595 runs |
| `:stated` rule, from scratch and again | 0.16 s, 0.04 s | 0.16 s, 0.04 s |
| `enable-forward-rules` | 13.5 s | 0.38 s |
| `run-rules` behind the forward steps | 17.6 s | 0.44 s |
| One change and its forward step | 0.08 to 0.12 s | 0.08 to 0.14 s |

- **A plain pass no longer pays for history.** The join's rerun fell
  from 14.7 s to under a second, and the run `enable-forward-rules`
  makes from 13.5 s to 0.38 s.
- **The first goal has to reach the validity index.** The join's body
  puts two comparisons between its first claim goal and that goal's
  `claim-current`. With the restriction written right behind the
  claim goal and the test left where it was, nothing fused and the
  rerun took 9.4 s. The as-of reading now moves the test up
  (`%as-of-goals`).
- **A keyed validity read is not filed.** With the first goal on the
  index, the later goals of the join read their own keys' claims and
  the whole selection takes under a second for 435 tuples.
- **The forward step costs what it did.** The tuple reconcile reading
  over all time adds nothing measurable to a step.
- **History is derived when asked.** `:history t` on the join costs
  what the full pass cost before.

### 10.2 Unit 4, before and after

The same copy, SBCL 2.6.6, 2026-12-02; before at 3f1d95d, after at
3f2900a; a bench ran on the host during both. The clock rule of 10.1
with a `not` over a claim added, written twice: with a plain `not`,
and with `claim-current` tested inside it. The relation under the
`not` holds no claim until the run writes one.

| | Before | After |
|---|---|---|
| Sequenced | no | yes, both forms |
| From scratch | 1.31 s, 0.49 s | 1.24 s, 0.38 s |
| Again | 0.21 s, 7,048 inferences | 0.14 s, 359 inferences |
| `:history t` | | 0.36 s, the one closed run |
| `enable-forward-rules` | 0.76 s | 0.09 s |
| A blocker written, its step | 0.34 s, the full path | 0.51 s the first, the forward path |
| That blocker retracted, its step | 0.51 s, the full path | 0.02 s |
| `run-rules` behind the steps | 0.43 s | 0.03 s |

- **A blocker closes the conclusion and no longer retracts it.**
  Before, the blocked host's claim was retracted. After, it is
  current with its end a nanosecond before the blocker begins.
- **Currency is the body's business, as before** (#479). With the
  plain `not` the retracted blocker still blocks in both columns:
  before, the claim stays retracted; after, its run stays ended.
  With `claim-current` inside the `not` the claim comes back, open.
- **A change under a `not` costs a tuple, not the rule.** The step
  takes the forward path and reconciles the one host. The first such
  step pays for compiling the selecting variant.
- **A plain pass reads the present** for a rule with a `not` too: the
  rerun's inferences fall from 7,048 to 359.

## 11. What changes for a store with rules today

- **Non-temporal head families and `:extent-policy :none`:** nothing.
- **A temporal head family with a loss threshold:** after U3 the
  claim is no longer retracted at its flip instant. A reader that
  used `claim-current` to mean "holds now" says `claim-valid-now`
  instead. This is the one change an existing consumer has to act on.
- **A temporal head family with an unfiltered body:** a full pass no
  longer re-derives closed history; `:history t` does.
- **A rule that was refused for overlapping validity** now derives.
- **The stored `rule` type gains two slots.** A store written before
  U1 must open and run unchanged.
- **Tests that pin the old behaviour** are rewritten to pin the new
  one in the unit that changes it, each named in that unit's PR:
  `a-loss-threshold-retracts-at-its-flip-instant` first among them.

## 12. Docs that travel

`docs/rules.md` ("Validity of a derived claim", the threshold
section, the lost-derivations table, the rule record), the manual's
rules chapter, `docs/codebase-notes.md` where it names a changed
function, and a dated note in the forward-rules and
rules-as-producers designs pointing here.

## 13. Calls I made

- The period is stated in two slots of the rule record, not in the
  head's text or as body goals: the head stays a claim pattern, and
  the record's commit constraints can check the pairing.
- A stated period that starts in the future is written as stated. The
  author asked for it; no timer is involved.
- "Abut" is one nanosecond, the stores' own convention.
- The history pass is asked for, never inferred from a version
  change.
- `claim-valid-now/1` as the name of the reader's goal.
- Rules with `not` over a claim, and recursive strata, are left on
  today's behaviour rather than given an approximation: a wrong
  period is worse than a retraction.
- Four units, not the three first proposed: `not` is its own.
- **A full pass repairs the present only (§4.1).** History is exact
  under forward mode or after a history pass. The alternative, a full
  pass fed from the touched-at index, is left out.
- The full pass selects under a snapshot and writes in a transaction
  (§4.2), rather than teaching the validity index to read inside a
  write transaction.
- A premise's future validity passes through as today; only clock
  thresholds wait for their instant. No new kind of timer.
- A later goal of a join still reads its key's history in a full
  pass; a keyed validity read waits for a measurement that asks for
  it.
- A change under a `not` selects tuples through a positive variant
  of the negated goals (§9).
- U1 lands with the overlap refusal still possible for stated
  periods, rather than waiting for U2.

## 14. Left to the builder

- The exact fuzzy-bound arithmetic of `extent-union` and
  `extent-difference`, within "earlier effective start, later
  effective end".
- Whether the tuple reconcile shares code with `%rederive-dependents`
  or replaces it.
- Whether to stop scheduling loss timers for sequenced rules.
- The wording of `compile-rule`'s "sequenced, or why not".
- How `:scope` (premises in other stores) reaches the tuple
  reconcile; the meaning does not change with the store a premise is
  in.

## 15. Acceptance

**U1**
- #509's rule, written as in §6, derives one claim per change, with
  the stated period, in a temporal family; `run-rule` and the forward
  step agree.
- A store written before U1 opens, and its rules run unchanged.
- The refusals of §6 are each pinned.

**U2**
- A head reached by two premise sets with overlapping extents derives
  one run; with a gap between them, two.
- Solutions in any order give the same runs.
- A run extended backwards by late data keeps its provenance.
- `run-rules` after a forward step changes nothing (the suite's
  `run-rules-is-quiet`).

**U3**
- After a loss threshold's flip instant the claim is current, its end
  is the flip instant, and `claim-valid-now` is false of it.
- A premise that closes closes its conclusion at the same instant; a
  premise that is retracted retracts it.
- A head derived, ended and derived again holds two current claims.
- A full pass's selection takes the validity route for its first
  claim goal and for the head's relation, shown by the route's own
  report and by its inference count staying flat as closed history is
  added to those relations.
- The full pass of the measured store's three-way join is timed
  before and after; the result decides whether a keyed validity read
  is filed.
- A change confined to the past is reconciled by the forward step and
  by `:history t`, and left alone by a plain full pass: all three
  pinned.
- A production over `claim-valid-now` hears `:lost` at a known end
  with no write.
- The forward step's cost on the measured store is recorded before
  and after, per `docs/perf-baselines.md`.

**U4**
- A conclusion blocked for a period in its middle holds two runs, and
  one run again when the blocker is retracted (the body testing
  `claim-current` inside the `not`), each by a forward step alone.
- A blocker written for a period already over splits a closed run.
- A blocker with no extent retracts the conclusion.
