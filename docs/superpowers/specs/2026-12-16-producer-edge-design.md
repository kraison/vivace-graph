# A claim's edge to its producer's record

GH #646. Decided 2026-12-16: a derived claim gets an edge to the
record of the rule that made it, written by the claim layer from the
producer string. This is the design; the plan follows it.

## 0. The problem

A rule writes each claim it derives with `producer` `"rule/NAME"`
(`rule-producer`, `rules/run.lisp`); a production's firings carry
`"production/NAME"`. When the store holds the rule, the rule is a
record: `def-rules-schema` declares RULE and PRODUCTION as sources,
identity `(:namespace :rule :key-slot name)` and
`(:namespace :production :key-slot name)`, the same kind of node a
claim's subject is linked to. So a derived claim names a stored record
by a string, the pattern #630 and #632 removed for a claim's ends and
for a claim about a claim.

## 1. Decided

- **An edge, derived from the producer** (Kevin, 2026-12-16, on #646).
  The producer string stays: it is part of the identity tuple, the
  name every writer has, and what `claims-by-producer` and
  `delete-claims-by-producer` read. `rule-version` stays a slot: the
  edge reaches the rule, the version says which one.
- **Written by the claim layer, from the producer** (Kevin,
  2026-12-16), as a claim's edge to its subject is (#369): the slot is
  the truth and the edge follows it, wherever the claim is written.
  Chosen over writing it in the rules layer's own writer, which would
  miss a claim with a rule's producer written any other way and would
  need a sweep of its own.
- **Measured first** (`bench-rule-edge`, `docs/perf-baselines.md`,
  #646): with the record in hand a derived claim writes at 0.86 of
  today's rate (0.74 to 0.96), found by name at each write 0.77 (0.70
  to 0.84); 160 bytes more a claim. A claim's rule is 2.4 times faster
  by the edge; a rule's claims are no faster.

## 2. Goals, non-goals, anti-goals

Goals:

- A claim whose producer names a record in the claim's own store has
  an edge to that record, however the claim was written: a rule run, a
  forward step, a production, a consumer's own `make-claim`, a store
  rebuilt by writing its claims again.
- One mechanism with the subject and object edges: the same switch to
  defer it, the same sweep to repair it, the same rule that a link
  failure never fails the write.
- The claim layer stays domain-neutral. It knows "a producer prefix
  names the records of a namespace", not rules.

Non-goals:

- Replacing the producer slot, or any change to the identity tuple,
  the identity key or the producer index.
- An edge for a producer that is not a record (an ingest, an
  operator, a model): no prefix is registered for it, so it pays one
  table lookup and gets nothing.
- An edge to a record in another store. Rules are stored per store.

Anti-goals, a failure even if it works:

- A claim write that fails, or is refused, because its producer's
  record is missing, retired or ambiguous.
- A change to what an existing reader answers: `node-claims`'s
  `:either`, `claim-endpoint`'s two roles, `claims-by-producer`.
- A rule run slower than the bench's "given" rate where the run holds
  the record.

## 3. Approaches

1. **The claim layer derives it, from a registered producer prefix
   (chosen).** See section 4.
2. **The rules layer writes it** in its one claim writer, with the
   record it holds. Covers every writer the engine has (rule runs,
   forward steps and firings all go through it) and changes nothing in
   the claim layer; a claim written another way gets no edge, so the
   edges into a rule can miss some of its claims, and repair is a
   second sweep.

## 4. The claim layer

### 4.1 A producer prefix names a namespace

```lisp
(def-producer-namespace "rule" :rule)
```

Producers spelled `PREFIX/NAME` name the record of NAMESPACE whose
identity key is NAME. Image-wide, as `*namespace-sources*` is: a table
`*producer-namespaces*` from prefix string to namespace keyword.
Evaluating it again with the same pair is a no-op; a different
namespace for a registered prefix signals. The prefix is the text
before the producer's first `/`, the name the rest; a producer with no
`/`, or an unregistered prefix, has no record.

### 4.2 The edge class

`producer-of`, beside `subject-of` and `object-of` in
`spacetime/claim.lisp`: slotless, no default store, direction claim to
record. A cache of one resolution, as they are.

### 4.3 At write time

The producer step runs in the same transaction as the claim, after
it, in both write paths:

- a vertex claim: `%link-claim-at-write`, from the wrapper
  `def-claim-classes` puts on each constructor;
- a link claim: `%make-link-claim`, `spacetime/claim-link.lisp`, after
  `make-edge`; the edge then starts at an edge (#632).

Steps:

1. No registered prefix, or the family opted out (4.4): nothing.
2. A `:producer-node` given: verified as a source of the namespace
   whose identity key is the name (`%verify-endpoint-node`), else
   `endpoint-mismatch`, the caller's error as for a given subject. It
   is stripped before the raw constructor, as `:subject-node` is.
3. Not given: `%single-same-store-candidate` on (namespace, name) in
   the claim's own store, the open transaction's creates included.
   None: no edge. Several: `endpoint-link-skipped`, no edge.
4. `make-producer-of :from claim :to record`. A failure is logged and
   swallowed, never signalled (#161, #369).

`*link-claims-at-write*` nil defers this edge with the others; a given
`:producer-node` is still verified.

### 4.4 A family that opts out

`def-claim-classes` takes `:producer-links` (default true). False:
the family's claims never get the edge, at write or by the sweep. The
rules layer's `derivation` family opts out (5.1).

### 4.5 The sweep

`link-claim-endpoints` links a missing `producer-of` too:

- `%missing-endpoints` adds a producer entry when the claim's
  producer has a registered prefix, its family does not opt out, and
  it has no live `producer-of` edge.
- `%sweep-collect` also visits a family's link claims, for this edge
  only: a link claim is its own subject and object edge.
- The producer entry resolves in the claim's own store
  (`%same-store-candidates`), not through `resolve-endpoint`, which
  looks in the registered class's store.
- `%sweep-write` looks a link claim up with `lookup-edge-end`.

The counts it returns cover the producer entries with the others.

### 4.6 Reading

- `claim-endpoint` takes `:producer`: the record, or nil. `claim-
  endpoints` still returns the subject and object only.
- `node-claims` takes `:role :producer`: the claims whose producer is
  NODE, from its incoming `producer-of` edges, with every filter it
  has. `:either` stays the subject or the object.
- Prolog reaches it with the edge functors:
  `(outgoing-edges ?claim producer-of ?e ?rule)` and
  `(incoming-edges ?rule producer-of ?e ?claim)`. No new functor.

## 5. The rules layer

### 5.1 The schema

`def-rules-schema` registers `"rule"` to `:rule` and `"production"` to
`:production`, and declares `derivation` with `:producer-links nil`.
`firing` keeps the default: a firing is a production's output, as a
derived claim is a rule's.

### 5.2 The writer passes the record

A run finds its record once (`find-rule`, `find-production`) and
passes it as `:producer-node` to every claim it writes, at the two
places `rules/run.lisp` constructs one (`%derive` and the round
writer, both through `%constructor`); firings are written there too
(`docs/rules.md`, "Productions"). A rule
defined in the image only has no record: it passes none, so each
write looks for one and finds none.

### 5.3 Versions and retirement

- A new version is `copy`, `setf rule-version`, `save`: the same node,
  so every edge stays.
- A retired rule is disabled and kept, so its claims' edges stay.
- A retired production's record is deleted, as today: its firings'
  edges end at a deleted node and the walk's liveness test hides them,
  as it hides a deleted thing's `subject-of` edges.

## 6. The migration (#636)

A claim the migration writes again gets the edge at write time. The
claims it leaves in place get it from the sweep, so the migration's
last step is `link-claim-endpoints` on the store. #636's design takes
this as one of its steps.

## 7. Cost

The bench's figures (section 1). A rule run holds its record, so it
pays the "given" rate. A writer of a registered producer that does not
pass the record pays the "found" rate. Every other claim pays a scan
for `/` and one table lookup. A derivation record pays nothing (4.4),
so a rule run's added cost is one edge per derived claim, not one per
premise.

## 8. Tests

Each way in, and each twin:

- A vertex claim, unary and binary, and a link claim, each written
  with a registered producer whose record exists: one `producer-of`
  edge to it.
- The record given: no lookup; given and wrong (another record, a
  non-source): `endpoint-mismatch`; given with
  `*link-claims-at-write*` nil: verified, no edge.
- The record created earlier in the same transaction: linked.
- No record, an unregistered prefix, a producer without `/`: no edge,
  the write succeeds.
- A family with `:producer-links nil`: no edge at write or by the sweep.
- `*link-claims-at-write*` nil, then the sweep: the edge, for a vertex
  claim and a link claim; a second sweep links nothing.
- A claim written before its record, then the sweep: linked.
- `claim-endpoint` `:producer`; `node-claims` `:role :producer`;
  `:either` unchanged on a node that is both a subject and a producer.
- Rules: a run's derived claims and firings have the edge; its
  derivation records do not; an image-only rule's claims have none; a
  new version keeps the edges; a retired rule's claims keep them; a
  retired production's firings' edges are hidden.
- The memory backend; snapshot and replay; a peer's copy of a claim.
- `def-producer-namespace` again with the same pair: no-op; with
  another namespace: signals.
- Prolog: `outgoing-edges/4` from a derived claim reaches its rule.

## 9. Documents

`docs/vivace-graph-v3-doc.org` (the claim layer's linking and the
rules chapter), `docs/rules.md`, `docs/architecture.md` and the claim
figure, `docs/codebase-notes.md`, `CHANGELOG.md`,
`docs/porting-to-link-claims.md` (#635).

## 10. Calls I made

- **A family opt-out, and derivation opts out.** A derivation record's
  rule is its derived claim's, so its edge would add one edge per
  premise to a rule run for nothing a reader lacks. Proposed in #646's
  question; Kevin did not object.
- **A retired production's record is still deleted.** #646's question
  said it would have to be kept; it does not: the liveness test hides
  the edge, and keeping it would change what `find-production`
  answers for a retired one (#466). Its firings stay findable by
  producer.
- **Same store only, in the sweep too.** Rules are stored per store,
  and `resolve-endpoint` looks in the class's registered store, which
  for RULE is whichever store declared it last.
- **The names** `def-producer-namespace`, `producer-of`,
  `:producer-node`, `:producer-links`, the `:producer` role.
- **No new Prolog functor**: the edge functors reach it. For a link
  claim that rests on the edge functors taking an edge as an end,
  which #644 tracks.

## 11. Acceptance

The tests of section 8 on SBCL, the main, spacetime and rules suites
green, the coverage of the change read, `bench-rule-edge` run again on
the built engine with a rule run's figures beside the bench's, and the
documents of section 9.
