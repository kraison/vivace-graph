# A claim between two nodes, stored as the edge between them

Design for vivace-graph#630. Written 2026-12-14 for Kevin's approval.
"Decided" is Kevin's. Everything under "Calls I made" (§12) is
Claude's and stands until he corrects it. Nothing is built until this
document is approved.

## 0. The problem

A claim of the spacetime add-on is a vertex. It names its two ends by
namespace and key, as values. Where an end resolves to a node in the
same store, the claim also gets a slotless `subject-of` or `object-of`
edge to it (#367).

So a relationship that is also a claim is never an edge between the
two things it relates:

- **Where both ends are nodes**, it is one vertex and two edges, and
  a walk from one thing to the other passes through the claim.
- **Where the ends are not nodes**, it is one vertex and nothing
  else. A consumer whose subjects have no source registered has no
  node for any of them. Each thing exists only as a key repeated in
  the claims about it, and every hop is an index lookup by string.
  One such store holds 0.94 million claims this way.

A relationship that has properties of its own (a count, a first and a
last time seen, an order among siblings) has nowhere to keep them,
because a binary claim is subject, relation, object. The consumer
turns the relationship into a thing with several claims about it.

## 1. Decided

Kevin, 2026-12-14:

- **A relationship kept as a record that names both ends by key
  strings, with no edge, is an anti-pattern.** A binary claim whose
  two ends are nodes is stored as an edge between them, with the
  claim's slots on the edge.
- **It is built on a branch, and the two representations are then
  compared by measurement,** so the numbers are on record.
- **If edges measure less efficient, the engine's edges are made more
  efficient.** Nothing is programmed around them.
- **A walk along a link edge sees what holds now** (§5.9): a claim
  that is not retracted, is a presence, and is valid at the moment of
  the read.

Proposed by Kevin the same day, on condition that it be shown to
work, which §4 does:

- **The family's shared slots live on a mix-in class** that its
  vertex classes and its edge classes inherit, so that one index
  covers a claim whichever way it is stored.

## 2. Goals, non-goals, anti-goals

**Goals**

- A family can declare that a relation joins two nodes. A claim of
  that relation is one edge from its subject's node to its object's
  node, of an edge class of its own.
- The edge carries everything a claim carries: producer, standing,
  the two time axes, its version chain, and the relation's own
  properties as further slots.
- Every reader of claims sees an edge claim as it sees a vertex
  claim: the claim queries, the vocabulary, the commit validators,
  `claim/7` and its variants, forward evaluation, derivations and
  firings.
- A claim's identity key does not change with its representation.
- A family that declares no such relation is emitted exactly as it is
  today.
- Numbers for both representations from one bench, on the same data.

**Non-goals**

- **An edge that ends at an edge.** A claim about a claim keeps
  naming it by identity key, as a derivation does today (§10).
- **Dropping the endpoint names from an edge claim.** The edge keeps
  its `subject-namespace`, `subject-key`, `object-namespace` and
  `object-key` slots. Deriving them from `from` and `to` saves more
  and touches every index; it belongs with #596.
- **Converting stored vertex claims into edges.** A relation's
  representation is fixed when its first claim is written (§5.4).
- **A family whose stores replicate to peers.** Nothing here changes
  the wire, and no peer-replicated family is moved to the new form in
  this unit (§10).
- **The layers above the engine.** Which relations a consumer
  declares as links, and when it makes a thing's node, are theirs.

**Anti-goals**

- A claim whose representation depends on the order of writes.
- Two live claims of one identity, one a vertex and one an edge.
- A reader that has to ask twice, once per representation.
- An edge claim that disappears without being retracted.

## 3. Approaches

**A. A second set of classes beside the first.** The family keeps its
vertex classes and gains an edge class with the same slot names. An
index belongs to one class, so each index is declared twice and every
reader looks in both and merges. A survey of the code found every
read of a claim going through four doors: an index owned by the
family's parent or binary class, a scan of the parent's vertex type,
`claim-identity-key`, or a type test against the parent. An edge
class that is not a subclass of the parent fails all four, so each
door is rewritten. Identity is unique per class, so a vertex claim
and an edge claim of one identity can coexist.

**B. The family's parent is a mix-in.** The parent is a class with
metaclass `node-class` that is neither a vertex nor an edge. The
unary and binary vertex classes and the edge class inherit it. An
index, a unique constraint or a count index declared on a mix-in is
one index over every inheriting class of both kinds (§4), and a type
test against the parent admits an edge. Three of the four doors then
open with no change, and identity is unique across representations by
the constraint itself.

**C. Every claim an edge.** A unary claim, and a claim whose object
is a value, have no second node to end at. Ruled out.

**Picked: B.** It is Kevin's proposal, and the live tests in §4 show
the core already does it. It gives one reader, one identity, and the
smallest change to the rules layer.

## 4. Measured before designing

Two throwaway probes, run in fresh images at bc12d06.

**A mix-in shared by a vertex class and an edge class.**

| Asked | Answer |
|---|---|
| `index-lookup` through the mix-in | the vertex and the edge |
| the same through either subclass | that subclass's nodes only |
| an edge with a vertex's identity tuple | refused, `unique-constraint-violation` |
| a vertex with an edge's identity tuple | refused |
| `count-index-lookup` through the mix-in | counts both; follows an update; survives close and open |
| an update of an indexed slot on the edge | re-keyed; `edge-history` holds both versions |
| an index declared after the data exists | built empty, and still empty after close and open (#631) |
| `map-edges` or `map-vertices` typed by the mix-in | visits nothing: it is not a node type |

**A store written with today's claim classes, opened in a second
image with the parent redefined as a mix-in** and an edge class
added.

| Asked | Answer |
|---|---|
| the open | succeeds |
| the old claims by subject, by producer, by relation count | all found: the parent-owned indexes are read as they were |
| an edge claim written between the two old nodes | found by subject beside the old claims |
| the standing vocabulary on the edge | enforced at commit |
| `retract-claim` on the edge | closes it; the current count drops |
| the object index, moved to a new owner | empty of the old claims (#631 again) |
| an edge claim with an old vertex claim's identity | accepted, wrongly: the moved constraint is empty of old claims |
| `claim-identity-key` of the edge | the unary key: the arity test names the binary vertex class |
| `claim-keys` | refused: the vocabulary reads the count index through a class that no longer owns it |

What the probes settle: the parent can become a mix-in with no
rebuild of the eight specs it owns. The three specs that belong to
the object side need an owner both kinds share, and moving them needs
#631 fixed first.

## 5. The design

### 5.1 The family's classes

`def-claim-classes` gains `:links t`. Without it, the expansion is
today's, unchanged. With it, for a parent `P`:

| Class | Kind | Holds | Owns |
|---|---|---|---|
| `P` | mix-in | the shared slots and `:extra-slots` | the subject, producer, subject-with-relation, relation, touched-at and validity indexes; the subject and relation counts; the standing and transaction-period constraints |
| `P-OBJECT` | mix-in under `P` | `object-namespace`, `object-key` | the object index, the object count, the binary identity constraint |
| `P-UNARY` | vertex under `P` | nothing more | the unary identity constraint |
| `P-BINARY` | vertex under `P-OBJECT` | nothing more | nothing |
| `P-LINK` | edge under `P-OBJECT` | nothing more | nothing |

`P-LINK` is the registered parent of the family's link classes and is
not instantiated itself. Every declaration keeps the name it has
today, so a later change of shape still replaces and does not stack.

The family record gains the object mix-in and the link class. **Every
arity test and every object-side read goes by `P-OBJECT`. Only
construction names a concrete class.** `claim-family-binary` is used
for both today, so each of its callers is sorted into one or the
other.

The `save :before` method that re-stamps a claim's version is
specialised on `P`, so it fires for an edge claim too.

### 5.2 Declaring a link relation

```lisp
(def-claim-link fact has-installed
  :slots ((first-seen) (last-seen) (times-seen)))
```

This defines `has-installed` as an edge class under `fact-link`, in
the family's store. The relation's own properties are the class's
slots. A run-time twin takes the same arguments, as
`create-edge-type` twins `def-edge`.

**The class is named by the relation.** The relation
`"has-installed"` is written as a class named `has-installed`, in
any package. So whether a relation is a link is read from the class
hierarchy: it is one when a subclass of the family's link class
bears its name. Nothing else records it, and a second class of the
family that spells a declared relation is refused.

Changed 2026-12-15, from the first use: the class had to be in the
package of the family's parent, which may inherit `COMMON-LISP`, so
a relation named `member` or `type` collided. The declarer now
chooses the package, and materializes it before a store that holds
its edges is opened, as any maker of run-time types does.

That is what lets a link declared at run time survive a restart. The
schema manifest restores the class under `fact-link`, as it restores
any run-time edge type, and the relation is a link again with no
record of its own to restore.

Two families in one package cannot both declare a link relation of
one name; the second declaration is refused.

A link declaration is not withdrawn in this unit. Removing the form
from the source leaves the type in the store's schema, and the open
then fails for a missing class, as it does for any type.

One edge class per relation, not one for the family. The engine's
adjacency index is keyed by node and edge type, so "this node's edges
of this relation" is answered without reading its other edges.

`def-edge` also defines `has-installed/2` and `has-installed/3`. What
they answer, and what every other walk along a link edge sees, is
§5.9.

### 5.3 Writing

One family-level constructor takes what `MAKE-P-BINARY` takes today:
namespaces, keys, relation, producer, standing, extents.

- **The relation is not a declared link:** it makes a `P-UNARY` or a
  `P-BINARY` vertex, as today.
- **The relation is a declared link:** it finds the one node for each
  end and makes the edge between them. A caller may pass the nodes it
  already holds (`:subject-node`, `:object-node`, as today); each is
  verified against the namespace and key. Otherwise each end is
  looked up among the namespace's sources in the claim's store,
  including nodes the open transaction is creating.
- **An end with no node, or with more than one, refuses the write**
  with a typed condition that names the end. It never falls back to a
  vertex.

The rules layer builds its writes through this constructor, in place
of interning `MAKE-<class>`. A derived link whose end has no node is
a refusal in the run's report, under a tag of its own.

`MAKE-P-BINARY` called directly with a link relation is refused at
commit (§5.4), so there is one way in.

An end in another store is allowed where the caller passes its node:
an edge may end at a tagged id of another store, as now.

### 5.4 One representation per relationship

Decided by Kevin, 2026-12-15, from the first use: **a claim of a
link relation is an edge when its object is a thing and a binary
vertex claim when its object is a value.** A thing is an end whose
namespace has a registered source; anything else is a value. So a
consumer whose vocabulary keys a relation by subject and name
together may use one name for a link on one subject and a value on
another, and an absence with no object stays a unary vertex claim.
The first form of this section held a relation, by name alone, to
one representation.

The form is decided by the declaration and the object's namespace,
never by what resolved at write time. A declaration cannot see a
store that is not open yet, so the rule is kept at commit, on every
write path, as the standing vocabulary is:

- **A binary vertex claim of a link relation whose object is a thing
  is refused.**
- **A link edge whose `relation` slot is not its class's relation is
  refused.**
- **The first edge of a link class to a thing of a namespace is
  refused if the store already holds that relation, to things of
  that namespace, as vertex claims.** The relation's count index
  answers "none at all" in one read; otherwise the relation's claims
  are read once. The check runs once per store, link class and
  object namespace. It is per namespace because a namespace can
  become a thing after facts that name it were written as values:
  those facts are the relationship stored the other way, and the
  first edge to that namespace must meet them (the review of
  2026-12-15).

The binary identity constraint sits on `P-OBJECT`, so the engine
itself also refuses a vertex claim and an edge claim of one identity.

### 5.5 Reading

With `P` a mix-in, these need no change: every `index-lookup` on the
parent, the validity walk, the touched-at range, `claims-by-producer`
and `claims-by-relation`, and every `typep` against the parent,
including the one in the rules layer's change detection.

What changes:

| What | Why | Change |
|---|---|---|
| object-side reads and arity tests | they name the binary vertex class | go by `P-OBJECT` |
| the vocabulary's two sources | the object source names the binary vertex class | `P` and `P-OBJECT` |
| whole-family scans (two in rules, two audits, one sweep) | a scan is typed by a node type, and a mix-in is not one | one family scan in the claim layer that walks the unary and binary vertex types and the link edge type |
| "does this store carry this family?" | asks for the parent among the store's vertex types | ask for the unary class |
| the two commit validators | each first tests `(typep node 'vertex)` | test against the parent |
| the as-of readers | `vertex-history` | `node-history` |
| a lookup of a claim by id | `lookup-vertex` | a lookup that takes either kind |
| `claim-endpoint`, `claim-endpoints`, `node-claims`, `related/3`, `claimed/4` | written over `subject-of` and `object-of` | for a link claim the ends are `from` and `to`; `node-claims` unions the node's link edges with the claims linked to it |
| write-time linking and the sweep | would try to link an edge claim to its own ends | skip link claims |

The validity route sorts candidates by key and then by node id. With
one index over both kinds that order is still the index's own.

### 5.6 An end that is deleted

The engine hides an edge whose end is deleted from every adjacency
read, and `compact-edges` then deletes it. Index reads do not hide
it. An edge claim would so vanish from a walk while still counted and
still holding its identity, and its history could be collected.

So **a vertex that is an end of any link claim, current or not,
cannot be deleted.** A commit validator in the claim layer refuses
the delete and names a claim. A thing that has gone is said to have
gone by a claim, and its node stays.

An end in another store is deleted by another store's transaction and
cannot be guarded here. It is documented as the caller's to keep.

### 5.7 What the core needs

- **#631: a build for an owner that is not a node type** scans every
  registered vertex and edge type that inherits it. This covers the
  index build, the unique constraint's build and audit, and the count
  index's rebuild, which is always a typed scan of its owner.
- **A type's slot listing includes what it inherits from a mix-in.**
  A node type records its direct slots only, and the query guard's
  name whitelist, the GUI's schema summary and the schema digest read
  that record. Read from the code, not run: the builder confirms each
  and fixes those that matter.
- **The value-constraint audit** scans vertices only. It scans edges
  too.

No change to the adjacency indexes, the node head, the serializer or
the peer wire.

### 5.8 A family that adopts the form with claims already stored

Supported, and tested by the open path as well as the make path. The
eight specs the parent owns carry over untouched (§4). The three
object-side specs change owner, so they are built once by the fixed
#631 build, which scans the stored binary claims. Until that build
has run, the family refuses writes.

The old object index's space is not reclaimed by this unit.

### 5.9 What a walk sees

Once a claim is an edge, everything that walks edges walks it:
`map-edges`, `outgoing-edges`, `incoming-edges`, `edge-exists-p`,
`traverse`, `reachable/3`, `k-hop/4`, the generated `has-installed/2`
and `/3`, the algorithms add-on and the GUI. None of them knows about
claims. Unfiltered, each would walk a retracted claim, a claim whose
period has ended and a claim of absence as a relationship that holds.

**Decided: a walk sees what holds now.** A link edge is walked when
its claim is current (not retracted), its standing is a presence, and
its validity covers the instant of the read.

The engine's liveness test for an edge, `active-edge-p`, is a generic
function, and every walker above reaches an edge through it. The
claim layer adds a method for the family's link class that also asks
those three things. No walker changes, and all of them agree. The
generated functors are left as `def-edge` makes them, so a link
declared at run time has the right ones after a restart.

The instant is the present unless the caller binds another: a rule
evaluated as of an instant walks as of it.

What must not be filtered, and reads past the test:

- the claim readers that return history or absences (`node-claims`
  without `:current`, the as-of readers, the family scan);
- every index and count build, rebuild and audit. A typed build
  reaches edges through `map-edges`; left filtered, a rebuilt index
  would lack the retracted claims a live-maintained one holds;
- the delete guard of §5.6.

`compact-edges` decides by an edge's ends alone and does not ask
`active-edge-p`, so it never collects a claim for being retracted. A
test holds it to that.

Two producers holding one link are two edges, and a walk yields the
pair twice. Unchanged.

`related/3` over vertex claims keeps answering current claims,
whatever their period. Over a link claim it goes through the walk and
answers what holds now. Changing it for vertex claims is not in this
unit.

**The cost** is that a hop reads the edge's stored slots, where a
plain edge hop reads only its two ends. §6 measures it. It is the
likeliest first engine issue under §1's third term.

## 6. The comparison

One bench, `bench-claim-edges`, beside `bench-claim-linking` in
`tests/perf/spacetime-bench.lisp`. The same relationships among the
same nodes, three ways:

- **keys only:** binary vertex claims with no endpoint nodes, which
  is how the consumer in §0 stores them;
- **linked:** binary vertex claims with `subject-of` and `object-of`;
- **edges:** link claims.

Measured for each:

| Case | What it shows |
|---|---|
| writes per second | the cost of making one relationship |
| bytes allocated per relationship, heap and indexes | the storage cost |
| one hop: a node's other ends that hold now, for one relation | the read the change is for |
| three hops along one relation | a walk |
| a retract and a re-assert | the cost of history |
| `claim/7` by subject and relation, and by object | the rules layer's read |
| a rule's first run and one forward step over the relation | the rules layer end to end |
| a claim's premises, and what rests on it | the cost of a citation by key string, as the "before" for #632 |

Each way answers the same question on the hop cases: the other ends
that hold now. For the first two ways that is a read of current
claims filtered by standing and validity.

The first two ways are measured at bc12d06 **before any engine code
changes**, and again after, to show they did not move. The third is
measured after. Each side is run three times by turns on one machine,
and the reports are committed under `tests/perf/results/`, as
`docs/perf-baselines.md` describes.

Where edges measure slower on any case, an issue is filed against the
engine with the number, and the work is done in the engine (§1).

## 7. The units

1. **The bench and its before.** `bench-claim-edges` with the two
   existing ways, and the reports.
2. **Core.** #631, the slot listings, the audit (§5.7).
3. **The claim layer.** The `:links` form, `def-claim-link` and its
   run-time twin, the constructor, the readers, the validators, the
   delete guard, the functors (§5.1 to §5.6, §5.8).
4. **The rules layer.** The family scan, the constructor, the arity
   tests, the store check, the functor classes.
5. **The after, and the docs.**

One commit per task, on `claim-edges-630`. Units 2 to 4 are engine
core and are written in the session, not handed to a worker.

## 8. Tests

- **Every twin of every path.** Each reader in §5.5 with a vertex
  claim, an edge claim, and both under one key. Each declaration form
  in source and at run time. The make path and the open path. A
  family in the old form beside one in the new form in one image.
- **The existing suites pass unchanged** for a family without
  `:links`. The spacetime and rules suites run before each commit.
- **A second family in the rules suite's fixtures** in the new form,
  so that `claim/7`, forward evaluation, derivations and firings are
  each exercised over link claims. The suite counts calls to two
  lookup functions; those counts must not change for the old form.
- **Identity:** the same key string for a claim as a binary vertex
  and as an edge. A derivation and a firing whose premise is a link
  claim resolve it.
- **With the node cache off** for every test that looks a claim up
  twice: the cache is keyed by id across kinds, and a vertex lookup
  of an edge's id can return the edge.
- **Each fix's test is watched failing** with the fix removed.
- **Coverage of the changed lines** is read before the handoff.
- ECL is not run in this unit. The `#+ecl` arms are kept and the
  handoff says it was skipped.

## 9. Docs that travel

The claim model figure and its text in `docs/architecture.md`; the
manual's claim chapter; `docs/codebase-notes.md` (the efficient
choice for a relationship between two nodes); `docs/rules.md` where
it describes how a rule writes; `examples/example-spacetime.lisp`;
the CHANGELOG.

## 10. Risks, and what is left open

- **Peers.** The peer type table splices an unregistered mix-in out
  of a type's ancestry, and merge policy is the application's for
  vertices only: an edge always merges per field by last writer. A
  claim's slots as edge fields have not been through a merge. No
  peer-replicated family takes `:links` until that has its own unit.
- **A claim about a claim** still names it by identity key, which is
  the pattern this unit removes elsewhere. Two ways out are held in
  #632: keep a cited relationship in the reified vertex form, whose
  cost is this unit's own "linked" numbers; or let an edge end at an
  edge, which the store already holds and the readers do not. In a
  store with rules most relations are some rule's premise, so the
  first would leave most of them vertices. Not decided; this unit's
  bench records the "before" for it.
- **The schema digest** of a store changes when a family adopts the
  form, if the digest comes to include inherited slots. Whether
  anything compares digests across stores is for the builder to find.
- **Every new edge type adds a probe** to an adjacency read that
  names no type, since such a read visits each edge type in turn. A
  family with sixty link relations adds sixty. The bench's untyped
  read will show it; if it matters it is an engine issue.
- **REST and the GUI** list and render claims by kind. An edge claim
  shows as an edge with slots. Finding claims of a link class in the
  GUI's node list is not in this unit.

## 11. What changes for a store today

Nothing, unless its family is redeclared with `:links t`. Then: the
classes of §5.1; a one-time build of three indexes at the first open
(§5.8); `MAKE-P-BINARY` refuses a declared link relation; a vertex
with link claims cannot be deleted.

## 12. Calls I made

- **The form is opted into per family** (`:links t`), not given to
  every family. A family with peers, or one nobody has looked at,
  stays byte for byte as it is.
- **Two mix-ins, not one.** The object slots and the object-side
  specs need an owner the binary vertex class and the link class
  share, and the parent cannot be it without giving a unary claim an
  object.
- **One edge class per relation.**
- **A missing end refuses the write.** The engine does not make a
  node for it: a source may have slots only its owner can fill.
  Making a thing's node at first mention is the consumer's.
- **The walk's test is a method on `active-edge-p`** for the link
  class, in the claim layer, and the generated functors are left
  alone.
- **`related/3` is unchanged for vertex claims.**
- **A vertex with link claims cannot be deleted,** including claims
  that are no longer current.
- **A link relation over existing vertex claims is refused** at its
  first edge in that store, not converted.
- **A link class is named by its relation,** in the family's package,
  and that name is the only record that the relation is a link. The
  goal a query writes is then the relation's own name:
  `(has-installed ?host ?package)`.
- **No withdrawal of a link declaration** in this unit.
- **The endpoint names stay on the edge** in this unit.
- **`subject-of` and `object-of` are left as they are** for vertex
  claims. Whether a consumer links its value claims to their subject
  is its own switch (`*link-claims-at-write*`).
- **Adoption with stored claims is in the unit** (§5.8), because the
  probe showed it is three index builds away.
- The names `P-OBJECT`, `P-LINK`, `def-claim-link` and
  `bench-claim-edges`.

## 13. Left to the builder

- How the family record carries the two new classes on every
  implementation (ECL's `defstruct` gives no `(setf accessor)`
  function).
- The name and shape of the family-level constructor and of the
  family scan, and whether the scan takes `:collect-p` as
  `map-vertices` does. A node that leaves the scan must be
  materialised first, as today's scans do.
- The typed conditions' names, and the rules layer's refusal tag.
- How the delete guard finds a vertex's link edges without
  instantiating them.
- The exact sizes of the bench.

## 14. Acceptance

- A family declared with `:links t` and one link relation: a claim of
  that relation is one edge between its ends' nodes; a claim of any
  other relation is a vertex as today.
- Every reader named in §5.5 returns the edge claim, and each test of
  §8 passes.
- A rule whose head is a link relation writes an edge; a rule whose
  body reads one matches it; its derivation resolves; a production
  fires on it.
- A store written at bc12d06 opens after its family adopts the form
  and reads its old claims by subject and by object. A link relation
  declared over a relation the store already holds is refused at its
  first edge. An edge written below the constructor with an old
  claim's identity tuple is refused by the identity constraint.
- The spacetime, rules, query and main suites pass.
- The three ways are on record from one bench, before and after, and
  each case where edges are slower has an engine issue.
