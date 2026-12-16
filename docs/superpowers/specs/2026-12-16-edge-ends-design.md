# An edge may end at an edge

GH #632. Decided 2026-12-16: the engine's graph model becomes binary
and recursive. This is the design; the plan is
`docs/superpowers/plans/2026-12-16-edge-ends.md`.

## 0. The problem

A link claim is the edge between two nodes (#630). A claim about a
claim (a derivation, a consumer's "this decision concluded that
claim") is a relationship between two records too, and still names
both by identity key, because an edge could not end at an edge. On
one consumer's store 91% of claims are cited that way (#632).

## 1. Decided

- **The model** (Kevin, 2026-12-16): an edge's two ends are nodes of
  any kind, a vertex or an edge. A native many-ended hyperedge is not
  built; a many-ended fact stays in the long form, a vertex with an
  edge to each member.
- **Measured against today's way**, a record that names a claim by its
  identity key in a slot, before anything is made to use it.

## 2. The model

A store holds a set N of nodes. Some are edges, and
`ends: E -> N x N` gives each edge its `from` and its `to`.

- `rank(v) = 0` for a vertex; `rank(e) = 1 + max(rank(from e),
  rank(to e))` for an edge.
- **The law:** every node has a finite rank. No edge is, through any
  chain of ends, its own end.
- Every edge a store could usefully hold before this had rank 1.
- **The base graph** is the vertices and the rank-1 edges. A general
  walk and the graph algorithms run on the base graph, which is the
  graph they have always seen. An edge of higher rank is reached from
  the node it is about, as one of that node's incident edges.

This is RDF 1.2's triple term (a triple as the object of a triple,
nested freely, never cyclic) with an id for each triple, and the
two-ended case of an ubergraph (Joslyn and Nowak, 2017). The long
form the engine already has, a claim vertex with `subject-of` and
`object-of` edges, is the incidence graph of the same structure.

## 3. Goals, non-goals, anti-goals

Goals:

- An edge whose end is an edge is written, read, reopened, replayed
  and restored like any other.
- Each reader that looks an edge's end up as a vertex says what it
  does with an end that is an edge, and a test holds it to that.
- A link claim may have a claim as an end, named by namespace `:claim`
  and its identity key, resolved without the caller holding the node.
- A bench of a claim about a claim three ways on the same data, run by
  turns.

Non-goals (each its own unit):

- The rules layer writing its derivation and firing records as edges.
  A family's form is the image's, a store that holds derivations as
  vertices cannot take edges for them until the migration (#636), and
  a premise in another store has to stay a key. Section 9.
- Consumers' own citing records.
- Peer replication of an edge that ends at an edge: no peer-replicated
  family takes links (#630, section 10), and that stands.
- Dropping the key strings from a link claim whose ends are claims.
  They are its identity and what the indexes read; the bench says what
  they cost.

Anti-goals:

- A store written before this reads differently. It must not: only an
  edge whose end is an edge changes, and no reader showed one before.
- A general walk or an algorithm lands on an edge and treats it as a
  vertex.

## 4. Approaches

1. **Cited claims stay vertices.** Ruled out by measurement: nine
   claims in ten on the measured store.
2. **A native recursive hypergraph**, edges with any number of ends.
   A new record and new incidence indexes; not needed for a two-ended
   citation.
3. **An edge's ends are nodes of any kind** (chosen). The edge record
   and the adjacency indexes already hold two 16-byte ids and are not
   changed.

## 5. The core

What exists: `make-edge` takes ids and checks nothing about them; the
adjacency and pair indexes are keyed by id; `map-edges :vertex` uses
only its argument's id. What assumes a vertex is liveness and the
readers.

- **Liveness.** `%active-endpoint-status` finds an end in the vertex
  table and, failing that, in the edge table. An end that is an edge
  is live when that edge is live by the engine's own liveness: not
  deleted, and its own ends live. So the rule is recursive, and a
  read, a compaction and a snapshot agree. An add-on's stricter test
  (a claim that no longer holds) is not asked: an edge about a
  retracted claim is still that claim's record.
- **Making one.** `make-edge` and the generated constructors take an
  edge object for `:from` or `:to`, as they take a vertex.
- **Reading a node's edges.** `outgoing-edges` and `incoming-edges`
  have methods for an edge. `map-edges`' `:vertex`, `:from-vertex`
  and `:to-vertex` take any node; the names stay.
  `edge-exists-p` takes any two nodes.
- **`lookup-edge-end ID &key graph`** returns the vertex or the edge an id
  names in GRAPH, or NIL. **`node-rank NODE &key graph`** returns the
  rank; an end that is not found counts as rank 0; a cycle signals
  `edge-rank-cycle`.
- **The walker.** `traverse` does not follow, and does not report, an
  edge whose far end is an edge.
- **The algorithms** skip an end that is not a vertex
  (`adjacent-vertices`, the DOT export) once a vertex lookup answers
  only a vertex (section 12). Degree counts every edge at a vertex.
- **Prolog.** The adjacency functors that bind the far end bind the
  node of either kind, so a claim about a claim can be asked for.
  Functors that require a vertex argument keep requiring one.
- **REST and the GUI** print an end's id; where they look the end up
  as a vertex and find none, they show the id alone, as for an end in
  a detached store.
- **Deleting an edge that is an end** hides the edges that end at it,
  as deleting a vertex does, and `compact-edges` collects them.
- **Backup, replay, migration, the transaction log, a slave.** Each
  carries ids. Tests are added for a snapshot and replay, a reopen,
  and the memory backend.

**The law is not checked at write.** `make-edge` does not check that
a vertex end exists, and does not check an edge end either. An edge
made by passing node objects, or by the claim layer, has ends that
exist, so its rank is finite. A caller who passes ids of its own can
name an edge that does not exist yet and so make a cycle; `node-rank`
signals it, liveness does not recurse and so cannot loop.

## 6. The claim layer

- **A claim is a thing.** Namespace `:claim` names claims, as the
  rules layer's records already use it; the key is the claim's
  identity key. `make-claim` treats an object in `:claim` as a thing,
  so a declared link relation whose object is a claim is an edge.
- **Resolving an end.** `claim-by-identity-key GRAPH KEY` (exported;
  the rules layer's private copy moves here) returns the one claim of
  that identity in GRAPH, vertex or edge, a current one before a
  retracted one. A link's end in `:claim` resolves through it; a node
  the caller gives is checked against the key. None found signals
  `unresolved-link-endpoint`, as for any thing.
- **Reading.** `claim-endpoint` returns the claim an end is.
  `node-claims` of a claim returns the link claims at it. The claims
  about a claim are also read by `claims-touching` with `:claim` and
  its key, as today, or as the claim's incident edges.
- **Deleting.** A node that is an end of a link claim is not deleted
  (`endpoint-has-link-claims`): that holds for an edge as for a
  vertex. Retracting a cited claim deletes nothing and is allowed.
- The key strings stay on the edge.

## 7. The bench

`tests/perf/edge-ends-bench.lisp`. One store of things and link
claims between them; then the same citations, each from one claim to
another, written three ways, each in a fresh store:

1. **key record**: the rules layer's `derivation` record as it writes
   it, read with `premises-of` and `dependents-of`;
2. **link claim**: a link claim from the citing claim to the cited,
   read by the citing claim's outgoing edges and the cited claim's
   incoming edges;
3. **bare edge**: a slotless edge between the same two, read the same
   way: the floor, what the key strings and the claim's slots cost.

Measured for each: bytes per citation, citations written per second,
premises read per second, dependents read per second. Three rounds,
the ways by turns within a round. The sums of what each read returns
are compared across the ways, so a way that reads less is not
mistaken for a faster one.

## 8. Tests

Core (`tests/edge-ends-tests.lisp`, main suite; each also on the
memory backend where it applies): an edge from a vertex to an edge,
from an edge to a vertex and from an edge to an edge is active after
commit, inside its own transaction, after a reopen and after a
snapshot and replay; a typed scan and each adjacency read return it;
`outgoing-edges` and `incoming-edges` of an edge; the pair read;
deleting the end hides it and `compact-edges` collects it; `traverse`
neither follows nor reports it; `%neighbors` and the DOT export skip
it; the Prolog functors bind an edge end; `lookup-edge-end`; `node-rank`
at ranks 0 to 3 and on a cycle; an edge whose end is missing is as
before.

Claims (`tests/spacetime/claim-link-tests.lisp`): a link claim whose
object is a link claim, whose object is a vertex claim, and whose
subject is a claim; resolved with and without the nodes given; a
given node of another identity refused; no such claim refused; a
claim about a claim about a claim; `claim-endpoint`; `claims-touching`
finds it by `:claim` and key; the cited claim retracted, the citation
still read; the cited claim's node not deletable; a second start.

## 9. What this leaves for the rules layer

`premises-of` and `dependents-of` resolve each record's key through
`claim-by-identity-key`, which reads an index of every family. With
derivations as link claims they would read ends. Three things have to
be settled first, with the migration (#636): the `derivation` family
taking `:links` in every store of an image; a store that already
holds derivation records; and a premise in another store, which stays
a key while one in the same store becomes an edge.

## 10. Calls I made

- The law is not checked at write (section 5). Cost if wrong: a
  caller passing its own ids can store a cycle that only `node-rank`
  reports.
- An end that is an edge is live when that edge is, recursively
  (section 12 says why this replaced "found and not deleted"). Cost:
  two more lookups for each edge of rank 2 or more that is read.
- A vertex is looked for before an edge. Cost: one missed probe of
  the vertex table for each end that is an edge.
- `:vertex`, `:from-vertex` and `:to-vertex` keep their names. Cost:
  a keyword that says vertex and takes a node.
- The Prolog adjacency functors bind an edge end. Cost: a query
  written for vertices may now be handed an edge, in a store that
  holds such edges.
- `:claim` is a thing namespace for every family with links. Cost: a
  consumer that declared a link relation with an object in `:claim`
  would see it stored as an edge, and in a store that already holds
  such claims as vertices could write that relation in neither form
  until they are migrated (#636); none does.
- The rules layer is left as it is (sections 3, 9).

## 11. Acceptance

The tests of section 8 pass with the main, claim and rules suites;
the bench's figures for the three ways are on #632; the manual, the
architecture page, the codebase notes and the CHANGELOG say what
changed.

## 12. As built

A check of this document against the code, by a reader who had not
written it, found what follows; each is built as said here.

- **A vertex lookup could answer an edge.** The node cache is keyed
  by id alone, so with it on `lookup-vertex` returned a cached edge
  for an edge's id, and a reader that skipped a NIL took the edge for
  a vertex. `lookup-vertex` now answers only a vertex and
  `lookup-edge` only an edge. The new lookup is `lookup-edge-end`:
  `lookup-node` was taken.
- **Liveness is recursive** (section 5). With "found and not
  deleted", an edge about an edge whose end was gone showed until a
  compaction or a snapshot dropped the edge it was about, and then
  vanished.
- **The edge table is probed only for an id that could be this
  store's**: its tag, or none. An id tagged for another store is
  looked up there, a vertex or an edge; the scan of every open store
  for an untagged id finds vertices only.
- **`:claim` is special-cased**, not registered as a source: a vertex
  claim that names a claim gets no `subject-of` or `object-of` edge.
- **One identity in two families is ambiguous** for a link's end
  unless the node is given. `claim-by-identity-key`, for a record
  that cites by key, still returns the first, a current one first.
- **A cited claim cannot be regenerated by delete and insert**: the
  delete is refused while a link claim ends at it. A key record
  re-resolves to the regenerated claim; an edge does not. Retract, or
  delete the claims about it in the same transaction.
- **Only a link claim's delete pays for the look** at what ends at
  it: no other edge can be an end of a link claim.
- **Prolog**: `outgoing-edges`, `incoming-edges`, the `<type>/2` and
  `/3` functors and `retract/3` take and bind a node of either kind;
  `k-hop/4` skips an edge end; `related/3` and `claimed/4` take a
  claim as a bound end.
- **The GUI is left as it is**: it counts such an edge at a vertex,
  lists it in the neighbourhood with no node for its edge end, and
  leaves it out of its walk. REST creates edges between vertices
  only. A cardinality constraint whose owner is an edge class is
  checked at commit and not by the audit.
- **The bench resolves the far end in every way**, and adds a fourth
  read: the key record resolved with the cited claim's family known,
  since `premises-of` reads an index of every registered family.
