# Porting an application to link claims

**Draft** (GH #635). Written from moving three layers onto link
claims (GH #630): a memory library over the claim layer, a service
over that, and an application platform over the service. Section 8,
on stored data, is the store's migration (GH #636).

A link claim is a claim between two things, stored as the edge from
its subject's node to its object's node. The design is
`docs/superpowers/specs/2026-12-14-claims-as-edges-design.md`; the
manual's section is "Link claims".

## 1. Does your application have the pattern?

Look for a relationship between two things that is stored without an
edge between them:

- a binary claim whose subject and object both name things by
  (namespace, key);
- a vertex slot that holds another node's key or id;
- a vertex slot that holds a list or an alist of other things.

A claim whose object is a value (a name, a number, an instant) is a
property, not a link. It stays a binary vertex claim.

## 2. What must be true first

- **Each thing is a node.** A link's two ends are nodes of a
  registered source (`def-source`, or `register-source` at run time):
  a vertex class with an identity namespace and a key slot.
- **One node per key.** An end resolves by (namespace, key) to
  exactly one node of the link's own store. None, or more than one,
  signals `unresolved-link-endpoint`; a link never falls back to a
  vertex claim.
- **Both ends in the link's store.** An end in another store has to
  be passed as a node, and the manual's advice on edges across stores
  applies ("Writing to several stores").
- **Decide who makes a thing's node, and by whose leave.** The first
  fact that names a thing is the natural moment. What worked: the
  layer that writes claims calls a hook for the subject of every
  claim and for the object of a link, and the layer that owns the
  things binds the hook to "find the node, or make it". Making a
  node is a write about that thing: ask the same permission a write
  to its namespace needs, before the transaction, and refuse the
  whole fact when it is missing.
- **"Find the node, or make it" is safe twice in one transaction.**
  An index lookup inside a transaction sees that transaction's own
  writes, so a thing linked to itself gets one node. Inside a commit
  validator a lookup reads committed state only.
- **Register a kind of thing before facts name it.** A fact whose
  object is in a namespace with no source is a value, and is stored
  as a vertex. Give the namespace its source afterwards and the
  first edge of that relation to it is refused: the store holds the
  relationship the other way (section 8).

## 3. Declare

- The family: `(def-claim-classes FAMILY GRAPH :links t)`. The parent
  becomes a mix-in, with a mix-in `FAMILY-OBJECT` under it, the vertex
  classes `FAMILY-UNARY` and `FAMILY-BINARY`, and the edge class
  `FAMILY-LINK`. A family is in one form for the whole image:
  redeclaring it the other way signals `claim-family-conflict`.
- Each link relation: `def-claim-link`, or `create-claim-link` at run
  time. The class is named by the relation and may be in any package:
  keep run-time links in a package of your own that uses nothing, so
  a relation named `member` or `type` collides with nothing. A
  relation is a link for every store of the image.
- Before opening a store that holds link edges, restore your link
  package from the system directory:
  `(materialize-schema DIR :namespaces '("YOUR.LINKS"))`.
  `open-graph` refuses a store whose schema names a class the image
  lacks.
- Declare the family and each link for every store name that holds
  them: a store whose name was left out has no indexes for the
  family, and a write there fails. A declaration made before its
  store opens is installed at the open; `create-claim-link` also
  works on an open store.
- A relation declared a link is stored as an edge when its object is
  a thing (its namespace has a registered source) and as a binary
  vertex claim when its object is a value, so one relation name may
  serve both.

## 4. Write

- Use `make-claim`. It stores each claim in the form its relation and
  its object call for, and takes the arguments of
  `make-FAMILY-binary`. A direct call of `make-FAMILY-binary` for a
  link relation between two things is refused at commit.
- Make a thing's node before, or in the same transaction as, its
  first link. An end created in the open transaction resolves.
- An absence of a specific object is a link with an absence standing.
  An absence with no object stays a unary vertex claim.
- **A relation that holds several objects at once** needs a writer
  that closes no predecessor. If your writer supersedes (a new
  object ends the old one's validity), give it a way not to, and do
  not let callers build the claim themselves to get around it: a
  caller's own constructor call is the vertex form.
- **A rule that concludes a link** is written by the rules layer,
  which makes no node: a conclusion about a thing with no node is
  the run's `:link-endpoint` refusal.
- The commit refusals are `constraint-violation`s
  (`claim-representation-violation`, `endpoint-has-link-claims`);
  `unresolved-link-endpoint` is signalled when the claim is made.
  Map all three to whatever your application shows for a refused
  write.

## 5. Read: what keeps working, and what drops a link

Through the family's parent, these return link claims with the
others: `claims-touching`, `claims-by-relation`, `node-claims`, `claim-endpoint`, `map-claims`, `claim-keys`,
`claim-namespaces`, `claim-relations`, `index-lookup`,
`map-index-prefixes`, `map-count-index`, and the goals `claim/7`,
`related/3`, `claim-current` and `claim-valid-now`. A claim's slot
readers (`claim-object-key` and the rest) work on a link.

Search your code for each of these. Each silently loses links, and
no existing test of yours will fail:

| What to search for | Why it drops a link | Use instead |
|---|---|---|
| `(typep c 'FAMILY-binary)` and methods specialised on it | a link is an edge, not that class | `FAMILY-object` (a link or a binary vertex claim) |
| `make-FAMILY-binary` called directly | writes the vertex form | `make-claim` |
| `lookup-vertex` on a claim's id, `vertex-history` | a link's id is an edge's | `lookup-edge`, `edge-history`, or the claim readers |
| `map-vertices :vertex-type` a claim class | visits vertices only | `map-claims` |
| a view, index or constraint declared on `FAMILY-binary` | covers vertices only | declare it on `FAMILY-object` or the parent |
| a goal such as `(is-a ?c FAMILY-binary)` | names the vertex class | `claim/7` |
| a class name read as text (`"-BINARY"` in `symbol-name`) | a link's class is named by its relation | `typep` against the mix-ins |
| `eq` or `member` on claims across two reads | holds only while the node cache does | compare ids or identity keys |

A reference to a claim that your application stores or prints should
be its identity key (`claim-identity-key`), which is the same for a
link, and not its node id.

What the three layers held, as a guide to how much to expect: nine
`typep` gates in the library (supersession's predecessor lookup among
them: left alone, a second write of a link neither supersedes the
first nor is seen to be the same fact), three in the service (a
renderer that printed a link with no object, and a trace that read
the family and the arity off the class name), one in the platform.
Four more were of other kinds:

- **Test helpers carry the same gate.** A helper that maps claims to
  their objects with `typep ... 'FAMILY-binary` makes a link's test
  compare the wrong thing. Search the tests too.
- **Text that teaches a query.** Tool descriptions and protocol
  documents that show `(is-a ?c FAMILY-binary)` teach a goal that
  never matches a link. `is-a/2` sees vertices only (GH #640): show
  `claim/7` where the rules layer is loaded, `claimed/4` otherwise.
- **Refusals.** Map `unresolved-link-endpoint` and the commit
  refusals to what your application answers for a refused write, at
  every layer that catches conditions by type. One layer recorded a
  refused decision; the next had a list of "conditions that are an
  answer, not a fault" that needed the new one.
- **Operations that retire a kind of thing.** If a namespace can be
  withdrawn, its keys stop naming things, and the next fact of a
  link relation there is a vertex beside the old edges. Refuse to
  withdraw a namespace that was ever an end of a link.

### A claim about a claim

A record that says one claim rests on another (a derivation, a
decision's "concluded" line, evidence) is a relationship between two
records too. Since GH #632 an edge may end at an edge, so it can be a
link claim whose ends are claims:

- Name each end by namespace `:claim` and the claim's identity key
  (`claim-identity-key`), and declare the relation a link. `make-claim`
  then writes an edge from the citing claim to the cited, whether the
  cited claim is a vertex or a link.
- Pass the nodes (`:subject-node`, `:object-node`) when you hold them:
  the key is checked against each. Without them an end resolves in the
  claim's store, and the same identity in two families is ambiguous.
- Read what a claim rests on, and what rests on it, as its outgoing and
  incoming edges of the relation, or with `claims-touching` under
  `:claim` and its key as before.
- **A cited claim cannot be deleted** while a link claim ends at it. If
  your producer regenerates its claims by delete and insert
  (`delete-claims-by-producer`), retract instead, or delete the claims
  about them in the same transaction. A record that names a claim by
  key has no such hold.
- A claim in another store stays named by key: a link is within one
  store.
- Something that is not a record yet (a decision that exists only as
  the id its lines share) needs a node before an edge can leave it.

The engine's own derivation and firing records are still key records.

### A claim and the rule that made it

A rule's or production's claims name it by producer, `rule/<name>` or
`production/<name>`. Since GH #646 such a claim also has a
`producer-of` edge to the stored record, written by the claim layer:

- Read a claim's rule with `(claim-endpoint claim :producer)`, not by
  parsing the producer and calling `find-rule`; a rule's claims with
  `(node-claims rule :role :producer)` or `claims-by-producer`, which
  is as fast.
- If your application's own writers are records (an operator, a
  service account), declare their prefix with `def-producer-namespace`
  and their claims get the edge the same way. A writer that holds its
  record passes it as `:producer-node`.
- A family whose claims should not link (a provenance record that
  repeats its claim's producer) is declared `:producer-links nil`.
- A store written before #646 gains the edge on the claims it holds
  from one `link-claim-endpoints`.
- A device registered without edge types does not receive the edge or
  the record; name `producer-of` to send them.

## 6. Walk

- A walk along a link (`map-edges`, `outgoing-edges`, the walker)
  sees it only while it holds: not retracted, a presence, valid at the
  moment of the read.
- Bind `*claim-walk-instant*` once around a walk that should read as
  of one instant; unbound, each edge reads the clock.
- History, absences and retracted links are read through the claim
  readers, never walked.

## 7. Delete

A vertex that is an end of any link claim, a retracted one included,
cannot be deleted: the commit is refused with
`endpoint-has-link-claims`. Retire a thing with a claim about it.

## 8. A store that already holds data

- **It opens, and then refuses.** A store written with the family in
  its old form opens with the family redeclared `:links t` (three
  indexes change owner and are built once at that first open; allow
  for the time). Once a relation it holds as vertex claims is declared
  a link, `open-graph` signals `store-migration-pending` until the
  store is moved. A store with nothing to move opens as before.
- **Move it once, at start, before it serves.** Open it with
  `:if-migration-pending :migrate :migration-backup DIR` before your
  application serves and before it enables forward rules: the engine
  copies the closed store to DIR, moves each relation's claims to
  edges with their history and epochs, and returns the graph. Then
  run `(migrate-store graph)` on a thread of your own for the sweeps,
  which may finish while you serve. The copy in DIR is the way back,
  with the engine version you ran before. Manual, "Moving a store
  written before".
- **Make your things first.** An end with no node stops the move
  before it writes anything, with the ends listed: the open signals
  `store-migration-failed`, whose `store-migration-failed-cause` is a
  `migration-unresolved-ends`; `unresolved-link-ends` lists the same. Declare a
  step of your own that makes them as you make a thing at first
  mention, ordered `:before "graph-db.spacetime/link-claims"`. It
  makes nodes; it must not write claims of a relation being moved.
  An end that existed and was deleted is not listed: that claim stays
  a vertex claim, as history.
- **What a move keeps.** Identity keys, every version's slots and
  stamps, retractions, and each version's commit epoch, so reads by
  key, by instant and by epoch answer as before. **What it changes:**
  the node id. A moved claim records its old vertex's id
  (`claim-moved-from`, `moved-claim`); REST and the GUI redirect an
  old id. An id your application stored, or quoted in text, still
  names the old vertex: look it up with `moved-claim`. A change feed
  kept by commit epoch sees each moved claim once, as written.
- **Rules.** A store with a rules schema moves its derivation records
  to edges in the same run. A claim a rule concluded from cannot be
  deleted while a derivation cites it: a producer that regenerates by
  `delete-claims-by-producer` retracts and re-opens instead before
  rules may cite its claims.
- **Peer stores** are refused: a peer-replicated family does not take
  links yet.
- **Measure the pause** on a copy of your store before you move the
  real one (`docs/perf-baselines.md`, "#636").

## 9. Check the port

- For each behaviour your application has for a claim (supersede,
  repeat, retract, read, render, cite), write its twin for a link and
  watch it fail with your change removed. A gate left unchanged
  fails nothing that exists: in all three layers every existing
  suite passed with the family redeclared and no other change.
- Test a second start on a store that holds a link, with the link's
  class gone from the image: that is the case that fails at the open
  when the restore is forgotten.
- Test one relation name used as a link on one kind of subject and
  as a value on another, written in one sitting.
- Run your suite against the engine with the node cache off for the
  tests that compare claims.
- Measure before and after on your own data. The engine's figures
  are in `docs/perf-baselines.md` ("#630", "#634"); the cases where
  the edge form is slower are GH #633. At the top of three layers,
  where a write also records a decision, a link written as an edge
  cost no more than one written as a vertex with its two cached
  edges, and reads and a rule's run did not differ beyond the spread
  between runs.
