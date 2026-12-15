# Porting an application to link claims

**Draft** (GH #635). Written from the first use of link claims
(GH #630) and finished when the first consumers have been moved.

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

- **It opens.** A store written with the family in its old form opens
  with the family redeclared `:links t`. Three indexes change owner
  and are built once at that first open; allow for the time on a
  large store.
- **Its stored relations stay as stored.** A relation the store
  already holds between two things as vertex claims cannot take edges
  there: the first edge is refused.
- **Migrating them** is GH #636, not built yet. This section is
  written from it when it is.

## 9. Check the port

- For each behaviour your application has for a claim (supersede,
  repeat, retract, read, render, cite), write its twin for a link and
  watch it fail with your change removed.
- Run your suite against the engine with the node cache off for the
  tests that compare claims.
- Measure before and after on your own data. The engine's figures
  are in `docs/perf-baselines.md` ("#630", "#634"); the cases where
  the edge form is slower are GH #633.
