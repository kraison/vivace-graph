# Code idioms and efficient access patterns

How the engine is used and tested here, in a few shapes, and what each
choice costs: for people, and for agents with a small context window.
Every qualified name here, such as `graph-db:map-edges`, is checked by
`tests/codebase-notes-tests.lisp`, so a rename fails the suite. The traps
live in `CLAUDE.md` and are linked, not copied.

The transaction contract in five rules: manual Chapter 5, "The transaction contract" (#401). Read it before writing code that opens a transaction.

## Idioms

**A graph needs a system directory.** `graph-db:make-graph` takes a name and
a location. Type ids come from the system-wide registry, so
`graph-db:*system-directory*` must be bound first; otherwise it fails with
`SYSTEM-DIRECTORY-REQUIRED` (GH #186). In tests,
`graph-db/test::with-test-graph` makes a scratch graph and binds
`graph-db:*graph*` to it.

**Writes go in a transaction.** Wrap every make, change or delete in
`graph-db:with-transaction`. `graph-db:def-vertex` and `graph-db:def-edge`
define a type and its `make-<type>` constructor; an edge takes `:from` and
`:to`.

```lisp
(with-transaction ()
  (make-link :from a :to b))
```

**A read inside the transaction sees its writes.** Lookups, typed and
adjacency scans, `graph-db:edge-exists-p`, `graph-db:index-lookup`,
`graph-db:unique-lookup`, `graph-db:index-count`,
`graph-db:map-index-prefixes` and
`graph-db:count-index-lookup`, the spatial queries and
`graph-db:vector-search` return the transaction's own creates, saves and
deletes (#408, #409, #410, #411). Not the untyped scans or views.
`graph-db:*read-own-writes*` turns it off. A lookup by key, a typed scan
and an adjacency read cost what they find; `graph-db:map-index` and
`graph-db:map-index-prefixes` cost the transaction's writes as well, once
a call (#658).

**A pass over a type.** `graph-db:map-vertices` with `:vertex-type`, or
`graph-db:map-edges` with `:edge-type`. A named type includes its subtypes
unless `:include-subclasses-p` is nil.

**One node's edges.** `graph-db:map-edges` with `:vertex` and `:direction`
(`:out` or `:in`), or `graph-db:outgoing-edges` and
`graph-db:incoming-edges`. An edge's ends are ids, `graph-db:from` and
`graph-db:to`; `graph-db:lookup-vertex` turns an id into its vertex.
An end may be an edge (#632): `graph-db:lookup-edge-end` turns an id
into the node of either kind, `graph-db:lookup-vertex` answers NIL for
an edge's id, and each of these reads takes an edge as its node.

```lisp
(map-edges (lambda (e) (lookup-vertex (to e)))
           *graph* :vertex v :direction :out :edge-type 'link :collect-p t)
```

**One pair.** `graph-db:edge-exists-p` takes an edge type and two vertices.

**A lookup by an indexed slot.** `graph-db:index-lookup` takes the graph,
the class, the slot and the value, and returns the matching vertices.
`graph-db:def-index` declares the index. Through a subclass of the
index's owner it walks every match of the owner's index and keeps the
subclass's (#585): give a small subclass an index of its own.

**A lookup by a unique value.** `graph-db:unique-lookup` takes the graph,
the class, the slot or slot list and the value, and returns the holder
or NIL (#415). `graph-db:def-unique` declares a tuple constraint.

**A stored form that changes gets a migration step.** A change to what
the code writes, over stores that already hold the old form, is moved
by a step declared with `graph-db:def-store-migration`; each store
records the steps it has had, `graph-db:open-graph` refuses one with
work for a before-serving step unless told `:if-migration-pending
:migrate`, and `graph-db:migrate-store` runs the rest (#636; manual,
"Moving a store written before"). `graph-db:drop-stored-slots` drops
the stored value of a slot a class no longer declares, which a save
otherwise carries along.

**A new writer of a store's file enters the store's gate.** Code that
writes a file under a store's directory outside a commit (an index
sidecar, a rebuild, a maintenance pass) wraps the write in
`graph-db::with-store-gate`. It enters before the manager's lock
(`graph-db::with-transaction-manager-lock`) and before the lock of the
structure it writes: a checkpoint (`graph-db:checkpoint-graph`) closes
the gate to copy the files, and a thread that waited there with a lock
in hand would stop the store's readers. A writer that holds commits off
(`graph-db::with-commits-held-off`) is past the gate by that. One that
runs long passes it piece by piece, as `graph-db::gc-heap` does. Not
the gate's: the log, the dumps, the checkpoints, a hub's disclosed
lists and the marker (`graph-db::*unheld-names*`), and the two files of
`graph-db::*gate-free-names*`, each written so that a copy taken
meanwhile has the old contents or the new. The test systems run with
`graph-db::*gate-tripwire*` on: a thread that enters the gate with one
of the store's locks in hand signals `graph-db::gate-order-error`, and
a write to a held file while a checkpoint copies signals
`graph-db::gate-passed-error`. `tests/store-gate-tests.lisp` has a
`gate-holds-` test for nearly every writer, by `%sg-held-p`; a new
writer gets one (#10119; manual Chapter 5, "Who waits during a
checkpoint").

## Efficient choices

- **Name the type.** A typed or adjacency scan goes through an index and
  is snapshot-consistent. A fully untyped scan, with no type and no
  vertex, walks the raw edge table: it reads live versions, bypasses MVCC,
  and is refused under an as-of snapshot. See `graph-db:map-edges`'s
  docstring in `edge.lisp`.
- **Scan the small side.** To tally what one edge type connects, use one
  pass over that type, not a traversal per vertex of the side it points
  at.
- **Per-type counts overlap.** A parent type includes its subtypes, so
  summing a parent and its subtypes counts them twice. Pass
  `:include-subclasses-p nil` to every non-leaf type when the counts must
  add up (GH #219).
- **Ask `graph-db:explain-goals` before guessing a goal's cost.** It
  names, per goal, the access path the engine will take for that
  binding pattern (type index, adjacency index, ordered index, a
  `claim/7` route, or a scan) without running anything;
  `graph-db:profile-goals` runs the query and counts each functor's
  ports (GH #124, manual Chapter 6). A change feed over a claim
  namespace is the three-goal text `claim/7`, `claim-touched-at/2`,
  `instant>/2` as written: the compiler takes it to the touched-at
  index, so it costs what changed since the cursor, not the
  namespace's history (GH #392, `docs/rules.md`).
- **Bind the first argument of an asserted predicate when you can.** A
  call to a `<-`-defined functor with a bound first argument tries only
  the clauses whose first head argument can unify with it; unbound, it
  tries them all in order (first-argument indexing, GH #121, manual
  Chapter 6). Asserting a clause compiles that clause only.
- **Table a recursive predicate over a graph that may be cyclic, and
  write it left-recursive.** `(table-functor 'path 2)` evaluates each
  distinct call once per query to a fixpoint, so the closure terminates
  on a cycle; the left-recursive shape runs in constant stack, the
  right-recursive one as deep as the distinct nodes (GH #122, manual
  Chapter 6). `not`, `forall`, `if` with an else arm, `findall`,
  `bagof` and `setof` over the predicate's own component signal
  `prolog-unstratified-error`.
- **Count with `aggregate-all`, close over with `reachable`, step with
  `k-hop`,** not with `findall` plus a `lisp` call or a chain of edge
  goals. `(aggregate-all count GOAL ?n)` with the goal written out
  compiles inline and is admitted in guarded text; `(reachable ?from ?x
  type)` is the engine's tabled closure over one edge type from a bound
  start; `(k-hop ?from k ?x type)` the distinct nodes at distance k.
  Weighted paths are `graph-db/algorithms`' `shortest-path/4` (GH #123,
  manual Chapters 6 and 14).
- **A repeated query shape runs compiled; vary the literals, not the
  shape.** `graph-db::run-query-goals` (`graph-db/query`, `query/dsl.lisp`)
  lifts strings and numbers out of a guarded or DSL query and caches the
  compiled `select` per shape, so a
  consumer's template with a changing key compiles once; a fresh shape
  per call (a different goal order, a symbol where a string was)
  interprets every time. `<-`, `reset-functor`, `table-functor` and an
  edge type's install move the generation and retire the old entries;
  `graph-db:query-cache-stats` (`query/compiled-cache.lisp`) says what is
  cached (GH #376, manual Chapter 6).
- **A relationship between two nodes that is also a claim is a link
  claim: the edge between them.** Declare the family with `:links t`
  and the relation with `def-claim-link` (`spacetime/claim-link.lisp`),
  write it with `make-claim` (an edge when the object is a thing, a
  binary vertex claim when it is a value), and read a node's other
  ends with a typed adjacency read. That is one hop along the engine's own index;
  a binary vertex claim names its ends by key, and each hop is an index
  lookup by string. A walk yields a link only while its claim holds
  (not retracted, a presence, valid at the instant); history is read
  through the claim readers, such as `claims-touching` and
  `node-claims` (GH #630,
  `docs/superpowers/specs/2026-12-14-claims-as-edges-design.md`).
- **A record by namespace and key inside a transaction is
  `source-node`** (`spacetime/link.lisp`, GH #647): the same-store
  lookup write-time linking uses, which sees the transaction's own
  creates. `resolve-endpoint` crosses stores and refuses a transaction.
- **A claim's rule, or whichever record its producer names, is one
  hop:** `claim-endpoint` with `:producer`, along the `producer-of`
  edge the claim layer writes when `def-producer-namespace` declares
  the producer's prefix (`spacetime/link.lisp`). Parsing the producer
  and finding the rule by name is two to four times slower. A rule's
  claims are `claims-by-producer`: the producer index reads exactly
  those, as fast as the edges (GH #646).
- **An index for a class of vertices and a class of edges together
  goes on a mix-in they both inherit:** a class with metaclass
  `graph-db::node-class` that is neither. One index, one unique
  constraint and one count then cover both kinds, and a read through
  either subclass is filtered to it. A scan cannot be typed by the
  mix-in, which is no node type: name the types, or use
  `graph-db::map-nodes-inheriting` (GH #631).
- **Engine code reaches files and mappings through `posix.lisp`** and
  names no such call or constant itself. Windows has its own
  definitions of the same functions in `win32.lisp` and `win32-map.lisp`.
  A mapping is made, grown, flushed and given back by
  `graph-db::%map-reserve`, `graph-db::%map-file`, `graph-db::%map-grow`,
  `graph-db::%map-claim`, `graph-db::%map-flush` and
  `graph-db::%map-release` (GH #10003).
- **Pass `:collect-p t` only when you use the list,** since it builds one
  cons per edge.
- **Key a hash table by an id, with `:test 'equalp`.** An id is a 16-byte
  vector, so `eq` or `eql` on ids or nodes is true only while the node
  cache returns the same object.

## Traps, where they live

All in `CLAUDE.md`, «Tests»:

- **A bare `fiveam:run!` of a suite fails.** Run one suite with
  `tests/run-suite.sh`, which binds the fixture the way `run-tests` does.
- **The node cache hides identity bugs.**
- **One compiled-file cache per checkout.**
- **A suite needs a 16 GiB heap.**
