# graph-db/rules: claims as Prolog facts

`graph-db/rules` (GH #304) is where a rule becomes a registered,
versioned producer: claims derived from other claims, validated like
any other write, readable back with their provenance. The design is
`docs/superpowers/specs/2026-09-04-rules-as-producers-design.md`.

**Slice 1 (GH #330)** is the Prolog view of claims: the global
functors a `select`, or a guarded free-text query, reads claims as
facts through (seven at first; GH #388 added the extent functors and
the instant comparisons, GH #389 the vocabulary routes). **Slice 2
(GH #331)** is the rule itself -- the stored `rule` record and the
`derivation` provenance family
(`def-rules-schema`), `def-rule` as the in-image escape hatch,
`compile-rule`, and `run-rule` / `run-rules` -- from "The store's rule
schema" down. Slice 1 only reads; `run-rule` is the one thing here
that writes, and it writes claims like any other producer.

## Loading it

```lisp
(ql:quickload :graph-db/rules)
```

`:depends-on (:graph-db/spacetime :graph-db/query)`; no web package.
Loading it registers the functors in `*prolog-global-functors*`, and
the guard enumerates that registry per call, so the very next
`run-guarded-prolog` admits them. No whitelist edit adds them;
withholding one from free text is `*prolog-excluded-predicates*`' job
(`query/guard.lisp`), not the whitelist's -- and that lever is
deliberately left unpulled here, for the reason under the
cost-unbounded rule below.

## Why the functors are homed in `graph-db`

The subsystem's package is `graph-db.rules` (spec §3), but
`rules/facts.lisp` is `(in-package #:graph-db)` and the `name/arity`
symbols -- `claim/7`, `claim-after/9`, `claim-current/1`,
`claim-valid-at/2`,
`claim-valid-from/2`, `claim-valid-to/2`, `claim-recorded-at/2`,
`claim-retracted-at/2`, `claim-touched-at/2`, `claim-touched-after/4`,
`claim-producer/2`, `claim-standing/2`, `claim-relation/2`,
`claim-rule-version/2`, and `instant</2`, `instant>/2`, `instant<=/2`,
`instant>=/2`, `instant=/2` -- are `graph-db` exports.

`def-global-prolog-functor` splices the name as read and exports it
from `*package*`; the engine's `make-functor-symbol` resolves a goal
head first in the head symbol's own package and then in `graph-db`. A
functor homed anywhere else is unreachable from a raw `select` written
in any other package, so every consumer would have to import a dozen
`name/arity` symbols to write one goal. Homing them in `graph-db` is
what "global Prolog functor" already means here -- every entry in the
registry is `graph-db`-homed except the per-schema edge functors.

Declared deviation from spec §3's package wording. The subsystem, its
pathname and its `graph-db.rules` package are unchanged.

## The functors

```lisp
(claim ?c family ?sns ?skey ?rel ?ons ?okey)
(claim-after ?c family ?sns ?skey ?rel ?ons ?okey skey-after okey-after)
(claim-current-valid ?c family ?sns ?skey ?rel ?ons ?okey
                     skey-after okey-after instant)
(claim-absent ?c family ?sns ?skey ?rel ?ons ?okey)
(claim-current ?c)          (claim-valid-at ?c instant)
(claim-valid-now ?c)
(claim-valid-from ?c ?from) (claim-valid-to ?c ?to)
(claim-recorded-at ?c ?at)  (claim-retracted-at ?c ?at)
(claim-touched-at ?c ?at)   (claim-touched-after ?c ?at after family)
(claim-producer ?c ?p)      (claim-standing ?c ?s)
(claim-relation ?c ?r)      (claim-rule-version ?c ?v)
(instant< ?a ?b) (instant> ?a ?b) (instant<= ?a ?b) (instant>= ?a ?b)
(instant= ?a ?b)
(number< ?a ?b) (number> ?a ?b) (number<= ?a ?b) (number>= ?a ?b)
(number= ?a ?b)                   ; core predicates, usable anywhere
(instant-offset ?x duration ?y)   (now ?t)      ; rule bodies only
(point-distance ?a ?b ?d)         (point-within ?a ?b ?r)   ; core
```

| functor | answers |
|---|---|
| `claim/7` | a claim of `family`, and its endpoints |
| `claim-after/9` | `claim/7`'s rows with strict lower bounds on both keys, the namespace route started at the bound; "Solution order" (GH #451) |
| `claim-current-valid/10` | `claim-after/9`'s rows that are current and possibly valid at `instant`, in its order: the validity-index route when its conditions hold, else `claim-after/9`'s route with both filters; the compiler writes it for the fused three-goal text (#499) |
| `claim-absent/7` | `claim/7`'s rows restricted to current claims of standing `:searched-empty` or `:determined-empty`: the determined absences (D2) |
| `claim-current/1` | true while the transaction period is open |
| `claim-valid-at/2` | true when the validity extent covers `instant` |
| `claim-valid-now/1` | true when the evaluation instant is inside the validity extent: the reader's "held now", open to free text; it does not take the validity route (#509) |
| `claim-valid-from/2` | the validity start, as an instant string (GH #388) |
| `claim-valid-to/2` | the validity end, as an instant string, or NIL when open |
| `claim-recorded-at/2` | when the claim was recorded, as an instant string |
| `claim-retracted-at/2` | when it was retracted, as an instant string, or NIL while open (GH #391) |
| `claim-touched-at/2` | the later of the two: the one cursor a change feed needs |
| `claim-touched-after/4` | `claim/7`'s claims touched after `after`, from the touched-at index in ascending touched order, every family when `family` is unbound; the compiler writes it for the feed's text (#392) |
| `claim-producer/2` | the producer -- also a generator, below |
| `claim-standing/2` | the standing, as a lowercase string |
| `claim-relation/2` | the relation |
| `claim-rule-version/2` | the rule version, or NIL |
| `instant</2` and friends | order two instants by value (GH #388) |
| `number</2` and friends | order two numbers by value, each a number or a string that spells one (GH #609) |
| `instant-offset/3` | `?y` is `?x` plus an ISO-8601 duration of weeks, days, hours, minutes and seconds (`P1W`, `P2DT3H`, `PT90S`); months and years are refused (#456) |
| `now/1` | the evaluation instant, one per `run-rules` call and per forward step; a rule body's functor only, refused in free text (#456) |
| `point-distance/3`, `point-within/3` | the Euclidean distance between two points, and whether it is at most a radius; the core's, pure tests over bound values; "Points" below (#506) |

**Points (#506).** A rule can classify by position. A point is a list
of reals, or a string of decimal numbers separated by commas -- `"73,33"`,
`"0.73,0.33"` -- since a claim's keys are strings and a premise binds
nothing else. A number is the digits 0 to 9 with an optional sign and
decimal point; a digit of another script is refused. `(point-distance ?a ?b ?d)` unifies `?d` with the Euclidean
distance, exact when it is rational (`"3,4"` from `"0,0"` is `5`) and a
double-float otherwise; compare it with `<`, since `5` does not unify
with `5.0d0`. `(point-within ?a ?b ?r)` succeeds when the distance is at
most `?r`, a real or a decimal string. It compares squares, so with
integers or decimal strings the test is exact and a point on the
boundary is inside on every implementation.

```lisp
("member"
 (claim ?c membership "item" ?i "in" "region" ?g)
 (claim ?r reading "item" ?i "reads" "point" ?x)
 (claim ?p region "region" ?g "centre" "point" ?q)
 (claim-current ?p)
 (point-within ?x ?q 30))
```

Both read no store, so they are class `:test`: a forward body and a
standing query may say them, and a centre retracted and written again
is a delta on a premise -- the memberships that no longer hold are
withdrawn and those that now hold are derived
(`a-rule-reading-point-within-follows-its-centre`). An unbound argument
fails. A malformed point or radius, a negative radius, two points of
different dimension, or a point of more than 16 coordinates signals
`query-precondition-error`, as a malformed instant does: a silent
failure would read as "not within". A string is parsed without the
reader. These are Cartesian; the geodesic `geo-distance/5` and
`geo-near/5` take latitude and longitude.

`family` is the **parent** class name a `def-claim-classes` registered,
never an arity subclass. The registry is `eq`-keyed on the symbol as
read at the `def-claim-classes` call site, so a raw `select` in another
package writes it qualified (`my-schema::host-claim`); through the
guard the schema's own canonical symbol is what reaches the goal.

- **Namespaces cross as strings**: `"host"`, not `:host`. The guard
  refuses every colon before `READ` runs, so a keyword-spelled
  namespace in free text is a refusal, not a match
  (`docs/guarded-query.md`). An unbound namespace argument binds to
  the keyword's downcased name; an argument a Lisp caller already
  bound to a keyword unifies against that keyword, so results are
  symmetric with inputs either way. `claim-standing/2` answers in the
  same lowercase wire shape (`"inferred"`).
- **A unary claim binds `?ons` and `?okey` to NIL.**
- **Retracted claims are generated**, matching `claims-touching`'s
  default. `claim-current/1` is the goal that means "still believed".
  It does **not** mean "currently valid": a claim whose validity a
  successor closed is not retracted and still passes. Nor does
  `claim-valid-at/2` mean "held now": it reads validity only, so a
  retracted claim still answers it. "Held now" is **both** --
  `claim-current/1` and `claim-valid-at/2` with the present instant
  (GH #388, #391) -- and, since #509, the one goal
  `claim-valid-now/1`.
- `claim-rule-version/2` answers NIL as a **solution**, not a failure,
  so a claim no rule wrote is still returned.
- `claim-valid-at/2` takes an RFC 3339 / ISO-8601 string or a
  `local-time` timestamp, and shares `claims-touching :at`'s own
  predicate and probe so the two cannot diverge (spec §11). A claim
  with no validity extent never matches. A malformed instant -- a
  string that does not parse, or a number -- **signals**
  `query-precondition-error`, which `run-guarded-prolog` answers as
  `prolog-ill-typed-error` (GH #388; before it, the goal failed
  silently and a bad timestamp looked like no match).
- `claim-valid-now/1` (#509) is the reader's "held now" in one goal:
  true when the evaluation instant -- `now/1`'s instant, one per
  `run-rules` call and per forward step, or the store clock when
  nothing bound it -- is inside `?c`'s validity, by `claim-valid-at/2`'s
  own test. A claim with no extent, and an unbound `?c`, fail it.
  Unlike `now/1` it is open to free text, since it exposes no instant
  as a fact. It does not take the validity route: a reader that needs
  the index writes `claim-valid-at/2` with the instant instead, beside
  `claim-current/1`.
- `claim-valid-from/2` and `claim-valid-to/2` (GH #388) bind the
  validity extent's two ends as **strings in one spelling**: RFC 3339,
  UTC, nanosecond precision, 30 characters --
  `"2026-01-01T00:00:00.000000000Z"` -- so any two answers order
  lexically in time order and cross a wire unchanged. A fuzzy bound
  answers its outer edge (the earliest start, the latest end), the
  envelope `claim-valid-at/2`'s "possibly contains" already uses; an
  unbounded edge -- an open end -- answers NIL as a **solution**, so
  `(claim-valid-to ?c nil)` selects the open-ended claims. A claim
  with no extent fails both.
- `claim-recorded-at/2` binds the start of the claim's transaction
  extent in the same spelling -- when it was recorded, not when it
  became true -- or NIL for a claim predating the transaction-time
  axis (GH #148). With `instant>/2` it is a change feed: every claim
  recorded after the last instant a reader saw -- but not every
  change. `retract-claim` closes the transaction period in place and
  records nothing new, so a retraction is invisible to a cursor on
  `claim-recorded-at/2` alone (GH #391).
- `claim-retracted-at/2` (GH #391) binds the transaction extent's
  **end** in the same spelling: the instant `retract-claim` closed the
  period, the latest edge of a fuzzy end, or NIL as a **solution**
  while it is open -- so `(claim-retracted-at ?c nil)` selects the
  open claims, and with `instant>/2` it is the retraction feed.
- `claim-touched-at/2` (GH #391) binds the later of the two: the
  retracted-at when the period is closed, the recorded-at otherwise
  (an end never precedes its start). One cursor sees every write that
  moves a claim's transaction record -- record, supersession,
  cross-producer outdating, retraction -- so a reader keeps one
  per-namespace cursor instead of a cursor plus a periodic full
  re-read. With `instant>/2` right after it, the compiler takes the
  pair to the touched-at index (#392): the feed costs the claims
  touched after the cursor, not the namespace's history -- "The
  touched-at route" below.
- `instant</2`, `instant>/2`, `instant<=/2`, `instant>=/2`,
  `instant=/2` compare two instants **by value**, each a string in any
  RFC 3339 spelling or a timestamp, so a client's `"2026-02-01"`
  compares correctly against the functors' 30-character answer -- the
  plain `</2` on two strings is lexical (GH #387) and right only when
  both sides share one spelling. An unbound or NIL side fails; a
  malformed one signals as `claim-valid-at/2` does.
- `number</2`, `number>/2`, `number<=/2`, `number>=/2`, `number=/2`
  compare two numbers **by value**, each a number or a string that
  spells one: an optional `-`, ASCII digits, and optionally a `.` and
  more digits. A store that keeps a number as a string (a claim's
  object key is one) gets `"1000"` below `"400"` from the plain `</2`.
  The comparison is exact: no float, no reader, and `"2.50"` equals
  `"2.5"`. A side that is unbound or spells no number **fails**, and
  unlike a malformed instant signals nothing, so one stray value
  leaves its row out. They are core predicates (GH #609): a plain
  `select` has them without this add-on.
- `claim-producer/2` with `?c` **unbound** -- not bound to NIL, which
  is a bound non-node and simply fails -- and `?p` a producer name
  generates from the producer index of **every** claim family in the
  image, so pair it with a `claim/7` goal to restrict a family. **Goal
  order is load-bearing**: the `claim-producer` goal must come
  *before* the `claim/7` goal it feeds, or `?c` is already bound by
  the time it runs and it filters instead of generating. Both examples
  below are the filter direction.
- `claim-producer/2` with **neither** argument bound has no index to
  generate from and no walk to fall back to. Under a resource bound it
  signals `prolog-cost-unbounded-error`, exactly as an unrouted
  `claim/7` does; with no bound in effect it fails, answering nothing.
  A bound `?p` that is a string naming no producer is the empty
  answer; a `?p` bound to NIL is not a producer name and takes the
  neither-bound path.
- A non-node `?c` fails every filter; none of them signals.

## Two examples

Guarded, from free text:

```lisp
(graph-db.query:run-guarded-prolog
 "(claim ?c host-claim \"host\" \"h1\" \"runs\" \"app\" ?o)
  (claim-current ?c) (claim-producer ?c ?p)"
 graph)
=> (values ("c" "o" "p")
           (("N1a2b3c..." "web" "scan-a") ("N4d5e6f..." "db" "scan-a"))
           nil)
```

Raw, in the image, from any package:

```lisp
(graph-db:select (:max-inferences 1000) (?o ?p)
  (claim ?c my-schema::host-claim "host" "h1" "runs" "app" ?o)
  (claim-producer ?c ?p))
=> (("web" "scan-a") ("db" "scan-a"))
```

`select`'s first group is OPTIONS and is required; `select-flat`,
`select-count`, `select-first` and `select-one` take `(vars . goals)`.

## Routes, and what refuses

`claim/7` picks a route from what is bound, in this order:

| bound | route |
|---|---|
| `?c` to a claim node | that claim |
| subject namespace, key and relation | the subject-relation index |
| subject namespace and key | the subject index |
| object namespace and key | the object index |
| a namespace naming no keyword this image recorded | empty, at once |
| subject namespace, key unbound (relation bound or not) | the vocabulary route: keys from the vocabulary index, each key's claims from the subject (-relation) index (GH #389) |
| object namespace, key unbound | the vocabulary route on the object side |
| none of the above | the family walk -- see below |

`explain-goals` (GH #124) names the route a `claim/7` goal will take, in
these words, from what is bound at that point in the goal list, without
running it; a namespace bound by an earlier goal rather than written
reports the route as decided by value at run time.

**The vocabulary routes (GH #389).** "Every claim about a subject in
namespace N" is the natural question of a claim store, and until
GH #389 it fell to the walk. Now `claim/7` reads the keys filed under
the namespace from the vocabulary index (`claim-keys`, GH #350) --
cost proportional to the number of *keys*, never of claims -- and
generates each key's claims from the same index the bound-key routes
read, in ascending key order. It is bounded where the walk is not:
the work between two `%tick`s is one key's claims, so a budget
preempts between keys; no up-front pricing refuses a large namespace,
because the first page of it is exactly what paging (`:offset`, GH
#387) is for. Both namespaces bound and neither key takes the subject
side. Keys with no claim of a bound relation cost one empty lookup
each.

**The empty fast path is not a refusal.** A bound namespace argument
that resolves to no keyword -- a name no claim was recorded under, a
non-wire spelling like `"HOST"`, a number -- answers zero solutions and
interns nothing; query text cannot grow the `KEYWORD` package.

**Any shape the table does not route reaches the walk** -- the walk is
the `cond`'s last clause, not a nothing-bound special case. A bound
key with an unbound namespace, and a non-node `?c` with nothing else
bound, land there. A namespace that resolves to nothing is the empty
row instead; one that resolves, with its key unbound, is the
vocabulary route (GH #389).

**A bound key with an unbound namespace has no route.** The namespace
is the leading slot of both endpoint indexes and an index is only
usable from a prefix, so `(claim ?c f ?ns "h1" ?r ?ons ?ok)` falls
through to the walk and, under a budget, refuses. Bind the namespace;
it is almost always a literal. Not a defect -- the shape of the index.

**The cost-unbounded rule (GH #285).** An unrouted goal has no index
to generate from, and `%tick` cannot preempt inside one functor call,
so a family walk would run past any budget already in effect:

- under a resource bound -- an inference budget or a deadline -- the
  goal signals `prolog-cost-unbounded-error`;
- with no bound in effect, it walks the family, which a caller who
  could already call `map-vertices` may do.

`run-guarded-prolog` binds both budgets from
`*query-default-max-inferences*` and `*query-default-timeout*`
(`query/dsl.lisp`), so while those hold a value -- they are `defvar`s,
and an operator who NILs both reopens the walk on the guarded surface
too -- an unrouted goal there is **always** a refusal, exactly as spec
§4 says. Otherwise the walk is reachable only from an in-image
`select` with neither `:max-inferences` nor `:timeout`.

A caller who knows the walk is affordable says so with
`:allow-cost-unbounded t`, and gets it under a budget
(kraison/vivace-graph#334): `select` binds `*allow-cost-unbounded*` for
the query's dynamic extent, and the refusal here reads the same value
`%refuse-cost-unbounded`'s static one does. Binding a namespace and its
key together, so the goal routes, remains the cheaper answer.

The option reaches `claim-producer/2`'s neither-bound refusal too, but
there it buys silence rather than a walk: that goal has no index to
generate from and nothing to fall back to, so opting out of the refusal
leaves the empty answer an unbudgeted query already gets.

**The touched-at route (#392).** A change feed is the three-goal
text `(claim ?c f "ns" ?k ?r ?ons ?o) (claim-touched-at ?c ?t)
(instant> ?t "<cursor>")`. Left as written it would be the vocabulary
route filtered by instant -- the namespace's whole history for a
cursor past most of it. So each claim family carries an ordered index
on its transaction extent, keyed by the instant `claim-touched-at/2`
answers (`claim-touched-at`, declared by `def-claim-classes`,
maintained by the index's own update path at creation, retraction and
re-open), and the compiler fuses the pair into `claim-touched-after/4`
when the claim variable is fresh: right after a `claim/7` goal on it
that no earlier goal names (`(claim-touched-after ?c ?t cursor f)
(claim ...) (instant> ...)`, the generator first and the `claim/7`
goal filtering by its bound-claim route), or on its own with nothing
before it binding `?c` (every family). That second shape is the one
place the rewrite changes an answer: a filter on an unbound claim
failed, so the pair written first answered nothing before #392 and
generates now. The comparison stays in the body, so a claim the index
skips is one it would have rejected. Not fused, and so a filter paid
for by the comparison: `?c` bound by an earlier goal, a `claim/7` goal
with a key bound (a key probe is already cheaper than the family's
tail), a goal between the three, the pair inside `and`, `or`, `not`,
`if`, `once` or `forall`, `instant>=`, a cursor variable the `claim/7` goal
itself binds. The generator reads every store in scope and merges
them into one sequence ascending by touched instant, this run's own
derivation last, under `*claim-exclude-producers*` as `claim/7`'s
routes are. The cursor protocol: a reader advances its cursor to the
last `?t` of a page it consumed in full; the comparison is strict, so
that row is not repeated. The engine's own stamps never collide
within one image (`%st-now` is monotonic per image), so in one store
two rows share an instant only when a caller stamped them so with
`retract-claim :at`; two stores in scope written by two images can
share one without it. A page boundary inside such a tie drops the
rows after it: a reader that may meet one pages wider than its ties,
or re-reads from the previous cursor and drops the ids it has. The functor
may be written by hand, `(claim-touched-after ?c ?t after family)`,
with `family` `nil` for every family; with `?c` bound it filters. A
rule body may not name it, and may not write a `claim-touched-at` goal
whose claim no `claim/7` or `claim-absent/7` premise binds --
`compile-rule` refuses both, in those words -- since the rewrite would
make it a generator the reads and strata analyses never counted.
`explain-goals` reports a hand-written goal as "touched-at index of F
from the cursor", "touched-at index of every family from the cursor"
or "that claim".

**The validity route (#499).** A page of claims holding at `T` is the
three-goal text `(claim ?c f "ns" ?k ?r ?ons ?o) (claim-current ?c)
(claim-valid-at ?c "<T>")`. Left as written it is the vocabulary route
with two filters: every key's claims, closed history included, are
read and then rejected one at a time. So every claim family carries a
second ordered index (`claim-validity`, declared by
`def-claim-classes`) keyed by whether the claim is current and where
its validity ends, and the compiler fuses the goal and its two filters
into `claim-current-valid/10`. The fused goal takes the validity route
when all of these hold at run time, and otherwise answers by
`claim-after/9`'s route plus both filters:

- the route `claim/7` would take is the subject vocabulary route with
  the relation bound: the namespace is bound and names a keyword, the
  subject key is unbound;
- `?at` is bound to an instant, read as `claim-valid-at/2` reads it;
- no read-write transaction covers a store in scope, and no store in
  scope is read under a snapshot or an as-of epoch that a commit has
  passed, nor under any snapshot of a replication slave;
- every store in scope that carries the family has the index;
- the closed set -- every current claim of the namespace and relation
  whose validity end is at or after `T`, over the stores in scope -- is
  within 10,000 entries (`*validity-closed-cap*`).

The route reads the claims still open, in key order, and merges in the
few that closed at or after `T`. A claim closed before `T`, and a key
all of whose claims were, is never resolved. A retracted claim is
skipped too, since `claim-current` is in the shape. A claim open but
starting after `T` is read and then rejected; that is one candidate per
claim written after `T`. Both filters stay in the body, so the route
can only skip a claim they would reject. `explain-goals` does not apply
the rewriters, so the three-goal text still explains as the vocabulary
route; a hand-written `claim-current-valid/10` reports "validity index
from the key bound, or claim-after's route; decided at run time".
`profile-goals` runs under a snapshot, so `profile-text` measures the
route, unless a commit lands between its snapshot and the route. A rule
body may not name `claim-current-valid`: `compile-rule` refuses it, and
the rewrite fuses the three goals there as it does #451's comparison.

In one accepted race a claim can close while a page is being read: the
route reads the index's newest state, with or without a snapshot, so its
open entry is gone and its new entry was not in the closed set the page
collected, and the page leaves it out. The route never returns a wrong
row, and a later read at a later `T` is right; "Paging" in
`docs/guarded-query.md` says why that is accepted (design §5).

`claim/7` is deliberately **not** `declare-functor-cost-unbounded`'d.
That classifies a whole functor, and `%excluded-predicate-p` would
then withhold `claim` from free text entirely -- breaking the guarded
surface this slice exists to provide. Unboundedness here is a per-goal
property, not a per-functor one.

## Solution order (GH #387)

Solutions come in goal-execution order: the first goal's solutions in
the order its route produces them, and for each, the second goal's,
depth-first. `claim/7`'s routes produce, in this order:

- the stores in scope, own store first (`*claim-scope*`);
- within a store, for the vocabulary routes, keys in **ascending index
  order** (the engine's collation, `string<` for string keys);
- within one key -- or for the bound-key routes -- that key's claims
  in the index's own order, which is stable while the store is
  unchanged but not otherwise specified;
- this run's own derivation last (the fixpoint's delta, GH #333).

The order is stable across calls while no write lands, which is what
makes `run-guarded-prolog`'s `:offset` a usable page (GH #387); a
write between two pages can shift a row across the boundary. A caller
who wants a boundary a write cannot move pages by **key** instead: on
a vocabulary route, `(> ?k "last-key-seen")` after the `claim/7` goal
-- `>/2` orders two strings lexically since GH #387 -- restarts after
that key. When the `>` goal is the very next goal after the `claim/7`
goal, the compiler fuses the two into `claim-after/9`, whose namespace
route skips the earlier keys before reading their claims, so a page
costs one comparison per earlier key plus its own keys' claims, at any
depth (GH #451). The comparison stays in the body, so a claim the route
skips is always one the comparison would have rejected. Not fused, and
so paid for by the comparison alone: `>=`, `<`, a numeric bound, any
goal or cut between the two, a comparison inside `and`, `or`, `not`,
`if`, `once` or `forall`.
A `select` is rewritten when its file compiles, so a file compiled
before `graph-db/rules` loaded is not fused until recompiled; a guarded
query is compiled per request and always is.

The change-feed pair, `(claim-touched-at ?c ?t) (instant> ?t cursor)`,
is the other fusion (#392, "The touched-at route"): it changes the
order. The fused feed answers in **ascending touched instant** across
the stores in scope -- ties in scope order, then family order -- with
this run's own derivation last, in place of the key order the
vocabulary route would have given; that is the order a feed wants, and
the one its cursor protocol depends on. `*clause-body-rewriters*`
promises the same solutions, and the order only where the rewriter's
own documentation says so.

`claim-after/9` may be written by hand:
`(claim-after ?c family sns ?skey rel ons ?okey skey-after okey-after)`
answers the `claim/7` rows whose subject key is `>` `skey-after` and
whose object key is `>` `okey-after`, by `>/2`'s predicate; a `nil` or
unbound bound admits every row, and an object bound excludes a unary
claim. A rule body may not name it -- `compile-rule` refuses, since its
reads and strata analyses recognise `claim/7` by name -- and writes
`claim/7` and the comparison instead, which the rule's run fuses.
Neither offset nor key bound is a snapshot cursor;
`docs/guarded-query.md` "Paging" has the trade-off.

The validity route answers in `claim-after/9`'s order: the stores in
scope, own store first, keys ascending, and within a key the own
store's claims in id order then each foreign store's
(`claim-current-valid/10`, #499). It reads a subset of the same rows in
the same order, so paging is unchanged except the accepted race: the
fused text pages as the three goals do.

## Unknown names

- **An unregistered family** signals `unknown-claim-family`, which
  `run-guarded-prolog` reports as `prolog-ill-typed-error` -- client
  input, not `prolog-server-fault`. The arity subclasses are schema
  type names the guard admits but no family is keyed on, so
  `host-claim-unary` is the shape a caller gets this from.
- **An unknown namespace** is the empty fast path above, not an error.
- **A rule that does not compile** signals
  `graph-db.rules:rule-compile-error`, a
  `graph-db:constraint-violation` -- deterministic, so retrying the
  same write against the same schema is refused again.
  `rule-compile-error-rule` is the rule's name,
  `rule-compile-error-reason` the sentence saying what is wrong.

## What the functors do not see

They read the store as the open transaction will commit it: since
GH #408 `index-lookup`, the typed scans and the adjacency walks return
the transaction's own creates, saves and deletes on top of its
snapshot, as `claims-touching` already did with its own overlay
(GH #324), and so do `index-count` and `map-index-prefixes` (GH #409)
and the count index (GH #411). Only the untyped scans still read
committed membership. Slice 2's `run-rule` derives claims inside the transaction
it also reads in; its producer exclusion keeps a rule from re-finding
its own derivations (GH #331, #333).

This is why a rule that reads its own relation cannot be run by
reading it: **a body cannot see the sweep**, nor the claims the same
run constructs, so a plain read would answer from the *previous*
run's derivation. Slice 2 refused such a rule at compile; the
fixpoint runs it instead, feeding the recursive goal from an
in-memory delta and excluding the stratum's own producers from the
index routes (GH #333, "Recursive rules").

**A scope widens what they read, not when.** With
`graph-db::*claim-scope*` bound to a list of open stores -- own store
first, NIL for `*graph*` alone -- `claim/7`'s three indexed routes and
its family walk read all of them and answer the union, as
`claim-producer/2`'s generator does, still the committed state of each.
The other two routes have no store to widen over: a `?c` already bound
to a claim node answers that node, and a namespace naming no keyword is
the empty fast path. A store in scope whose schema never declared the
family contributes nothing; the own store still refuses, as slice 1
documented. The trap is the engine's, not ours: inside a read-write
transaction on one store every read of another signals
`cross-graph-transaction-error` (GH #53), so bind the scope outside a
transaction. Full section in slice 3 (GH #332); `run-rule`'s `:scope`
is under "Running a rule".

**A snapshot hides an insert, not a delete.** Secondary-index
*membership* is not snapshot-versioned: `%ix-release` removes the entry
outright, post-durability, and `index-lookup`'s only snapshot-aware
step is resolving an id it has already found. So under a read snapshot
a claim inserted after it is correctly invisible -- and a claim deleted
after it is invisible too, though the snapshot's epoch predates the
delete. Not new with a scope: equally true of a single-store run
(recon note O1). Settled by test (kraison/vivace-graph#345): the
index-backed read also checks the resolved version against the key, so
a claim re-indexed after the snapshot is never answered under its new
value with its old version. Versioned membership is #113's scope.

**A cross-store evaluation runs under no transaction at all.**
`run-rule` opens its write transaction only after the body has been
evaluated, so `*transaction*` is `nil` throughout it. A Lisp caller
who reaches for `claims-touching` there gets no transaction overlay
either -- the same committed state the functors read (recon note B9).

## Tests and CI

FiveAM system `graph-db/rules-test` (`tests/rules/`), on-disk stores,
its own `sbcl` process -- CI lane `rules suite` in
`.github/workflows/test.yml`. Note the tripwire `docs/ci.md` records:
an image that loads `graph-db/rules` **and** `graph-db/gui-test` fails
`prolog-functor-inventory-is-pinned`, because that check is an equality
against a hand-reviewed list and the gui lane loads no rules. Classify
the rules functors there (the `claim*` and `instant*` families) if you
build such an image; never weaken the check.

## The store's rule schema (GH #331)

`graph-db.rules:def-rules-schema (graph-name)` declares the store's
`rule` record (`name version family head body extent-policy valid-from
valid-to enabled`) and the `derivation` claim family, both per store
like any `def-source` or `def-claim-classes` call.
`name` is the identity key -- one live
`rule` per name -- so a new version is `copy`, `setf rule-version`,
`save`, not a second write. `(find-rule graph name)` answers the
stored record or NIL, a deleted one being NIL, as `find-production`
does (#516). A second `def-rules-schema` call (a
multi-store image) rebinds `make-rule`'s default store, so every
constructor call after that must pass `:graph` explicitly.

`name` and `version` are canonical strings (`[a-z0-9-]+`) and
`extent-policy` is one of `:premises` / `:none` / `:stated`; both are
commit-time constraints, so a raw slot write is refused too.
The `valid-from` and `valid-to` slots each name a body variable as text
(such as `"?start"`) or are NIL, their default. Under `:stated`,
`valid-from` is required and `valid-to` is optional; the two must name
different body variables. Either slot under another policy is refused
at commit (derived-claim validity design §6). The record's readers are
`rule-valid-from` and `rule-valid-to`; a `rule-spec` carries the same
text in `rule-spec-valid-from` and `rule-spec-valid-to`, and a compiled
rule holds the two variables themselves in
`compiled-rule-valid-from-var` and `compiled-rule-valid-to-var`.

A store that never evaluated it holds no rules, and says so rather than
erring: `run-rules` on such a store reports nothing, and `run-rule` by
name says there is no such rule rather than reaching an index this
schema does not carry.

### A derived claim's edge to its rule (#646)

`def-rules-schema` also declares the producer prefixes `"rule"` and
`"production"` (`def-producer-namespace`, the manual's "A claim's
producer record"), so a claim whose producer is `rule/<name>` or
`production/<name>` gets a `producer-of` edge to that stored record
when the store holds it. A run finds its record once and passes it to
every claim it writes as `:producer-node`; a `def-rule` has no record,
so its claims get none. The `derivation` family is declared
`:producer-links nil`: a `derived-from` record's rule is its derived
claim's, so it gets no edge. `firing` claims keep theirs.

So a derived claim's rule is `(claim-endpoint claim :producer)`, and a
rule's claims `(node-claims rule :role :producer)`; the producer string
and `rule-version` stay what they were, and `claims-by-producer` is
unchanged. A new version (`copy`, `setf rule-version`, `save`) is the
same node, so every edge stays. A run does not link the claims it only
keeps; a store written before #646, or a rule stored after it first ran
from the image, gains the edge on its kept claims from one
`link-claim-endpoints`.

Once a store has evaluated it, **`graph-db/rules` must be loaded before
every later `open-graph` of that store**: `rule` and the `derivation`
classes are this system's, and a persisted node type with no CLOS class
in the image is `schema-classes-not-loaded` at open (`schema.lisp`,
GH #144).

## Compiling a rule

`graph-db.rules:compile-rule (graph rule &key others)` turns a `rule`
record -- or a `rule-spec`, which is what `def-rule` registers -- into
a `compiled-rule`, or signals `rule-compile-error` (spec §6). Head and
body go through the guard as one text, so a variable shared between
them reads as one symbol.

**The head is exactly one `claim/7` pattern.** Written out,
`(claim ?c family sns skey rel ons okey)`:

- A second goal in the head, or any other functor, is refused.
- `?c` is an unbound variable that must not appear in the body: it
  names the claim the rule derives.
- `family` is the rule's own `family` slot, spelled as the schema's
  parent class name.
- `rel` is a literal canonical relation (`[a-z0-9-]+`). A variable
  there is refused -- a rule must say what it derives.
- The namespaces are canonical strings, interned as keywords at
  compile time, or body variables; the keys are strings or body
  variables. A head variable the body does not bind is refused.
- The object pair is both `nil` (a unary claim) or both given.

**The body is guarded exactly as free text is** -- the same character
screen, the same functor whitelist, the same refusals
`run-guarded-prolog` gives (`query/guard.lisp`). Two consequences:

- **No colon anywhere in the rule text.** The screen refuses `:`
  before the reader runs, so a body can name no keyword and no
  package-qualified symbol. Namespaces and standings are written as
  the lowercase wire strings the functors answer in (`"host"`,
  `"inferred"`).
- **A bare `?` is refused, in the head as well as the body.** Read
  into the guard's scratch package every `?` in one text is the *same*
  named variable, not the engine's anonymous one, so all of them would
  have to unify. `compile-rule` refuses it rather than let a rule mean
  something other than it reads (recon note A10,
  `docs/superpowers/notes/2026-09-05-rules-s2-engine-api-facts.md`).
  The head is scanned separately from the body, so the "bound by the
  body" check still sees only body variables.

An effecting functor such as `retract` is **not** a compile refusal:
there is no static effect registry, so the guard admits the goal and
running it is what refuses (same note, A16).

**Generators move to the front (ruling P5).** A body goal
`(claim-producer ?v "p")` -- variable first, literal producer second --
generates from the producer index, so `compile-rule` runs it before
the rest of the body and a later `claim/7` on `?v` takes its node
route instead of walking the family. Every other goal keeps its order;
`(claim-producer ?p ?who)` is a filter and is left where it was.

**Recursion compiles; the cycle is a stratum (GH #333).** The
dependency graph is over relation names: a rule's head relation points
at every relation its body reads -- under a `not` as well -- and so
does every other enabled rule in scope, the store's enabled rules plus
every enabled `def-rule`. A path from the head relation back to itself
is no longer refused: the compiler takes the strongly connected
components and a rule's component is its **stratum** (see "Recursive
rules"). Two things are still refused, naming the rule: a `not` whose
goal reads a relation of the rule's own stratum, and a body `claim/7`
that leaves its relation unbound -- it would read *every* relation,
its own included, so that refusal says to bind the relation -- unless
it is a family-wide read, below. The graph is the rule's own store's,
plus the image's `def-rule`s -- a `:scope` does not widen it (see
"Cross-store scope"). A recompile of every rule in scope -- a forward
store's after a `rule` or `production` write, `run-rules`' at its
start -- guards each rule's text once for its own compile and once for
its edges, not once per other rule (#474).

**A family-wide read (#469).** `(claim ?p fam "ns" ?k ?r ?ons ?ok)`,
the relation free under a *literal* family and a *literal* subject
namespace, reads every relation of `fam` under `ns` -- the vocabulary
route (GH #389), bounded by the namespace's keys -- and compiles.
`compiled-rule-family-reads` lists such families. For stratification
it is a read of every relation a rule in scope derives in that family
and every relation a production declares it writes there (a write
declared without its family counts for every family), so the rule runs
after all of them. A rule whose head is in that family is refused as
reading its own relation; a family-wide read of `firing` or
`derivation` is refused. A production with such a read names each
write's family, `:writes '(("rt-claim" "flag"))`: a write into the
read family is "reads what it writes", a bare relation is refused
asking for its family. With the family or the namespace unbound the
goal is still refused as reading every relation. In forward mode a
delta entry touches the rule when its claim is of that family, whatever
its relation, and the forward path's `rule-delta/2` variant answers
only that family's claims; the targeted path is unchanged.

**A name belongs to one source.** A stored `rule` and a `def-rule` of
the same name is a collision, refused whichever arrives second.

**Text that is not stored yet (#516).** `(make-rule-spec :name ...
:version ... :family ... :head ... :body ...)`, with the extent
keywords of a `rule`, builds a `rule-spec` for `compile-rule` and
nothing else: no record is written and nothing is registered in the
image. Such a spec may carry a stored rule's name; compiled, it
stands for the text that would replace that rule, so it is no
collision. A caller that validates a set of rules before writing any
of them compiles each with the whole set in `:others`:

```lisp
(let* ((specs (list a b))
       (others (append specs (rules-in-scope graph))))
  (dolist (spec specs)
    (compile-rule graph spec :others others)))
```

`rules-in-scope` answers the specs a compile checks against: the
store's enabled rules, the enabled `def-rule`s and every production.
`compile-rule` drops from `:others` any spec of the compiled rule's
own name, so a stored rule and its replacement may both be in the
list.

**Text or Lisp forms (#531).** A rule's head and body, and a
production's body, are stored and screened as text, since that is how
they arrive from a model or another program. Every place that takes
that text also takes Lisp forms and stores `rule-text` of them:
`make-rule-spec`, `def-rule`, `def-production`, and the `rule` and
`production` records' constructors and setters. A goal is a list whose
first element is a symbol, and a body is one goal or a list of goals:

```lisp
(make-rule-spec
 :name "at-risk" :version "1" :family "field-claim"
 :head '(claim ?d field-claim "pump" ?p "at-risk" nil nil)
 :body '((claim ?a field-claim "pump" ?p "located-in" "field" ?f)
         (claim ?b field-claim "field" ?f "flooded" nil nil)
         (claim-current ?a) (claim-current ?b)))
```

`(rule-text x)` returns a string as it is. A form it prints:
- symbols by their bare lower-case names, never with a package, since
  the guard reads the text in a package of its own;
- strings and numbers readably;
- a dotted tail as ` . `.

It signals `rule-text-error`, a `type-error`, for anything but a string
or a list, `nil` among them, and for anything the guard could not read;
`rule-text-error-form` gives the form it could not write as text.
That includes a keyword: the guard refuses colons, so write a namespace
as a string. A record still holds text, so a stored rule is the same
whichever way it was written, and the text is screened as before.

**A `rule` write that does not compile is refused at commit** (ruling
P3). `%validate-rule-writes` sits on `graph-db:*commit-validators*`
and compiles every written `rule` against the store as the commit will
leave it -- the stratification checks included -- so the store never
holds a rule that could not run when it was written. `enabled nil` is not an
exemption: a disabled rule is compiled, only not run. The validator is
inert until some store has evaluated `def-rules-schema`, which is what
makes the `rule` class.

### `def-rule`, the in-image escape hatch

`(def-rule "web-hosts" :version "1" :family rt-claim :head ... :body
...)` registers a rule in the image rather than in a store (spec §5).
`family` is the parent class symbol, unevaluated; every other argument
is evaluated. `undef-rule` forgets one and `find-def-rule` returns its
`rule-spec`. A `def-rule` is compiled per store, when it runs, because
the strata need that store's other rules -- but it constrains the
dependency graph of every store in the image, so a `def-rule` can be
the reason a stored rule's write is refused.

## Running a rule

`graph-db.rules:run-rule (graph rule &key scope history) =>
rule-report` derives `rule` afresh and reconciles the result with its
previous derivation (spec §7). `rule` is a `rule` record, a
`rule-spec`, or a name -- looked up in the store first, then among the
`def-rule`s. Without a `scope`, or with one naming only `graph`, it is
**one transaction**; with another store in it the body is evaluated
first and only the reconcile is transactional (see `:scope` below).
`run-rule` on a disabled rule, or a `def-rule` whose family this store
lacks, is a `:refused` report tagged `:rule` -- on every path, whether
or not the rule is part of a recursive stratum (GH #333).

**A head whose relation is a link is written as an edge** (GH #630).
In a family declared with `:links t`, a run writes each derived claim
through `graph-db.spacetime:make-claim`, which stores a relation as it
was declared: a link relation as the edge from the subject's node to
the object's, any other as a vertex claim. The body reads link claims
as it reads any other, on every `claim/7` route, and a derivation or a
firing names a link premise by the same identity key. A store carries
such a family when it holds one of its types; its parent is a mix-in
and is not among the store's vertex types.

**A plain pass reads the present; `:history` reads all time.** For a
sequenced rule (below, "Validity of a derived claim";
`compiled-rule-sequenced-p`) a plain `run-rule` evaluates the body as
of the evaluation instant and reconciles only the base tuples whose
"holds now" changed, or whose current claim carries another rule
version. Its `kept` counts the tuples it left alone -- one current
claim each at that instant -- plus the claims its tuple reconciles
kept. A run that has ended stays current, with its closed end.
`:history t` evaluates the body over all time and reconciles every
tuple: a new rule on a store with a past, a new version, and the
repair of last resort. Without it a change confined to the past, or
to when a present run will end, is not seen (design §4.1). Every other
rule behaves as before.

**Reconcile, not sweep-then-insert (ruling P10).** `run-rule` evaluates
the body first, then compares the identities it derived against the
claims `rule/<name>` already holds:

- an identity derived again is **kept** -- the same node, so its id and
  its version chain survive -- with its `rule-version` **and its
  validity extent** brought to what this run derives, in one
  `copy`/`save` when either moved. A kept claim's extent follows its
  premises: a premise's open end that has since closed, an extent
  change under `:premises` in a non-temporal family, or a rule moved
  from `:extent-policy :none` to `:premises`, all reach the kept claim
  rather than waiting for something to sweep it. For a rule that does
  not merge, the extent *start* cannot move -- the dedupe key carries
  it for a temporal family -- and a refreshed extent that overlaps a
  sibling run is refused at commit like any other. A **merging rule**
  unions a base tuple's solutions into runs before the reconcile
  ("Validity of a derived claim"), so a run's start is its identity: a
  run extended forwards keeps its claim, while one extended backwards,
  or two runs that merge, retract one claim and construct or extend
  another. The overlap refusal therefore remains only where merging
  does not apply, a recursive stratum included;
- an identity no longer derived is **swept**: retracted with `retract-claim`, never deleted (below);
- an identity not held before is **derived** (constructed).

The order matters and is not a preference. `mark-deleted` releases a
unique key only *post*-durability, while `validate-unique-constraints`
runs *pre*-durability, so a sweep and a re-insert of an unchanged claim
in one transaction always collide under `def-unique` (recon note C1,
`tests/spacetime/claim-query-tests.lisp`). Deriving first and keeping
what is unchanged has no such collision, and it is sound because a body
reads the committed store either way (recon note A6).

**A sweep retracts; it never deletes** (D4 of the forward-rules
design, `docs/superpowers/specs/2026-11-04-forward-rules-design.md`
§4.2). A derivation the rule no longer derives is `retract-claim`ed
together with its `derived-from` records, so the claim stays on
record, `dependents-of` still answers through it, and
`claims-by-producer` still returns it; `claim-current-p` tells it from
a believed one. `rule-report-swept` counts these retractions. A
**retracted** derived claim whose identity is derived again -- whether
a sweep retracted it or a caller did by hand -- is **re-opened** in
place: same node, transaction period re-opened as of now, counted as
kept. The derivation is supported, so it is believed. A retracted
claim the rule still does not derive is left as it is and counted
nowhere. Note for a family with a `def-unique` over a subset of the
identity: a retracted claim still occupies its key, so a later
derivation that differs only outside that subset collides at commit
exactly as a same-run sweep-and-insert does.

**Duplicates collapse.** Two solutions with the same head endpoints and
relation are one claim; for a temporal family the extent *start* joins
that key, exactly as `claim-identity-key` does -- so two solutions that
differ only in extent **kind** (an instant at T against an interval
starting at T) collapse too, which is what the family's own identity
rule would have forced anyway (recon note C5, ruling P11). A **merging
rule**'s solutions do not collapse to one claim: each base tuple's
solutions merge into its runs, their extents unioned rather than
narrowed to one.

**The rails, always (ruling P4).** The body runs through
`run-query-goals`: `:effects nil`, one snapshot -- inherited from the
open transaction on the single-store path and from the composed read
snapshots on the cross-store one -- and a resource bound.
`*rules-max-inferences*` and `*rules-timeout*` are the operator's;
`nil` on either falls back to the DSL's
`*query-default-max-inferences*` / `*query-default-timeout*`.
If the *effective* pair is `nil` -- both rule variables and both DSL
defaults -- `run-rule` signals a plain error rather than walking a
family unbounded. `*rules-max-solutions*` (100000) caps the collected
solutions; past it the run is refused rather than silently truncated.

**`:scope` -- the stores the body may read (spec §10, GH #332).** A
list of open stores. `graph` is put first whatever the caller wrote,
and a store named twice is read once: named twice it would answer every
route twice and so double every solution. The rule **writes `graph`
alone** -- neither a derived claim nor a `derivation` record ever lands
in another store. `nil`, or a scope of `graph` alone, is slice 2
exactly.

The two paths differ in *where* the body runs, and the engine forces
the difference: inside a read-write transaction on A, every read of B
signals `cross-graph-transaction-error`, snapshot or no snapshot
(GH #53).

- **`nil`, or `graph` alone.** The body is evaluated inside the write
  transaction, as slice 2 had it, and that transaction serialises the
  run against concurrent writers.
- **Another store in scope.** The body is evaluated *before* the write
  transaction, under one composed read snapshot per store in scope
  (own store first); the reconcile then runs in `graph`'s transaction
  as before. Each store is internally consistent, but the run is
  **not** serialised against a premise committed after the snapshots
  were taken -- the next run sees such a premise, this one does not.

**Call it outside a transaction.** A foreign store in `:scope` while
the caller holds a transaction of its own is an operator error,
signalled before anything is evaluated, because the engine refuses that
read whatever snapshot is in force and the run would otherwise die
part-way through with `cross-graph-transaction-error` (GH #53, ruling
S3-F1).

Under a shared system clock (`open-system-clock`, GH #168) those
snapshots take their epochs from one counter, so the epochs are
*comparable*, and equal when nothing commits between the two
acquisitions. Without a shared clock each store is consistent on its
own and the epochs are not comparable at all. The engine deliberately
provides no single instant across stores
(`call-with-read-snapshot`'s own docstring, GH #53), so neither does
this.

**The retry.** `call-with-transaction` re-invokes its thunk on a
`validation-conflict`. With a foreign store in scope only the reconcile
is inside that thunk, so a cross-store **evaluation is not repeated** on
a conflict -- the retry reconciles the same solution set. The
single-store path re-evaluates, as slice 2 did. Either way the report's
counts are per attempt and never cumulative.

A store in a scope must be **keyword-named**: `method` (below) is
`(string-downcase (symbol-name (graph-name g)))` and nothing in
`make-graph` coerces the name (recon note B5). A scope holding
something that is not an open store signals, before the rule is even
resolved.

**The report** (`rule-report`):

| field | meaning |
|---|---|
| `rule-name`, `version` | the rule as run |
| `outcome` | `:derived`, `:refused`, or `:retired` from `retire-rule` (#477) |
| `derived`, `kept`, `swept` | the reconcile's three counts; behind `:retired`, `swept` is the claims retracted |
| `disjoint-premises` | solutions dropped: premises never held at once |
| `refusals` | a list of `(tag . text)` |
| `inferences` | the count at the last solution |
| `elapsed` | seconds |
| `rounds` | the fixpoint rounds run, 1 outside a recursive stratum |
| `stratum` | its stratum's rules, its own name alone for a rule with none |
| `condition` | the condition caught behind a `:refused` outcome, else NIL (#468) |
| `records` | the `derived-from` records `retire-rule` retracted, 0 on every other path (#477) |
| `made` | the nodes of things the rule made and committed (#649) |

Every count is a total over the run: `disjoint-premises` included,
across each variant and round of a recursive stratum.

A refusal's `tag` is a **claim family name** for a refusal the commit or
a constructor raised (`extent-disjointness-violation`,
`unique-constraint-violation`, `missing-claim-identity-component`),
else one of:

- `:rule` -- the rule's own fault: it no longer compiles, its family is
  not in this store, an effecting goal was refused at run
  (`prolog-permission-error`, recon note A16), or a head term is not a
  namespace or key this image knows;
- `:budget` -- the rails: the inference budget, the timeout, or a goal
  refused as `cost-unbounded` -- told apart by `condition`, a
  `prolog-cost-unbounded-error` for the last;
- `:stopped` -- a stop requested from outside the run, through the
  query control bound around it (`request-query-stop`, GH #519);
  `condition` is the `prolog-resource-error`, and `query-stopped-p`
  is true of it;
- `:solutions` -- the `*rules-max-solutions*` cap;
- `:link-endpoint` -- the head's relation is a link (GH #630), and an
  end of a derived claim has no node, or more than one, in the store:
  a link claim is the edge between two nodes and is never written as a
  vertex instead. `condition` is the `unresolved-link-endpoint`;
- `:thing-maker` -- the head spells a thing with `thing-key` (GH #649)
  and its node could not be made: no maker for the namespace, a maker
  that failed or returned something else, two live nodes of the key, or
  a constraint a made node broke. See [Things a rule
  makes](#things-a-rule-makes-gh-649).

The vocabulary is closed: a unique or value constraint of a class that
is no claim's is tagged `:thing-maker`, since only a maker writes such a
node in a run, and any other `constraint-violation` none of the three
family cases name is tagged `:rule`, not with its own class name.

**Nothing refuses by signalling.** Every refusal is reported and
**the previous derivation stands untouched.** For a single rule, or a
recursive stratum's single-store run, `derived`, `kept` and `swept`
all read 0 on a `:refused` report: a refusal raised inside the write
transaction unwinds it; one raised during a cross-store evaluation
unwinds the composed snapshots instead, no transaction being open yet;
the report is the same either way, and neither path wrote anything.
A recursive stratum's cross-store run is the one exception: each
round commits in its own transaction, so a refusal partway through
leaves earlier rounds' claims standing -- `derived` counts what they
wrote and `rounds` names how many, while `kept` and `swept` still read
0, since the fixpoint's reconcile (the only place either is set) is
itself inside the transaction that just unwound. Only an operator
error signals: no resource bound, no rule of that name in the store or
the image, a `:scope` that is not a list of open, keyword-named
stores, or a foreign store in `:scope` inside the caller's
transaction.

## Things a rule makes (GH #649)

A rule may conclude something about a thing that has no node yet. Its
head spells the thing's key with `thing-key`, and the run makes the
node in the same transaction as the claim:

```
head: (claim ?c fact "incident" (thing-key "disk-full" ?m) "open" nil nil)
body: (claim ?p fact "machine" ?m "disk" "state" "full")
      (claim-current ?p)
```

For machine `m-17` this concludes `open` about the incident
`disk-full/m-17`, and makes that incident if there is none.

- **`thing-key` stands only in the head**, as the subject's key or the
  object's. Each part is a string or a variable the body binds; a
  variable's value is a string, an integer or a namespace, which is
  spelled by its wire name. A rule's body, a query and a standing query
  refuse it.
- **The key** is the parts joined with `/`. In every part but the last,
  `%` is written `%25` and `/` is written `%2F`, so two lists of one
  length never spell one key, and a stored key splits back into its
  parts. That is how a lost premise re-derives its own conclusion alone.
- **Only `thing-key` makes anything.** An end written any other way
  behaves as before: a claim is stored unlinked when its thing has no
  node, and a link is refused with `:link-endpoint`.

**The application says how.** It registers one function per namespace:

```lisp
(graph-db.rules:register-thing-maker
 :incident
 (lambda (graph namespace key)
   (declare (ignore namespace))
   (make-incident :graph graph :incident-id key)))
```

The namespace needs a registered source (`def-source`), and the function
returns a node of it whose identity key is the key. It is called only
when the store has no live node of that key, once per thing in a
transaction, with `*graph*` bound to the store. `thing-maker` reads the
registration and `unregister-thing-maker` drops it. The registry is the
image's, like `def-rule`'s: register before the first run or
`enable-forward-rules`.

A maker keeps to four rules:

- it makes the node and nothing else. Forward rules do not hear a claim
  it writes, since a step's own commits are not queued;
- it opens no transaction of its own. `with-transaction` never joins
  the run's, so the node would stay when the run is given up; the run
  is refused instead;
- it may run again: a transaction is retried, and an attempt that
  failed leaves nothing;
- it takes no lock that a writer holds while committing, for a forward
  step runs on the committing thread.

**Two writers of one thing.** A source's key is unique, so the second
commit fails. The run opens its transaction again, finds the other's
node and concludes about that; after three transactions it is refused
with `:thing-maker`.

**What a run does not do:**

- It never deletes a thing. When the conclusion ends, or the rule is
  retired, the node stays with whatever else is said about it, and a
  later conclusion uses it.
- It makes no node for a conclusion it keeps. A claim stored before the
  rule used `thing-key`, or whose thing was deleted since, stays
  unlinked: make the node and run `link-claim-endpoints`.
- It does not see a thing its caller made and has not committed: a run
  opens its own transaction, whatever is open around it, and what it
  makes stands even if the caller's is given up.
- A rule with `thing-key` may not read its own conclusions, alone or
  through other rules: it could make things from things without end. It
  is refused at compile when a `claim/7`, `claim-absent/7` or
  `claim-producer` goal, however deeply nested, leads back to it;
  `derived-from` tells of every rule's conclusions, so it counts too.
  It may read a recursive rule that does not lead back.

**What that check cannot see:** a body that finds the made nodes
themselves (`is-a`, a slot's value), or its own claims other than by
those goals. Such a rule makes one more generation at each run. Read
what the things are made from, not the things.

One rule still concludes one fact. An incident with a state, a subject
and a severity takes three rules with one body, each spelling the same
key; the node is made by whichever comes first.

## Validity of a derived claim

Under `:extent-policy :premises` (the default) a derived claim's
validity extent is the **intersection** of the validity extents of its
premises -- the claims bound to the `?c` variables of the body's
`claim/7` goals for that solution (spec §8). `extent-intersection`
(cl-temporal-extent 0.3.0) does the work, with `:semantics :validity`
and `:standing :inferred`. A premise with no extent contributes
nothing; if no premise has one, the derived claim has none.

- An **empty** intersection means the premises never held at once. No
  claim is derived for that solution and `disjoint-premises` counts it.
- A **temporal** family with no extent to attach refuses at
  construction (`missing-claim-identity-component`), reported with the
  family as the tag.

**A merging rule unions several derivations.** One whose head family is
temporal, whose extent policy is `:premises` or `:stated`, and which is
not in a recursive stratum does not keep one claim per derivation. The
solutions of one **base tuple** -- the identity less the extent start
-- are merged into **runs**: sorted by start and joined where they
overlap or abut, two periods abutting when at most one nanosecond lies
between them, an unknown end absorbing every later solution. A run is
the union, so it does not depend on the order the solutions arrived.
`extent-union` (cl-temporal-extent 0.4.0) does the work.

### Ended runs stay current

A derived claim of a temporal family is *believed* and *holds now* as
two different things (derived validity design §1). A run that has
ended stays current, with a closed end: `claim-current/1` on a derived
claim means the rule still concludes that period from what is
believed, and whether it holds now is its validity, read with
`claim-valid-now/1` or `claim-valid-at/2`. Retraction means support
was withdrawn -- a premise was retracted, or the rule retired -- not
that the period ended. A premise that closes closes its conclusion at
the same instant, and the conclusion stays current.

This applies to a **sequenced** rule. `compile-rule` marks one, and
`compiled-rule-sequenced-p` answers which; when a rule is not,
`compiled-rule-unsequenced-reason` gives the first reason, in this
order: `"a production"`; `"the head family is not temporal"`;
`"the extent policy is stated"` or `"the extent policy is none"`;
`"the rule is recursive"`; and for a top-level goal, `"<goal> does
not name its claim or its family"`, `"<goal> reads the present"` (a
`claim-valid-now/1`), `"<goal> is a not over more than one claim goal
and its tests"` (a `not` that reads a claim and is no blocker; "Two
negations" below), or `"<goal> is not a claim goal, a test or a
threshold"`. A rule in a
recursive stratum is unsequenced at run time too, as merging is
suspended there; `%sequenced-rule-p` is the test the run paths use.

A sequenced rule's body has three readings, each built from the
compiled goal list:

- **as written** -- `compiled-rule-goals`;
- **over all time** -- `%all-time-goals`: every goal, less each loss
  threshold's comparison, which bounds the end instead, and less
  `now/1` when no gain threshold remains. A loss is therefore not a
  test here: after its instant the run is still derived. Each blocker
  `not` is replaced by a goal collecting the claims it matches;
- **as of an instant** -- `%as-of-goals`: each top-level claim goal
  over a temporal family is followed at once by `claim-valid-at/2` on
  its own claim variable, so it selects the claims valid at the
  instant. Where a later top-level goal says `claim-current` of that
  claim, the test is moved up behind it, so the three fuse to
  `claim-current-valid/10` and the validity index answers. Moving a
  test ahead of other goals changes no solution. Each negated claim
  is restricted to the instant too: no matching claim may be valid
  there. A claim with no extent counts as valid at every instant.

The tuple reconcile, and so the forward step's delta variants, read
over all time. A plain full pass reads as of the evaluation instant
and reconciles only the base tuples whose "holds now" changed, or
whose current claim carries another rule version -- a new version may
derive another period, so the old period must not keep the new
version's stamp. A `:history t` pass evaluates over all time with the
full sweep.

**What a plain pass does not see** (design §4.1): a change confined to
the past -- a premise back-dated into a period already over, a closed
premise retracted -- leaves every tuple's "holds now" as it was, so it
is not noticed. Nor is a change to when a present run will end: a
premise's open end closed at a future instant leaves both sides
holding now, so the tuple is left alone until that end passes. A
plain pass sees a blocker that covers the evaluation instant. A
blocker written for a period already over, or one still to come,
leaves "holds now" as it was and is not noticed. A forward step sees
these changes, because the change is a delta, and so does
`:history t`. Use `:history t` for a new rule on a store that has a
past, for a new version, and as the repair of last resort; a closed
run otherwise keeps the rule version that wrote it.

**Where the validity index answers the selection.** It answers only
outside a transaction, for a first claim goal the body says
`claim-current` of, and for the head's relation when the head's
subject namespace is a literal. A first goal that never says
`claim-current` reads its relation's claims and filters them, at the
cost of that relation's history. Inside a
caller's transaction the selection reads through it by the slower
route, with the same result. A later goal of a join still reads and
filters its own key's claims, at that key's cost whatever the route.

**An open-only filter defeats this.** `(claim-valid-to ?p nil)` in the
body is a goal like any other and stays in the over-all-time reading,
so the body matches only a premise that is open. The conclusion is
then retracted when the premise closes, instead of being written with
its closed end. The compile result still says "sequenced"; the filter,
not the engine, chose the old behaviour. A body under this meaning has
no "open only" filter: the engine decides when to read the present and
when to read all time.

**A `:stated` rule**, in any family, is evaluated as written in
every pass, since its period comes from the record and not from the
premises. Its plain pass
spares a run that ended before the evaluation instant -- the claim and
its `derived-from` records stay current -- where `:history t`
evaluates the body as written and sweeps it. A `now` comparison in
such a body stays a test, so a rule that keeps a loss test is
retracted at its flip in forward mode and by `:history t`; a plain
pass spares it. State the period in `valid-from` / `valid-to` instead.

`:extent-policy :none` derives claims with no extent at all, for a
non-temporal family.

Under `:extent-policy :stated`, `valid-from` and optional `valid-to`
name body variables whose values give each solution's validity interval
([derived validity design §6](superpowers/specs/2026-12-01-derived-claim-validity-design.md)).
The interval has `:semantics :validity` and `:standing :inferred`.
Premise extents and threshold bounds contribute nothing; body tests
remain tests. An absent `valid-to`, or a NIL value in a solution, means
an unknown end. A NIL start refuses the run with `valid-from is not an
instant`; an end before the start refuses it with `valid-to is before
valid-from`. Both refusals name the rule and carry tag `:rule`. Other
invalid instant values also refuse the run. Overlapping stated periods
of one temporal tuple merge into a run as any merging rule's solutions
do (above); in a recursive stratum they still refuse the run.
On a non-temporal family the stated extent is attached but does not
participate in identity.

For example, this rule gives each change a 24-hour period, even though
the earlier and later values' validity intervals are disjoint:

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

**The policy is orthogonal to the family's temporality (ruling P7).**
`:premises` on a *non*-temporal family still intersects and still drops
the disjoint solutions -- the extent is attached, it simply plays no
part in that family's identity, so two solutions differing only in
extent collapse to one claim. **The first solution's extent is the one
kept** (ruling T4-R3): the premises of the collapsed solutions are
unioned, and their extents are not re-intersected. Re-intersecting
would narrow a claim's validity by the accident of how many ways it was
derived, which is not what "the intersection of its premises" means for
a claim derived twice over. T4-R3 still applies to a non-temporal
family, to `:extent-policy :none`, and in a recursive stratum. For a
**merging rule** it no longer applies: the run is the union (above),
and does not depend on the order the solutions arrived.

## Provenance

A blocker is not a premise: no `derived-from` record names it, and
`premises-of` does not list it.

Every (derived claim, premise) pair is one claim of the `derivation`
family (spec §9): subject `(:claim . <derived identity key>)`,
relation `"derived-from"`, object the premise, producer `rule/<name>`,
the rule's `rule-version`, standing `:inferred`. **A premise in the
rule's own store is an edge** (GH #636): `derivation` is a family
with links and `derived-from` its link, so the record is the edge from
the derived claim to the premise, either of which may itself be an
edge (GH #632). What rests on a claim is its incoming `derived-from`
edges, and what it rests on its outgoing ones. The records reconcile
exactly as the claims do: a pair still asked for is kept and
re-versioned, one no longer asked for is retracted (`retract-claim`,
`rules/run.lisp`); a pair still asked for whose record is in the other
form, or ends at another node than its premise's current one, is
retracted and written again. **One record per pair**: the records
`rule/<name>` holds are the rule's alone, so a second record naming a
pair already kept, or a record under that producer whose relation is
not `derived-from`, is swept with them.

**A premise cited by a derivation cannot be deleted** (GH #636, as
GH #632 ruled for any cited claim): retract it. A producer that
regenerates by `delete-claims-by-producer` is refused for a claim a
rule concluded from (`endpoint-has-link-claims`); it retracts and
re-opens instead, or deletes the claims about it in the same
transaction. Retracting a premise is unaffected, and so is
`retire-rule`.

**A premise in another store stays a key record (spec §10, GH #332,
#636).** Its record is a binary vertex claim whose object is
`(:claim-elsewhere . <premise identity key>)` and whose `method` is
that store's name -- the downcased graph name, cl-llm's `store-name`
convention: the relation is an edge to a claim of this store and a
vertex to one elsewhere, as any link relation is an edge to a thing
and a vertex to a value. A kept record's `method` is **refreshed** to
the store its premise now comes from, in the same `copy`/`save` as its
`rule-version`; a premise that moves into or out of the rule's own
store changes the record's form, and the pair is written again.

That `method` is outside the identity tuple has a second consequence:
two stores holding one identity key contribute **one** record. The
rule's own store wins, else the first store in scope order, and the
other store's name is lost.

The reconcile never touches a node from another store. A premise leaves
the evaluation as `(identity-key . store-name)`, both computed inside
the snapshot that read it -- a node `index-lookup` returns under a
snapshot skips `ensure-node-bytes`, so reading its slots once the
snapshot has exited reads that store's heap with no read pin in force
(recon note C4).

Both reads filter the records on `derived-from`, so a `derivation`
record of another relation -- one a foreign writer left under the
producer, which the next run sweeps -- is never read as provenance.

- `(premises-of graph claim &key scope) => claims` -- the claims
  `claim` was derived from: the far ends of its `derived-from` edges,
  a retracted record's included, and each record of a premise
  elsewhere resolved in the store its `method` names. `scope` defaults
  to `(list graph)`, and a premise whose store is **not in `scope`** is
  dropped, never looked for in `graph` instead, so a caller who forgets
  the scope sees fewer premises and never wrong ones. A premise whose
  identity no longer exists in the store it resolves in is dropped too,
  rather than faked. A foreign store is read here, so call this outside
  a transaction: inside one, a `scope` naming a store other than
  `graph` is an operator error, signalled before any record is read
  (GH #53, ruling S3-F1).
- `(dependents-of graph claim &key current) => claims` -- every derived
  claim whose provenance names `claim`: the near ends of its incoming
  `derived-from` edges, a retracted record's included, and the claims
  whose records name it from another store by its identity key. With
  `:current`, only those still believed. No `scope`: the records and
  their subjects are `graph`'s whatever store `claim` lives in.

**Retracting a premise does not re-derive anything.** Its dependents
stay current and stay findable through `dependents-of`; deciding what
to do about them is the caller's, and in a multi-agent setting
kraison/blackboard's.

## Cross-store scope (GH #332)

A **scope** is the list of open stores a rule's body may read. It is a
run-time argument, never a slot on the rule: `run-rule graph rule
:scope`, `run-rules graph :scope`, and `graph-db::*claim-scope*` for a
Lisp caller writing a raw `select`. The rule's own store goes first
whatever the caller wrote, a store named twice is read once, and `nil`
or a scope naming the own store alone behaves exactly as slice 2 did.
Every store in a scope must be **keyword-named** -- `method` below is
the downcased `symbol-name` -- and a scope holding anything else, or
anything that is not an open store, signals before the rule is even
resolved.

**A rule writes its own store, only.** Every derived claim and every
`derivation` record lands in `graph`, whatever the scope. A wider scope
changes what the body can see and nothing about where the result goes.

**Both stores declare the family.** Compile and the strata stay
single-store (spec §6): a rule's text is validated against its own
store's schema. So a family read from another store must be declared
under both store names -- `(def-claim-classes fam :store-a)` and
`(def-claim-classes fam :store-b)`; the family registry is keyed on the
family symbol, the indexes are per store. A store in scope whose schema
never declared a family a goal names contributes nothing to that goal,
while the rule's own store still refuses an ill-typed goal as slice 1
documented.

**Where the body runs depends on the scope**, and the engine forces
that: inside a read-write transaction on A every read of B signals
`cross-graph-transaction-error` (GH #53). The own store alone is
evaluated inside the write transaction; another store in scope is
evaluated before it, under one composed read snapshot per store. Under
a shared system clock (GH #168) those snapshots take their epochs from
one counter -- comparable, and equal when nothing commits between the
acquisitions -- but never one instant, which the engine deliberately
provides for no cross-store read. The full contract, with the retry and
what a cross-store run is *not* serialised against, is under "Running a
rule".

**A premise from another store is named in its record**: the
`derived-from` record's `method` is that store's downcased name, `nil`
for the rule's own store. Nothing else crosses -- a premise leaves the
evaluation as an identity key plus that name, so the reconcile touches
no foreign node. Reading provenance back takes the same scope:
`(premises-of graph claim :scope (list a b))` resolves each premise in
the store its record names and drops the ones whose store is not in
scope. See "Provenance".

**The walk reads the scope too.** A goal that routes to no index walks
the family in every store in scope, and is refused as cost-unbounded
under a resource bound exactly as it is single-store. A scope neither
adds a refusal nor removes one.

**A Lisp caller binds the special itself.** `graph-db::*claim-scope*`
around a raw `select` buys the same reads with no rule involved. The
trap is the engine's rather than this system's: bind it **outside** a
transaction, or the first foreign read signals.

**Known limit: no cross-store cycle detection.** The cycle check is
over the rule's own store, so A's rule reading a relation B's rule
derives -- and B's reading one A's derives -- is neither refused at
compile nor settled at run. Recursion within one store is handled;
see "Recursive rules" below.

## Two negations

A body has two ways to say "not there", and they mean different
things (D2 of the forward-rules design,
`docs/superpowers/specs/2026-11-04-forward-rules-design.md` §5.1):

- `(not (claim ?c family ...))` is **closed-world**: no claim of that
  shape is on record. It is stratified negation: the relation under
  it must belong to an earlier stratum, and a rule that says it of its
  own stratum is refused at compile.
- `(claim-absent ?c family sns skey rel ons okey)` is a **determined
  absence**: somebody looked and found nothing. It answers the current
  claims of standing `:searched-empty` or `:determined-empty` under
  that relation, exactly `claim/7`'s routes with a filter, and it is a
  positive read for stratification, so a rule may use it freely. The
  weak absences, `:uncovered` and `:indeterminate`, and a retracted
  absence are not answers.

Say the second when the store records searches; say the first when
silence is the only evidence there is.

**A retracted claim is still on record, so it still blocks `not`**
(#479). Over a relation that rules derive and may lose, that makes
plain `not` depend on history: once a blocker has ever been derived,
its retraction (a lost derivation is retracted, never deleted) leaves
the record in place and the `not` stays false, and `run-rules` agrees,
so nothing reports it. An author who means "no *current* claim of this
shape", the stratified-negation reading, writes the test inside the
negation, as a conjunction:

```lisp
(not (and (claim ?r rt-claim "cell" ?n "rival" "cell" ?m)
          (claim-current ?r)))
```

which fires again the moment the blocker is retracted, under
`run-rules`, `:drain :commit` and `:drain :caller` alike
(`tests/rules/forward-tests.lisp`, the `nb-` rules pin the forms).
`and` takes any number of written-out goals, in a rule body and in
free text. `standing-query-problems` admits the plain form and this
one, and gives no reason for the plain form over a derived relation:
closed-world over the record is a legitimate meaning, and the lint
cannot know which one the author wants. `claim-absent` is neither: it
reads a recorded search, not a lost derivation.

**Write `and` there, not `if`** (#515). Until `and` was admitted in
text the documented form was `(not (if C T))`, and `(if C T)` commits
to C's first solution. Where one base tuple holds several claims, as
it does in a temporal family with a claim per period, that form tests
only the first the index returns: a retracted claim ahead of a current
one answers "not there". It is still right where a tuple holds one
claim, and a sequenced rule reads it as the conjunction (below); in
every other rule and in free text it means what `if` means.

### A blocker in a sequenced rule

A top-level `(not C)`, `(not (and C T ...))` or `(not (if C T))` is a
*blocker* when C is one `claim/7` or `claim-absent/7` goal that names
its claim variable and each T is a test of it, or a nested `and` or
`if` of tests. It keeps an otherwise
sequenced rule sequenced. `compiled-rule-blockers` holds one entry
per blocker. A `not` over anything else that reads a claim, such as
a join of two claim goals, leaves the rule unsequenced with the reason
`"<goal> is a not over more than one claim goal and its tests"`.

The conclusion holds where its premises hold and no blocker does.
In the tuple reconcile, `%desired` takes each solution's premises'
intersection, bounded by its thresholds, and `%minus-blockers` cuts
out the validity of every matching blocker. `extent-difference`
(cl-temporal-extent 0.5.0) does the cutting. What remains may be
several pieces; each merges into runs as any solution does.

The cut uses the blocker's outer envelope, from the earliest of its
start to the latest of its end. Each piece stays one nanosecond clear
of it, the same convention under which two runs abut. A blocker with
no validity extent blocks all time. Any blocker drops a solution
that itself has no extent. A wholly blocked solution is counted
nowhere, including under `disjoint-premises`.

**Currency stays the body's business** (#479, above). A retracted
blocker read by `claim/7` still blocks unless the body tests
`claim-current` inside the `not`; with that test, retracting the
blocker brings the conclusion's period back whole. `claim-absent/7`
already excludes retracted claims.

**Every matching claim counts.** A sequenced rule reads a blocker as
"each C that passes T" and collects all of them, whether the body
says `and` or `if`. Outside a sequenced rule only `and` asks every
claim: `if` as written tests one (#515).

A blocker that names no variable of the head is a global switch:
when it changes, it selects every tuple the rule derives.

## Recursive rules

A rule may read its own head relation, directly or through other
rules (GH #333). The compiler no longer refuses the cycle: it computes
**strata**, the strongly connected components of the relation
dependency graph, and `compiled-rule-stratum` /
`compiled-rule-stratum-relations` say which rules and relations a rule
runs with. Two things are still refused at compile, naming the rule
and the relation: a `not` whose goal reads a relation in the rule's
own stratum (unstratified negation has no fixpoint; a `not` over an
earlier stratum is fine), and a `claim/7` goal that leaves its
relation unbound (it would read every relation, its own included).

`run-rules` runs strata in dependency order. A stratum with a
genuinely recursive rule runs through `%run-stratum`, every rule of
the stratum together, in **rounds**:

- **A recursive rule -- one with a `claim/7` goal reading a relation
  of its own stratum through an unbound `?c` -- runs only its
  variants, round 0 included.** For each such goal, a variant answers
  it from the fixpoint's internal delta generator instead and leaves
  every other goal unchanged. Round 0's delta is empty, so a variant
  answers nothing there at no cost -- which is why an unanchored
  two-goal closure such as `t(x, z) :- t(x, y), t(y, z)` is not
  refused as cost-unbounded: neither goal ever reaches the unindexed
  scan. A rule that merely shares the stratum -- deriving one of its
  relations without reading any of them recursively -- runs its full
  body once, at round 0, and not again.
- **Round 0's delta is the stratum's base facts.** A recursive rule
  reads the delta *where its body reads the relation*, so without a
  seed a `reaches` claim somebody observed -- one no rule of the
  stratum wrote -- would be a premise for nothing and the closure
  would answer over rule-derived facts alone. Before round 0 the loop
  collects every claim of a stratum relation, in every store in
  scope, whose producer is none of the stratum's, and hands them to
  round 0 as its delta. **Current or not**, as `claim/7` answers
  them: the goal a variant substitutes has to answer what the goal it
  replaces would, or which of two recursive goals the fixpoint feeds
  would change what the rule means -- a body that wants currency says
  `claim-current`, exactly as it must of a plain read. They are
  premises like any other; they are never the producer's claims, so
  no reconcile keeps or sweeps them, and they are **not** added to
  the run's own derivation index -- nothing excludes a base fact from
  a plain read, so indexing it would answer it twice.
  The cost is one typed family walk per family the stratum derives
  into, per store, per stratum run -- the shape `claim/7`'s own
  fallback walk uses, minus the cost-unbounded refusal, this being
  the loop's own walk and not a goal a budget must preempt -- and
  that walk **records its reads**, so on the single-store path the
  whole family joins the write transaction's read set: the
  scan-and-write shape the engine warns falls back to the global lock
  under a concurrent writer (`map-vertices`, GH #92). Both belong in
  the measurement; a per-relation index would retire them
  (kraison/vivace-graph#350's sibling). Under a cross-store scope the
  walk runs under round 0's own snapshots.
- **A plain read of a stratum's own relation excludes the stratum's
  producers** (`*claim-exclude-producers*`, bound around every round,
  round 0 included). Round 0 sees base facts only, and a later
  round's plain reads still cannot answer from what the stratum wrote
  on a previous run: the fixpoint recomputes the whole derivation
  from scratch every time `run-rules` runs it, so a stale closure
  left standing from before is a premise for nothing. The exclusion
  is a list of `(producer . relation)` pairs, not of producers: a
  body reading a stratum producer's `derivation` records -- another
  family, another relation -- still sees them.
- **What exclusion removes, the run's own derivation restores.**
  `*claim-derived-this-run*` indexes this run's derivation so far --
  claims kept from before and newly constructed alike -- the same way
  `claim/7`'s subject and object routes are indexed, and unions it
  into a plain read's candidates and into `claim-producer/2`'s
  generator for an excluded producer. Only the delta's bound `?c` is
  never filtered by either mechanism. Without this a rule with two or
  more recursive goals would see the delta on whichever goal a
  variant substitutes and nothing on the others, since the delta
  generator only ever answers for the one goal position a variant
  binds -- an incomplete fixpoint.
- **A round's delta** is every identity first derived this run,
  whether constructed just now or already standing from before (kept,
  its node reused); it is written as it is found, per round, so the
  next round's delta and derived-this-run reads see it. The stratum
  stops at a round that derives nothing new. That is semi-naive
  evaluation: the answer is the same as re-evaluating everything each
  round, at a fraction of the cost. A kept identity is brought to
  this run's version and extent *before* it enters the delta, since
  it is the premise of everything a later round derives from it.
- `*rules-naive-rounds*` re-evaluates every rule in full each round
  instead of running the variants: a **debugging switch**, and a
  reference only over a closure a semi-naive run already committed.
  A from-scratch single-store naive run sees **none** of its own
  output -- it reads the relation directly rather than through the
  delta, and an index read does not see the open transaction's own
  writes -- so it is no oracle for a fixpoint it has to build.
- The sweep of claims no longer derived, and provenance, happen once
  per rule, at the fixpoint -- so a claim derived in an early round is
  never swept by a later one.

**Transactions.** A **single-store** stratum runs to its fixpoint --
every round and the final reconcile -- in **one transaction**: a
refusal in any round (the budget, a commit constraint, the rounds cap
`*rules-max-rounds*`, default 1000, tagged `:rounds`) leaves the
previous derivation standing, `derived`/`kept`/`swept` all reading 0,
exactly as for any other refused rule. A **cross-store** stratum
evaluates each round under snapshots and commits that round in its
own transaction on the own store, because a foreign read inside a
transaction is refused (GH #53) and a later round must see what the
earlier ones committed. A refusal there leaves standing whatever
rounds committed before it: `derived` counts what they wrote and
`rounds` names how many, while `kept` and `swept` still read 0 -- the
reconcile that would set them is itself inside the transaction that
just unwound.

`rule-report-rounds` is the rounds run (1 for a non-recursive rule),
`rule-report-stratum` the rules it ran with. A refusal anywhere in a
stratum's evaluation stops the whole stratum; every rule of it reports
the same `:refused` outcome, carrying whichever refusal fired first --
the report does not say which rule's own goal signalled it.

`run-rule` on one rule of a recursive stratum runs the whole stratum
and returns that rule's report -- on **any** member, the base case of
a closure included: what decides is whether the stratum is recursive,
not whether the named rule is. Deciding that costs a compile of every
member of the rule's stratum, since recursiveness is a property of the
compiled rule; a member that does not compile refuses the whole call
(above).

`select` and the guarded query surface are unchanged: a recursive
`<-` predicate there still runs top-down under the resource bounds,
unless it is tabled. `table-functor` declares a `<-` predicate tabled,
and a tabled one terminates over a cycle (the manual, "Tabled
predicates"; kraison/vivace-graph#122).

## `run-rules`

`graph-db.rules:run-rules (graph &key scope history) => list of
rule-report` runs every enabled rule the store can run, passing
`scope` through to each, in dependency order; `history` is
`run-rule`'s, for every sequenced rule. `scope` is checked once at
entry, so a scope that is not open, keyword-named stores signals even
on a store with no runnable rule. The order is: a rule that reads
relation R runs after every rule that derives R (spec §7). Strata are the compiler's
components, so the order always exists; ties keep the order the rules
came in. Both the compile and that order stay single-store, so a
cycle that runs through another store's rules is not detected.

- **A disabled rule is not in scope at all.** `rules-in-scope` filters
  on `enabled`, stored rules and `def-rule`s alike, so `run-rules`
  neither compiles a disabled rule nor counts it in the cycle graph --
  and a rule it would otherwise have made cyclic compiles fine while it
  stays disabled (ruling T3-R5). The one place `enabled` buys no
  exemption is the *write*: `%validate-rule-writes` compiles every
  `rule` record it commits, disabled or not, so a disabled rule is
  still a rule that could run. Disabling leaves what the rule derived
  current; `retire-rule` is how a rule leaves scope with its
  conclusions withdrawn ("Retiring a rule", #477).
- **A `def-rule` runs only where the store carries its family (ruling
  P8).** `*def-rules*` is image-wide; a rule whose family this store
  never declared is skipped silently, because it is not this store's
  rule. `run-rule` called on it directly still answers -- with a
  `:refused` report tagged `:rule`.
- **A rule that no longer compiles is reported and skipped**, never
  refused at open. Each of the two compile refusals is the *offending
  rule's own*, so a `def-rule` registered after a store's rules were
  written refuses at most the rule that carries the fault: a `not`
  over the rule's own stratum refuses the rule containing the `not`
  (the new `def-rule` can be what pulled the negated relation into
  that stratum, but the refusal is still the negating rule's), and a
  `claim/7` goal with its relation unbound refuses the rule holding
  that goal, in a stratum or not. A `def-rule` that merely joins a
  stratum -- closing an ordinary cycle -- compiles, and every other
  rule runs regardless.
- **`run-rule` refuses a whole recursive stratum when a member does
  not compile**, where `run-rules` reports that member and runs the
  rest. The fixpoint needs every rule of the stratum: one missing is
  an incomplete answer, not a smaller one.

## Retiring a rule (#477)

A rule that is disabled or deleted stops running, but what it derived
stays current, keeps feeding the rules downstream, and `run-rules`
leaves it there: a disabled rule is out of scope, so nothing
reconciles its producer's claims. A store whose rules can turn out to
be wrong -- rules an operator added, or a model proposed and a review
refuted -- needs a way to say "withdraw what this rule concluded".

`graph-db.rules:retire-rule (graph name) => rule-report` does that for
a stored rule or a stored production, in **one transaction**:

- the record leaves scope: a `rule` record is **disabled** (`enabled`
  nil; it stays readable and can be enabled again), a `production`
  record is **deleted**, since it has no `enabled` and
  `find-production` already answers NIL for a deleted one (#466);
- every current claim the producer `rule/<name>` or
  `production/<name>` derived is **retracted**, and so is every
  current `derived-from` record of that producer.

A retired rule's record is kept, so its claims keep their
`producer-of` edges. A retired production's record is deleted, so its
firings' edges end at a deleted node and a walk's liveness test hides
them; `claims-by-producer` still finds the firings (#646).

Retraction, never deletion: the claims and records stay on record, so
`premises-of` and `dependents-of` still answer through them,
`claims-by-producer` still returns them, and a read `:as-of` an
instant before the retirement sees them current. The report's
`outcome` is `:retired`, `swept` counts the claims and `records` the
provenance records retracted. A name with no stored rule or production
signals; a `def-rule` has no record to retire (`undef-rule` it, and
`run-rules` leaves its derivations as it does a disabled rule's).

Leaving scope and retracting go together in one transaction for a
reason: retracting a current rule's claims by hand is undone by D4,
which re-opens a derivation the rule still supports, as it should.

On a forward store the commit cascades as any lost premise does: the
retracted claims are −1 entries, the rules reading them re-derive
their dependents on the targeted path, a dependent with another
standing premise is kept and only its record of the retired premise
retracted, and a production watching a retracted claim hears `:lost`.
The retired production's **own** action hears nothing: its firings
are retracted, but the production has left scope before the step
runs, so no agenda entry names it. Under `:drain :caller` the cascade
waits for the application's `forward-step`, like any other delta.
After the step `run-rules` reports nothing to do.

Writing the rule again -- enabling the record, or a new record under
the name -- derives nothing by itself: a premise committed earlier is
not a delta. `run-rule` or `run-rules` then re-opens the same claims
and reports them `kept`, and a forward store cascades from the
re-opened claims as from any +1.

## Forward evaluation

Design: `docs/superpowers/specs/2026-11-04-forward-rules-design.md`
(decisions D1–D5 in its §1 are binding). Tracking: #456.

`run-rules` is pull: somebody calls it. Forward evaluation is push:
once a store opts in, every commit's claim writes are turned into a
**delta** and the rules that read what changed run from it, in the
committing thread, after the commit returns (D1: the derivation is a
follow-on transaction, not part of the committing one). Nothing calls
`run-rules`.

```lisp
(graph-db.rules:enable-forward-rules graph)    ; runs run-rules once
(graph-db.rules:forward-rules-enabled-p graph) ; => T
(graph-db.rules:disable-forward-rules graph)   ; drops the queue
(graph-db.rules:enable-forward-rules graph     ; #467: the hook queues,
  :drain :caller :on-queue #'wake-my-drainer)  ; the application drains
```

`enable-forward-rules` registers the store and runs `run-rules` once,
so a store with premises committed before the opt-in starts at its
fixpoint; its `:history` keyword is `run-rules`', so without it that
first run reads the present only. The opt-in is per open graph object
and lives in the image:
reopen the store, opt in again. Disable and close do not wait for a
step running on another user thread, even though status then says disabled.
Stop the caller's committers -- and under `:drain :caller` its
drainer -- before disabling or closing the graph.

**The delta.** `claim-delta` renders a committed transaction's writes
(every node of a registered claim family) as a table, relation →
list of `(claim . weight)`:

| write | weight |
|---|---|
| create | +1 |
| delete | −1 (the old version) |
| update that closes the transaction period (`retract-claim`) | −1 |
| update that re-opens it | +1 |
| any other update | −1 old version, +1 new version |

A claim created and deleted in one transaction nets to nothing. A
transaction that writes no claim queues nothing; one that writes a
`rule` record invalidates the compiled-rule cache.

**A step.** Strata run in dependency order, as `run-rules` runs them.
A stratum the delta does not touch -- none of its rules reads a
relation the delta names, positively or under a `not` -- is skipped.
A stratum touched only by +1 entries on positive reads runs the
**forward path**: every rule runs the variants of its body in which
one `claim/7` or `claim-absent/7` goal answers from the delta instead
of the store (the fixpoint machinery's `rule-delta/2`, now generated
for every claim goal, not only the recursive ones), no producer is
excluded, and the reconcile sweeps nothing and only adds provenance:
the step derived from a delta, not from the whole store, so a claim it
did not meet is not thereby lost. What a stratum constructed, re-opened or
retracted joins the delta the later strata see.

For a **merging rule** a step does not reconcile the delta's own
solutions. It collects the base tuples those solutions name, and the
tuples whose lost claims cite a changed premise, and re-derives each
with its head bound -- the **tuple reconcile** -- keeping, constructing
or retracting every claim the producer holds for it. The cost grows
with the touched tuple's derivations, not with the store. A run's
identity carries its start, so an extended run keeps its claim only
when the extension is forwards; a run extended backwards, or two runs
merged, retract one claim and construct or extend another. A kept claim
whose extent the reconcile changes is recorded as a change, so a rule
in a later stratum that reads it follows in the same step.

For a **sequenced rule**, a commit that writes, retracts or edits a
claim of a negated relation selects tuples too. `%blocker-delta`
collects the changed claims; `%blocker-variants` makes the negated
claim goal positive and binds it to the changed claim, then reads the
body without its blockers. Its solutions name the base tuples that
claim can block, and each gets the tuple reconcile. A blocker written
for a period already over therefore splits a closed run at once.
If a touched `not` belongs to an unsequenced rule, every rule of its
stratum takes the full path instead (`%delta-touch`,
`run-forward-strata`); a sequenced rule sharing that stratum then
sees only the blocker of now, until `:history t`.

**Lost derivations.** A −1 entry (a deleted or retracted claim) is
handled by one of three cases, the spec's §4.2 table:

| the lost claim is read by | what runs |
|---|---|
| a non-recursive rule, positively | the **targeted path**: `dependents-of` names the derived claims whose provenance cites it; each is re-derived with its head bound and kept, re-opened, or retracted; provenance is reconciled for those claims alone |
| a recursive stratum, positively | the stratum re-runs in full through the fixpoint, with the full sweep; provenance cannot bound a closure's loss |
| an unsequenced rule under `not`, or a rule reading an unbound relation (a +1 there too) | that stratum runs the **full path**, `run-rule` or the fixpoint with the full sweep |

A **merging rule** takes the tuple reconcile (above) in the first
case too: the claims that cite the lost premise only name their base
tuples, and each tuple is re-derived whole. A run that loses a
derivation in its middle splits into two claims; one that loses its
only derivation is retracted.

A lost claim a stratum itself derived -- a derived claim somebody
retracted by hand -- is re-checked on the targeted path too, and
re-opened when its premises still stand (D4: the derivation is
supported, so it is believed). To withdraw a rule's conclusions for
good, `retire-rule` takes the rule out of scope and retracts them in
one transaction ("Retiring a rule", #477); the step then cascades
from them. A retracted premise loses its
dependents only if their bodies notice: **currency is the body's
business**. A rule meant to track retraction says `claim-current` on
each premise it tracks, exactly as it must under `run-rules`; a body
that does not says that a retracted premise still supports its
conclusion, and the targeted re-derivation honours that. Lost derived
claims re-enter the step as −1 entries for the later strata, so a loss
propagates down the strata in the same step.

Each step's reports carry `rule-report-path`: `:forward`, `:targeted`
or `:full`. Each stratum commits
its own transaction, as `run-rules` does, and those commits do not
queue themselves again.

**The queue (D5).** Each enabled graph has one queue of pending
deltas. The committing thread's hook queues its delta and then
drains the queue, unless a step is already running on another thread,
in which case it returns at once and the running step takes the new
delta before it finishes. So a commit never waits on another commit's
derivation, derivations are serialised per graph, and one step may
run on a thread other than the one that committed the premise. The
caveat that follows: **do not expect a derivation the moment your
`with-transaction` returns** when other threads commit concurrently;
poll `forward-rules-status` for an empty queue, or read the derived
claims on the next commit's step. A commit made inside another
transaction (a nested `with-transaction`) queues only; the outermost
commit's hook, whatever graph it committed on and whether or not it
wrote a claim, drains every enabled graph's queue, so a body that
opened a transaction never has a step run inside it. A body that
unwinds after a nested commit leaves that delta queued until the next
outermost commit in the image, or an explicit `forward-step`. **A commit
whose thread is stopped by a time limit while it is written stands, but
its hook is not called** (#10029): its delta is never queued, the log says
so, and only `run-rules` derives what is missing. A step
that never quiesces -- an action that keeps writing what the
production reads -- is stopped by a **generation** on each queued
delta: a commit from outside the step is generation 0, an action's
commit is the generation of the delta being run plus one, and a delta
at `*rules-max-rounds*` is dropped with a `:rounds` failure on the
status while everything else is run. So a foreign commit never counts
toward the bound, however steady the stream, and neither does an
action that writes on every match without feeding its own read; only
a chain of deltas each fed from the last is stopped (#472, #475).

**`:drain :caller` (#467).** `(enable-forward-rules graph :drain
:caller :on-queue fn)` keeps the committing thread out of it: the hook
queues the delta and returns, so a commit runs no body and no action,
holds no lock a body would wait on, and an action may take the
application's own locks. The outermost commit's drain skips such a
graph, nested commits included, and a threshold timer's delta only
queues too. The application calls `forward-step` on a thread of its
choosing; it drains in commit order under the same D5 contract, and
returns at once when another thread's step is already running or the
graph is disabled. `fn`, a function of the graph, is called outside
every lock whenever a delta is queued -- by a commit, a timer, or a
commit during the opt-in's hold -- so a drainer can wake on it without
a signal of its own; a signal from `fn` is logged and recorded under
`:on-queue`. `forward-rules-status` reports `:drain`. Before
`disable-forward-rules` or `close-graph`, stop the committers and the
drainer: neither waits for a `forward-step` in flight on another
thread, and a `forward-step` that starts after the disable returns
having done nothing. The default, `:commit`, is unchanged.

**Failure (spec §4.4).** A rule that refuses in a step -- the rails,
a constraint, a bad instant, a functor's own refusal -- is reported
on the status and the step goes on with the next stratum and the
next delta; the commit that queued the delta was durable before the
step began and stays so. A condition that escapes the step is logged
and recorded the same way under the name `:step`.

```lisp
(graph-db.rules:forward-rules-status graph)
;; => (:enabled t :queue-depth 0 :running-p nil
;;     :failures (("web-hosts" . "rule: ...")) :timers 0
;;     :last-step-elapsed 0.004d0)
```

The last hundred failures are kept, newest first; `:last-step-elapsed`
is the wall seconds of the last `forward-step` drain, NIL before one.
`run-rules` after a failure reports the same refusal and repairs the
rest. The opt-in's own `run-rules` lands its refusals here too.

**The failure signal (#468).** `(enable-forward-rules graph
:on-failure fn)` calls `fn` with `(name tag text condition)` once for
everything that lands on `:failures`: `name` the rule or production
(or `:step`, `:rounds`, `:timer`, `:on-queue`), `tag` as a report
carries it (`:rule`, `:budget`, `:solutions`, a family name) or the
failure's own (`:action` for an action's error or an unregistered
action, `:writes` for a write outside the declared ones, `:match` for a
match that could not be rendered, `:scheduling`, `:timer`, `:step`,
`:rounds`, `:on-queue`), `text` the rendering on the status, and
`condition` the condition caught, or NIL where none was (`:rounds`, an
unregistered action). A cost-unbounded goal and a budget overrun are
both `:budget`; the condition tells them apart, a
`prolog-cost-unbounded-error` for the first. `fn` runs outside the
step's transactions, so it may record state or delete the stored
production whose action failed; the step stays sound and the
production fires no more. A signal from `fn` is logged and the step
goes on. `rule-report-condition` carries the same condition on a
`run-rule` or `run-rules` report, so a consumer that seeds one
production with `run-rule` reads a refusal the same way.

**The step's reports (#561).** `(enable-forward-rules graph :on-step
fn)` calls `fn` with `(graph reports)` after each queued delta's rules
have run: one `rule-report` for every rule that ran, derived and
refused alike, the objects `run-rule` returns. It runs outside the
forward state's lock and outside the step's transactions, on the thread
that ran the step -- the committing thread under `:drain :commit`, the
caller of `forward-step` under `:drain :caller`. The opt-in's own
`run-rules` is heard once too, with its reports, as `:on-failure`
hears its refusals; a run whose list of reports is empty calls
nothing. A signal from `fn` is logged and the step goes on, and the
commit that queued the delta is unaffected: an `:on-step` error is not
a failure on the status. Enabling again replaces `fn`, and NIL removes
it.

**Thresholds (D3).** A body may say `(now ?t)` and compare `?t` with
an instant of a premise claim: one of `claim-valid-from/2`,
`claim-valid-to/2`, `claim-recorded-at/2`, `claim-touched-at/2`,
`claim-retracted-at/2`, or `instant-offset/3` over one of them, with
`instant<`, `instant<=`, `instant>` or `instant>=`. Any other use of
`?t` is refused at compile, naming the goal: the instant a match flips
at must be a function of its premises, never of the clock. Each such
comparison is a **threshold** with a direction, a **gain** (false
before the instant, true from it: `(instant>= ?t ?d)`) or a **loss**
(`(instant< ?t ?d)`), and `compiled-rule-thresholds` lists them.

```lisp
;; "settled": a host has run web for a second
(claim ?p rt-claim "host" ?h "runs" "app" "web")
(claim-recorded-at ?p ?r) (instant-offset ?r "PT1S" ?d)
(now ?t) (instant>= ?t ?d)
```

Under the `:premises` extent policy on a temporal family, a gain sets
the derived claim's validity start to the flip instant and a loss sets
its end. In a **sequenced** rule a loss only bounds the end: after its
flip instant the claim is still current and no longer valid, and its
loss timer is not scheduled. A gain timer still derives the claim at
its instant. When a step or a `run-rules` evaluates a threshold rule,
it also evaluates the body without its thresholds and schedules a
**timer** at every flip instant still ahead; for a sequenced rule only
its gain thresholds are scheduled, a plain pass from the matches that
hold at the evaluation instant and `:history t` from every match. So
a premise whose validity starts later gets its gain timer from its
own commit, from `:history t`, or from the first pass after it
starts. `%schedule-rule` also leaves out a sequenced rule's blockers:
a blocker may end before a gain's flip instant, and a timer that finds
its tuple blocked changes nothing. A timer is due only strictly after
its instant, since a validity interval is closed. A run at exactly a
flip instant counts the flip as ahead when it comes strictly after
that instant: the end `claim-valid-now` reads, a loss by `instant<=`,
a gain by `instant>` (#535). A loss over a
premise whose start is
exact gives the derived claim a ranged start; its envelope, which
`claim-valid-from/2` and `claim-valid-at/2` read, is right (#514). When it fires the match's premise claims re-enter
the step as a delta: +1 for a gain, so the rule derives; for a loss
that is still scheduled (a rule that is not sequenced), +1 and −1, so
the targeted path retracts what no longer holds.

`claim-valid-now/1` is recorded as a gain on the claim's start and a
loss on its end. A production over a derived relation therefore hears
`:added` when a run starts and `:lost` when it ends, with no write to
the derived relation: the timer at the known end supplies the
`:lost`.

Timers are in memory, per enabled graph, on one thread named "forward
timer"; `disable-forward-rules` and `close-graph` stop it, and
`enable-forward-rules` rebuilds the timers from the store when it runs
`run-rules`. `forward-rules-status` counts them under `:timers`.

**Productions (spec §7).** A production is a body and an action: when
the body matches, the action runs. It is the OPS5 idea on top of the
Datalog layer, and it shares the layer's machinery: a production is
compiled as a rule whose head is a binary claim of the `firing` family
(subject namespace `production`, subject key the instantiation's key,
relation the production's name, object namespace `instantiation`,
object key the premises' identity keys in the clear, producer
`production/NAME`, rule version the production's), so forward evaluation derives, retracts
and re-opens firings exactly as it does derived claims, provenance
names each firing's premises, and `run-rules` repairs them. A stored
production retired with `retire-rule` has its firings retracted
without its own action hearing `:lost` (#477).

```lisp
(graph-db.rules:def-production "web-watch"
  :version "1" :family rt-claim :salience 10
  :body "(claim ?p rt-claim \"host\" ?h \"runs\" \"app\" \"web\")
         (claim-current ?p)"
  :writes '("watched")
  :action (lambda (event match) ...))
```

The **instantiation key** is the premises' identity keys **in body
order**, each with its own `|` escaped, joined with `|`, hashed to
sixteen hex digits by a small FNV-1a-64 written in the rules layer
(`sxhash` is not stable across images and no hashing library is a
dependency). Body order is what makes a self-join's `(a,b)` and
`(b,a)` two instantiations, as they are two rows of the query (#471).
The firing claim is binary: subject key the hash, object namespace
`instantiation`, object key the joined keys in the clear, so a match
reads its key off the firing and keeps it after a premise is deleted.
A premise deleted and written again with the same identity is the same
instantiation: the firing is re-opened, not duplicated. The body needs
at least one top-level `claim/7` goal and at most eight premises, and
a body with neither is refused in those words (#466).

A stored production is a `production` record (`make-production`,
slots `name version family body salience writes action`), `action` a
string naming a function registered in `*production-actions*`; a
record naming no registered action, or whose body does not compile,
is refused at commit. `def-production` registers both the spec and
the action under the production's name in the image. `:action` takes a
function, or a symbol that is looked up at fire time, so an action
redefined at the REPL is the one that runs (#464).

**One stratification graph.** A production's `writes` are edges from
each written relation to its reads, so a rule reading what a
production writes runs in a later stratum, and a production that
reads what it writes, or closes a cycle through its writes, is a
`rule-compile-error`. A write is a relation string, or `("family"
"relation")` when the body reads a family wide (#469); the run-time
check then holds the action to that family too.

**The agenda.** After a step's strata have run, the firings the step
changed become agenda entries, `:added` for a derived or re-opened
firing and `:lost` for a retracted one, sorted by salience descending,
then arrival, then key, and each is fired:

```lisp
(funcall action event match)
;; match => (:key "k1|k2" :premises (claims) :bindings (("?H" . "h1") ...)
;;           :firing claim)
```

`:premises` are the premise claims that still exist, in body order;
`:key` their identity keys in body order joined with `|`, read from the
firing claim (so a `:lost` match whose premise is gone still has it);
`:bindings` every variable the body text names, in first-appearance
order, each premise variable bound to its own premise -- `(("?P" .
claim) ("?H" . "h1") ...)` -- for an `:added` match, and NIL when the
body no longer matches or a premise is gone. Nothing synthesised
appears, and a body may name `?c` or `?instantiation-key` (#466).
`(match-row match)` renders a match as `run-guarded-prolog :format
:data` renders that solution, `(values columns cells)`: columns the
camelCase field names, a node its id string; both NIL without
bindings. `(find-production graph name)` answers the stored
`production` record or NIL. An action may `with-transaction`; its commit queues a delta the running
step takes next. A write to a relation outside the production's
`writes` is recorded on `forward-rules-status`'s failures and the
write stands; so is an action that signals, and the agenda goes on.
Matches present at enable and repairs by `run-rules` get firing claims
but no `:added` delivery; consumers read the firing claims for the initial
set. A firing's history is readable through version history only: re-opening
a kept derivation overwrites its transaction extent with an open-from-now one.

**Standing queries (#470).** "A standing query is a production whose
body is the query" (design §8) holds for the bodies
`(standing-query-problems text graph)` admits: it answers NIL when a
production over `text` delivers, commit by commit, exactly the rows a
full re-evaluation of `text` would add and lose, else a list of
reasons, each naming its goal. Admitted: top-level `claim/7` and
`claim-absent/7` with a variable `?c` and a literal relation, or a
family-wide read (#469); `not` over those, with a literal relation;
tests over bound values (`=`, `<`, `instant<`, `instant-offset`,
`point-within`, ...),
`and`, `once`, `if` and `forall` over tests, and `or` under `once` or
`not`;
`claim-current`; a premise's slot read as a filter with a literal,
`(claim-standing ?p "observed")`, or a slot no update changes
(`claim-relation`, `claim-producer` of a premise). Refused: every other
store read (`is-a`, `related`, `claimed`, `find-*`, views, edges,
`node-slot-value`, a `claim-producer` generator); a claim read nested
under `and`, `once`, `if` or `forall` with no `not` above it; an `or`
anywhere else, since it yields
a row per true branch and a production holds one row per
instantiation; `unique`, which keeps a seen-table across the query's
solutions; a slot an update can change read into a variable (the row
changes, the instantiation does not, so nothing is delivered --
`claim-standing`, the extent instants, and also `claim-recorded-at`,
which a re-open moves, and `claim-rule-version`, which an in-place
save moves); an effect or `repeat`; `now`; no premise; more than
eight. One timing caveat stands even for an admitted body: under
`:drain :caller`, a premise deleted and written again under the same
identity *between two drains* keeps its instantiation, so there is no
`:lost` and no `:added` though the query's row now carries the new
node's id; with a drain between the two commits the events are right,
and a retraction and re-open is unaffected.
The classification is `*standing-query-functor-classes*`
(`rules/standing.lisp`), one entry per registered functor; the rules
suite insists every functor has one, so a new functor chooses.
`compile-rule` does *not* refuse the rest: `run-rules` runs every
body correctly, forward mode's repair is `run-rules`, and a
`claim-producer` generator is the fixpoint's own idiom (ruling P5).
The check is the consumer's, at the moment it decides a body is a
standing query.

**Repair.** `run-rules` is the forward mode's repair: it computes the
same fixpoint from scratch and reconciles fully, so after any step it
reports nothing derived and nothing swept. If it does not, that is a
defect in the step.

**Cost.** A step reads in proportion to what it touches, not to the
rule's standing derivation (#457): each identity the delta derives is
resolved through the subject-relation index (the claims of one subject
under one relation, from every producer), each swept or kept derived
claim's provenance through the derivation family's subject index, and
nothing enumerates the producer. The derivation itself is proportional
to the delta's solutions. On the targeted path, `*rules-max-inferences*`
bounds each dependent's query separately, so the step total is that bound
times the dependents it re-derives. `forward-rules-status`'s `:last-step-elapsed`
is the last step's wall time; `bench-forward-step-reads` in
`tests/perf/rules-bench.lisp` runs a one-claim step against two
derived-set sizes and reports the ratio (near 1). The full path --
`run-rules`, `run-rule`, and a step's `:full` mode for a recursive
stratum that lost a premise or a touched `not` -- still reads the whole
producer, which is its job. One difference from that pass: two
*current* claims of one identity under one producer (a hand-made
duplicate) are both met by the full path, which sweeps the second,
and only one by the per-key path, which leaves the other alone.

**First compile.** The compiled query cache compiles a body's shape
natively the second time the image runs it (manual, "The compiled query
cache"), on the thread making that run: for a forward rule, inside a
drain. The inference budgets do not reach a compile. Its cost is linear
in the body's goals: about 0.4 s for six goals or for eight, 41 MB and
49 MB consed (`linux-xen-1`, `bench-rule-first-compile`). Until #505 it doubled
with each goal, and a body of eight exhausted a 4 GB heap. Until #507
each `(if test then else)` doubled it too, compiling the goals after it
into both arms; they now compile once, and eight such goals in a row
take 0.1 s and 14 MB where they took 22 s and 2.7 GB
(`bench-if-else-tail`).
