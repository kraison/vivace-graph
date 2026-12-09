# The GUI's explorer reworked: design

**Issue:** kraison/vivace-graph#553. **Builds on:** the GUI's first
design (`2026-08-27-vg-gui-v1-design.md`, #106), the explorer (#271),
the mounted app (#384), the three small defects (#554).
**Date:** 2026-12-09. **Status:** approved by Kevin 2026-12-09,
section 10's calls as written. He chose the arrangement (section 2)
from the mockup and how a node is named (section 4) the same day. A reviewer read the draft as its builder would; what
that changed is in sections 4, 5 and 10.

**Read with it:** `docs/gui-explorer-research.md` (what nine other
tools do), `docs/gui-explorer-functions.md` (every function of the
present explorer, numbered; this design uses those numbers), and the
mockup, `docs/mockups/2026-12-09-explorer.html`, which is the
reference for how the page looks and behaves. Where this text and
the mockup differ, this text is right and says so.

## 0. Problem

The explorer was built to walk a small graph from a node already in
hand. On a store of about a million nodes, shown inside another
page's frame, a person cannot do the three things an explorer is for
(Kevin, 2026-12-07):

- **Find a node.** A type's nodes are listed as an id and a class
  name, fifty of them, with no filter and nothing past the fiftieth.
- **Read a node.** The inspector takes 320 px from the canvas, beside
  a sidebar that takes 280 to 340 more.
- **Walk from a node.** A node on the canvas is labelled with its
  type, and an edge's ends are ids, so a person cannot tell what a
  neighbour is before or after going to it.

Two more, from a page that embeds the GUI:

- **The page's address carries nothing,** so no link and no embedding
  page can point at a node.
- **A symbol among a node's values is spelled in camel case** on the
  wire (`netHost` for a stored `net-host`), so a person reads a
  spelling the store does not have.

## 1. Intent

A person who knows roughly what they are looking for gets to the node
in a few steps, reads everything about it, and walks to its
neighbours by name, on a store where one type has hundreds of
thousands of nodes, in a window or in a frame of another page.

**Goals**

- A node is known by a name made of its own values, wherever it is
  shown: in a list, on the canvas, as an edge's end.
- A node is found by its type, by a value, or by its id, and the page
  says what a search costs before it starts and how far it got.
- The canvas keeps the main region. A node is read in a panel that
  folds, and that panel is where a walk goes on.
- The page works in a frame about 900 by 520 px and in a space 400 px
  wide.
- An address opens the page on a graph and a node.
- Every present function is kept (section 9).

**Not goals**

- Changing a graph: the explorer stays read-only (C14).
- A search index of the engine's own, or full-text search.
- The workbench: only what it hands to the canvas is touched.
- Saved canvases, styles a person edits, paths between nodes.

**Would make it a failure**

- A request that reads a whole large type before answering, or that
  holds the GUI's lock for many seconds.
- A list that shows a bare id where the node has values.
- A panel that takes room from the canvas without being asked.
- A function of today's page that is gone without a decision.

## 2. Approaches

Three arrangements were considered; Kevin chose the first.

1. **Panels over the canvas** (chosen). The canvas has the whole main
   region. Find floats over its left and the open node over its
   right; each folds to a tab. Finding, reading and walking are in
   one place, and nothing is taken from the canvas that was not asked
   for. Its cost: with both open in a window 1,280 px wide the clear
   canvas is about 580 px, so each must fold easily and stay folded.
2. **A table of a type's nodes as a view of its own,** the canvas a
   second view. Best for reading many rows, but finding is in one
   view and walking in the other.
3. **A drawer under the canvas** for the open node. Keeps the width,
   but a frame is short before it is narrow.

## 3. The page

The mockup is the reference. What it fixes:

### 3.1 The frame

- **A bar** across the top: a button with the picked graph's name,
  then the two tabs, Explorer and Workbench (F2).
- **The sidebar** (the roster and the stats, R1 to R7 and S1 to S9,
  unchanged inside) is behind that button. It is folded until asked
  for and remembers what the person chose. With no graph picked it is
  open. In a page 1,000 px wide or more it is a column beside the
  main region; narrower, it comes over the page and a click outside
  it folds it.
- **The explorer's main region** is the canvas, with a status line
  under it (C9: the counts; a dot and name for each type drawn; the
  notice; Fit; Clear).

### 3.2 Three sizes

Measured on the page's own box, not the window, so a frame behaves
as its size says.

| The page's width | Find and the open node |
|---|---|
| main region 1,000 px or more | both may be open, over the canvas's left and right |
| less, down to a page of 620 px | one at a time: opening one folds the other to its tab |
| a page under 620 px | Find, the canvas and the node take turns at the whole region, chosen by a switch of three under the bar |

Under 480 px of height the bar and the panels' paddings tighten.
Nothing else changes with height: the panels scroll inside.

A folded panel leaves a tab: "Find" at the top left, the open node's
name at the top right (in the narrow size, a line above the status
line that says "Read:" and the name). Whether each is folded is kept
in the browser.

**What unfolds the node's panel.** Asking to read does: a row in
Find, a neighbour in the panel, an address. A click on the canvas
does not: it selects the node and the panel, folded or open, stays
as it was, its tab showing the new name. That is the rule that keeps
the canvas's room the person's to give.

When a panel covers part of the canvas, centring a node and Fit use
the part that is clear.

### 3.3 Find

Two lists under one panel: **In the graph** and **On the canvas**.

**In the graph** has a type (every vertex type with its stored
count), a slot ("any slot" or one of the type's, marked where an
index serves it), how to match ("starts with", "contains", "is"), a
value, and a Find button. Under them one line says what the search
will do, before it is run:

| What is asked | What happens | What the line says |
|---|---|---|
| no value | the type's nodes in stored order, 50 at a time | "No value: lists the type's nodes as stored." |
| a value that is 32 hex digits | the node with that id, of any type | "That is a node's id: it is looked up directly." |
| a slot with an index, "is" or "starts with" | the index | "title has an index: found at once." |
| anything else | the type's nodes are read a step at a time | "No index serves this: it reads the type's nodes, N at a time." |

A row is the node's name (section 4), then a second line: the slot
that matched and its value with the match marked, or, with no value
asked, the node's next two slots. A row of a subtype carries its own
type. A click on a row puts the node on the canvas, selects it and
opens it to be read. Find stays open where there is room (P3 closed
its panel; that goes).

The foot of the list says where the list stands and offers the next
step:

- a list: "50 of 412,306", and More;
- an index: "50 by the index on title", and More; at the end,
  "1,204 found by the index on title";
- a read: "Read 20,000 of 412,306 · 37 found", and Read on; at the
  end, "Read all 412,306 · 211 found";
- an id: "1 node has this id" or "No node of this graph has this
  id";
- "Add these N to canvas" puts the rows shown, 50 at the most, on the
  canvas.

Changing the type runs the search again with the value kept. A click
on a vertex type in the stats (S3) sets the type, empties the value
and opens Find.

**On the canvas** lists every node drawn, by name with its type,
with a box that filters the list as it is typed in. A click on a row
selects the node, centres it and opens it.

### 3.4 The open node

A vertex (I1): its name and type as the title; its whole id with
Copy id and Copy address; how many edges come in and go out; Expand
(I4) and Remove (I5), or "Show on canvas" when it is not drawn; a
table of every slot and its value; then its edges.

**Edges are grouped by kind:** one group for each edge type in each
direction, with an arrow for the direction, the edge type, and the
count. A group lists its first 20 neighbours, each by name with two
of its slots, and offers 20 more at a time. A click on a neighbour
walks to it: it is put on the canvas with the edge between, selected
and opened. A group's "Add to canvas" puts that kind's neighbours on
the canvas, 100 at the most ("Add first 100" says so when there are
more).

**Walking back.** Two arrows at the panel's head go back and forward
through the nodes opened, as a browser's do.

**Values.** A string is shown as it is, a number as a number, a
symbol in its stored spelling in the code face, a list as its
elements, an object as JSON (I3), nothing as "none".

An edge (I2): its type as the title, marked as an edge; its id; the
nodes it runs from and to, each by name with its type and the first
eight digits of its id (the whole id on hover), each a way to that
node; Remove; its slots.

The panel has a fold button and a dismiss button (I6), and closes
when its node is removed, the canvas is cleared or the graph changes
(I7). In the two wider sizes its left edge drags to make it wider or
narrower, 280 px at the least; the width is kept in the browser.

### 3.5 The canvas

As today (C2, C3, C7, C8, C10 to C14), with these changes:

- **A node's label is its name** (C1 had the type's name). The type
  is the colour, as now, and the status line names each colour.
  A long name is cut with an ellipsis at about 130 px.
- **A click selects** and shows the node in the panel as 3.2 says
  (C4).
- **A double click expands** as now, 100 edges at the most (C5). When
  the neighbours do not fit around the node at the present zoom the
  view draws back to show everything; otherwise the node stays where
  it is.
- **A cut expansion says the true total** (C6): "Central: 100 of
  33,814 edges shown". The way to the rest is the panel's groups.
- **What an action added is marked** with a dashed ring until the
  next action.
- **Fit** brings everything into the clear part of the view.

### 3.6 The address

`#graph=NAME&node=ID` after the page's address, both parts optional.

- On load, and when the fragment changes while the page is open, the
  page picks the graph and, with a node, puts it on the canvas and
  opens it to be read. A graph that is not open, or an id of no node,
  shows the server's message where the stats or the panel would be
  (S8, I6).
- As the person opens nodes the page keeps its address current
  without adding to the browser's history, so an embedding page's
  Back button is not filled with the explorer's steps.
- "Copy address" in the open node copies it.
- An edge's id is taken too: the edge opens as 3.4 says, with its two
  ends on the canvas.

A fragment, not a query string: the page is static and may be
mounted under any prefix (F4), and the server has no part in it.

### 3.7 Kept in the browser

Whether the sidebar, Find and the node's panel are folded; the node
panel's width; the slots a person chose to name each type by, per
graph. Nothing else. The page works with no storage at all.

## 4. How a node is named

Chosen by Kevin, 2026-12-09: a rule, the person's choice over it,
and the mounting program's defaults between.

A node's name is the values of its **naming slots** joined with
" · ", leaving out a slot the node has no value for. If that leaves
nothing, the name is the first eight digits of its id and an
ellipsis.

A type's naming slots are, in order of precedence:

1. what the person chose for that type in this browser ("Named by"
   in Find: tick the type's slots, in the order wanted; "Use the
   default" forgets the choice);
2. what the program that mounts the GUI gave for that type
   (`make-gui-app` and `start-gui` take `:names`, a list of a type
   and its slots);
3. the rule: the first of the slots `name`, `title`, `label` that the
   type has; else the type's first slot, in the order it defines
   them, whose value in this node is a string.

The server makes the name, so one rule serves every route. A route
that returns nodes takes the person's choices as a parameter
(section 5).

**What "Named by" shows.** The type's slots as tick boxes. The ones
ticked are the person's choice, else the type's default as the
server gives it (5.6): the program's slots, or the one of `name`,
`title`, `label` the rule finds. Where the rule would fall to "the
first slot holding text", which differs from node to node, no box is
ticked and a line says so.

**What a change renames.** Everything on the page that shows a name
of that type, at once: Find's list is asked for again, the open node
is asked for again, and the canvas's nodes of that type are renamed
through the briefs route (5.7), a hundred ids a request.

Considered and not chosen:

- **Declared in the type's definition** (`def-vertex` naming its
  slots). Everyone would see the same names with nothing to set, but
  it changes the schema and what a store keeps on disk, existing
  stores declare nothing so the rule is needed anyway, and it can be
  added later as a fourth source without touching the rest.
- **The rule alone.** A type whose first text slot is not what a
  person knows it by would be stuck with it.

## 5. The routes

All under `api/graphs/:name/`, read-only, in the present error
contract. Names of fields follow the present style (camel case keys,
schema names in the engine's spelling, #277). New fields are added;
none is removed or renamed, so a page that reads today's answers
still works, with the one exception of 5.5.

A **brief** today is `{id, type}`. It gains `name`. Every route that
returns nodes takes `names`, the person's choices, as
`type:slot,slot;type:slot`; an unknown type or slot in it is
ignored.

**The routes stay in `gui/`.** They read the engine through the
functions it has, its internals included, as the present routes do.
No file of the engine's core changes in this build. Where a route
needs a walk the public functions do not offer (a place in the type
index; an ordered index's walk stopped and resumed), it uses the
internal one (`map-index-list`, `ix-map`). A seam worth adding to
the core is its own issue.

### 5.1 `GET nodes`: a type's nodes, listed or searched

Parameters: `type` (required unless `value` is an id), `slot`, `op`
(`starts`, `contains`, `is`; default `starts`), `value`, `limit`
(default 50, 200 at the most), `after` (the `next` of the answer
before), `names`.

The answer: `type`, `nodes`, `truncated` (as now), and:

- each node: `id`, `type`, `name`, `more` (its first two slots that
  are not naming slots, as `{slot: value}`), and, where a value was
  asked, `match`: `{slot, value}`, the slot that matched;
- `how`: `"list"`, `"id"`, `"index"` or `"read"`;
- `read`: how many of the type's ids this search has looked up so
  far, live nodes or not;
- `indexedBy`: the slot whose index answered (an index only);
- `next`: what to send as `after` for more, absent at the end.

The answer does not say how many the type has stored: counting walks
every id of the type, about 250 ms for 400,000 on each request when
it was tried (the bench, 2026-12-09). The page has that number from
the stats (5.6, `stored`), which count once a pick; it counts deleted
nodes until the store is compacted, as `read` does.

How it is served:

- **No value:** the type's nodes in the type index's order, deleted
  ones skipped. It is bounded as a read is: a request looks up at
  most a step's ids, so on a type with many deleted nodes a page may
  hold fewer rows than `limit`, even none, and still have a `next`
  (found in review, 2026-12-09).
- **An id:** `lookup-vertex`; the node's own type whatever `type`
  says.
- **An index,** when one can serve the slot for this type (5.6
  says which the page is told):
  - an ordered index whose first slot is `slot`, declared with
    `def-index` or with a slot's `:index` option, on the type or an
    ancestor: `is` always; `starts` when the value is a string and
    the index does not canonicalize (a canonicalizer need not keep
    prefixes, so there `starts` is a read);
  - a unique constraint on that one slot, scoped to the graph: `is`
    only. A constraint over several slots, or scoped to an origin,
    does not count.

  The walk is the index's own, in its order, from the value to the
  last key that equals it or begins with it. It is **paged like
  every other search**: it stops at `limit` hits and `next` resumes
  it, within a run of equal keys too (`index-lookup` reads every
  match at once, so it is not used: a slot with few distinct values
  would read much of the type). An index of an ancestor holds the
  ancestor's other subtypes as well, so each entry's node is checked
  against the type asked for; a walk therefore also stops after a
  step's worth of entries read, and says how many in `read`. The
  value is tried as a string and, when it reads as an integer, as
  that integer; another number (1.5) is found by a read (`contains`),
  not through the index. A probe the index's canonicalizer refuses
  is left out, and a hit is kept only if the node as read still
  carries the entry's key, as the engine's own lookups check. The index matches as it was declared: exact case unless it
  canonicalizes. There is no total count: the page's foot says
  "N found by the index" only when the walk has ended. *(The mockup
  always shows a total; it had the whole answer in hand.)*
- **A read:** everything else. The type's nodes are read in the type
  index's order, a step at a time. A step ends when it has found
  `limit` nodes or has looked up the step's size of ids, whichever
  is first; an id whose node is deleted counts, or a type full of
  deleted nodes would be read without bound. With no slot named, a
  node is matched over its own type's slots, a subtype's included. A
  node matches when the printed value of the slot (or of any slot,
  with none named; of any element, for a list) starts with, contains
  or equals the value, ignoring case.

**The step's size** is a number of ids fixed by measurement so that
a step answers in under a second on the bench's store (section 7).
It is 10,000: a step over nodes not read since the store was opened
took 0.60 to 0.64 s there, and 0.80 s from a place three quarters
into a type of 400,000, the walk to the place being the difference.
The mockup says 20,000. The page shows whatever the server says it
read.

**`next`** must let a search go on without reading again what it has
read. The type index is a linked list of ids with new nodes put at
its head (`index-list.lisp`), and walking ids without reading their
nodes is cheap (the stats count that way, #546). So a place in the
walk is the id last read, with the type's id for a type with
subtypes: the next step passes ids from the head until it meets that
one and reads on from there. A node added since the search began is
ahead of the place and is not in the search, and no row comes twice.
If the id is no longer in the list, a count of ids passed, sent
beside it, is the fallback. The bench says what the walk to a deep
place costs (section 7).

### 5.2 `GET node/:id`: one node

Gains, for a vertex: `name`, and `edges`: a list of
`{direction, type, count}`, one for each edge type the node has
edges of in each direction (`direction` is `"out"` or `"in"`).
`inEdgeCount` and `outEdgeCount` stay and are the sums.

The counts are of live edges, each read once without being kept
(`map-edges`). The adjacency index is keyed by a node and an edge
type (`ve-index.lisp`) and could give a count with no edge read, but
a deleted edge stays in it until the store is compacted, so its
count is wrong after a delete (found in the build, 2026-12-09). The
present route already reads every edge of the node, into two lists;
the bench says what a node with 20,000 edges costs (section 7).

Gains, for an edge: `fromNode` and `toNode`, each a brief with its
name. `from` and `to` stay as ids.

### 5.3 `GET neighbors/:id`: one kind of a node's neighbours

New. Parameters: `type` (an edge type, required), `direction` (`out`
or `in`, required), `limit` (default 20, 100 at the most), `after`,
`names`.

The answer: `nodes` (briefs with `more`, as 5.1), `edges`
(`{id, type, from, to}`, as the neighbourhood's), `next`. Only the
page's edges and their far ends are read, a step's worth at the
most, under one read snapshot as the neighbourhood is. It gives no
count: a count reads every edge of the kind (5.2), which would make
a page of one cost the whole node, and the page has the count from
the node route already (found in review, 2026-12-09). An edge is a
row when the engine's own walks would keep it (`active-edge-p`), so
the pages and the node route's counts agree.

### 5.4 `GET neighborhood/:id`

Its briefs gain `name`. The answer gains `total`, the node's edge
count in both directions (5.2's sums), so a cut answer can say the
true total. It counts the node's edges (5.2) and then keeps only up
to the limit; it no longer makes two whole lists to cut one.

### 5.5 A symbol among values keeps its stored spelling

Today a symbol or keyword among a node's values is handed to the
JSON encoder, which writes it in camel case (`%json-value`,
`gui/api.lisp`). It becomes a string in the stored spelling, lower
case: a keyword with its colon (`":net-host"`), another symbol by
its name alone (`"net-host"`). This applies wherever the GUI's own
routes write a node's value: the node route, `more` and `match`.

**This changes what a present reader of the node route sees** for
such values, which is the point: the present spelling is wrong. Keys
are not touched.

**The workbench's result rows are not changed here.** They are
written by the query layer's encoder, which the REST query route
shares (`%query-value->json`, `query/dsl.lisp`): a keyword in camel
case, any other symbol as its upper-case name. Changing it changes
REST's answers, so it is its own issue (#578), not part of this
build. Until then a symbol reads one way in the open node and
another in a result row.

### 5.6 What the stats say of each type

The stats' schema summary (S7) lists each type and its slots. For
each vertex type it gains:

- `stored`: how many nodes of the type and its subtypes are stored,
  from the counts the stats already make (#546), so no list is
  walked again. It is the "of" of Find's foot;
- `served`: the slots a search can use an index for, each with
  `"ordered"` or `"unique"`, by the very test 5.1 uses, an
  ancestor's indexes included;
- `namedBy`: the type's default naming slots (section 4): the
  program's, or the one the rule finds; empty where the rule falls
  to the first slot holding text.

The page marks slots and fills "Named by" from these, with what it
already loads (S9: one stats request a pick). The index inventory
(S6) is a list for reading and stays as it is: it has only the
`def-index` declarations, under the type that declared them, so the
page could not work the marks out from it.

### 5.7 `GET briefs`: names for nodes in hand

New. Parameters: `ids` (ids separated by commas, 100 at the most),
`names`. The answer: `nodes`, a brief for each id that is a vertex
of this graph, in the order asked; an id that is not is left out.

It serves a change of "Named by" (section 4) and the workbench's
hand-over (W1), which today asks the node route once for each of up
to 50 ids.

### 5.8 Limits

| What | Limit |
|---|---|
| a list page, a search's hits a step | 50 (the request may ask up to 200) |
| a read's step | fixed by measurement, section 7 |
| a group's page in the panel | 20 |
| a kind added to the canvas | 100 |
| a double click or Expand | 100 edges (as now) |
| the workbench's hand-over | 50 nodes (as now) |
| ids in one `briefs` request | 100 |

Every request reads a bounded number of nodes under the GUI's shared
lock, so a close or an open waits for at most one step.

## 6. Names on the page

The present names stay: Explorer, Workbench, Graphs, Stats, Refresh,
Open, Close, Expand, Remove, Clear, Slots. New ones, each the
writer's call: **Find**, **In the graph**, **On the canvas**,
**Named by**, **Edges**, **Fit**, **Copy id**, **Copy address**,
**Read on**, **Show on canvas**. "Inspector" was never on the page;
the panel has the node's name for a title.

## 7. What is measured

On a scratch graph the bench makes: one vertex type of 400,000 nodes
with six slots, one with an ordered index of distinct values and
one with an ordered index of ten values; a second type of
20 nodes, each with 20,000 edges to the first; nothing private. The
bench is written and its "before" recorded before any route changes
(the present routes, where the thing exists today), and run again
after, on the same machine in the same session.

| Measure | Before exists? |
|---|---|
| `nodes`, 50 of the large type | yes |
| `nodes`, an index, `starts` with 50 hits | no |
| `nodes`, an index, `is` on a slot with ten distinct values, 50 hits and the next 50 | no |
| `nodes`, one step of a read with no hit | no |
| `nodes`, a step of a read deep in the type (the walk to `after`) | no |
| `node`, a node with 20,000 edges | yes |
| `neighbors`, a page of 20 from that node | no |
| `neighborhood` of that node, limit 100 | yes |
| `briefs` for 100 ids | no |

The numbers go in the unit's issue and in the manual's GUI section.
The read's step size is set from the read's rows.

**Measured, 2026-12-09** (unit 1, #579): SBCL on a 30-core Linux
x86-64 server with other work running (load 5 to 7), the store closed
and opened again before measuring, before and after run by turns
twice, the median of five requests in milliseconds, both runs given.

| Measure | Before | After |
|---|---|---|
| `nodes`, 50 of the large type | 6.9, 6.3 | 9.9, 11.5 |
| the stats | 519, 508 | 524, 493 |
| `node`, a hub with 20,000 edges | 74.2, 74.6 | 78.5, 78.2 |
| `neighborhood` of that hub, limit 100 | 118.1, 103.4 | 105.3, 99.2 |
| `neighbors`, a page of 20 from that hub | | 6.9, 7.1 |
| `briefs` for 100 ids | | 10.5, 12.6 |
| `nodes`, an index, `starts` with 50 hits | | 12.7, 10.2 |
| `nodes`, an index, `is` on a ten-valued slot, 50 hits and the next 50 | | 21.2, 24.9 |
| `nodes`, one step of a read, 10,000 ids not read before | | 640, 597 |
| the same from three quarters into the type | | 804, 809 |

A page of 50 costs 3 to 5 ms more than it did: each row now reads
its node's values for a name and two more slots. The first run after
the routes changed found three costs that are gone (commit 46bec2f):
a count of the type's ids on every answer, a second walk to a place,
and a read snapshot on the node route.

## 8. How it is checked

- **The routes:** the GUI suite, as now: a test for each new
  parameter and field, the error contract for each new route, the
  stored spelling of a symbol, a read that stops at its step and
  goes on from `next` without a node twice, a node with more edges
  than a page.
- **The page:** a driver in the manner of the mockup's
  (`docs/mockups/2026-12-09-explorer-drive.mjs`): a headless browser
  over the DevTools protocol, clicking with the mouse, against a
  real GUI server on a scratch graph. It has a check for every
  function in `docs/gui-explorer-functions.md` that the page has, so
  "by hand" in that list becomes a check, and for each row of 3.2's
  table at its size. It is run before a unit is handed over. Whether
  CI runs it depends on a browser on the runners and is left to the
  build.
- **The frame's tests that read the sources**
  (`frontend-sits-in-a-frame`, `frontend-urls-are-prefix-relative`)
  are kept true.

## 9. Where each present function goes

Numbers from `docs/gui-explorer-functions.md`. "Same" means
untouched.

| Function | In the reworked page |
|---|---|
| F1 three columns | changed: 3.1, 3.2 |
| F2, F3, F4 | same |
| F5 no address | changed: 3.6 |
| R1 to R7 | same, inside the sidebar; R5's pick also follows the address |
| S1, S2, S4 to S9 | same |
| S3 a type's row opens its list | opens Find on that type (3.3) |
| P1, P2 the list of 50 | Find's list: names, More, a search (3.3) |
| P3 a row seeds the canvas and closes the panel | seeds, selects and opens the node; Find stays (3.3) |
| P4 close, empty, error | Find folds; "0 of 0"; the server's message in the list's place |
| C1 the type under a node | the node's name; the type by colour and in the status line (3.5) |
| C2, C3, C7 to C14 | same |
| C4 a click opens the inspector | a click selects; the panel shows it if open (3.2) |
| C5, C6 | same, and the view draws back when needed; the true total is said (3.5) |
| I1 to I7 | the open node (3.4); an edge's ends by name, their ids shortened with the whole id on hover |
| W1, W2 | same; the nodes arrive with names |

Nothing is dropped. What changes for a person used to the page: the
sidebar starts folded; a click on the canvas no longer opens a
folded panel; an edge's ends show eight digits of an id, not
thirty-two.

## 10. The writer's calls

For Kevin to check; each is as the mockup shows unless noted.

1. The sidebar is folded at the start, open when no graph is picked.
2. A click on the canvas leaves a folded panel folded.
3. Without an index a search reads a step at a time and says so; it
   is never refused and never reads the whole type in one request.
4. A read ignores case; an index matches as it was declared.
5. Symbols are written in their stored spelling, keywords with their
   colon, in the GUI's own routes. The workbench's rows and REST
   keep theirs until #578 is decided (5.5).
6. The address is a fragment, `#graph=NAME&node=ID`, and the page
   adds nothing to the browser's history.
7. The new names of section 6.
8. The first build has all of section 3. Left for later, each its
   own issue if wanted: a filter inside one kind of a node's
   neighbours; naming slots declared in a type's definition; a
   badge on a canvas node for neighbours not drawn; a list of an
   edge type's edges (S4 stays inert).
9. The mockup's step of 20,000 becomes whatever section 7 measures.
10. The routes are built in `gui/` on the engine as it is; no file
    of the core changes (section 5).

## 11. The build's units

Each an issue under #553, each handed over with its checks.

1. **The routes** (section 5, `briefs` and the stats' new fields
   included) with the bench (section 7) and the suite's tests. The
   page is untouched and still works: fields are only added, but
   for 5.5.
2. **The frame:** the bar, the sidebar behind its button, the three
   sizes with empty panels, the address, and the page's driver with
   the checks for what exists so far.
3. **Find and names:** 3.3 and section 4.
4. **The open node and the canvas:** 3.4 and 3.5; the old inspector
   and pick list go.

The manual's GUI section and the CHANGELOG change with each unit.

## 12. Left to the builder

- How `next` is encoded, within 5.1's rules for a list, a read and
  an index.
- Whether the counts by kind are the index's or exact (5.2), by the
  bench.
- How the page's script is split into files; today's split by pane
  is the model.
- The exact pixel sizes, within the mockup's.
- How the page's driver starts its server and its scratch graph.
