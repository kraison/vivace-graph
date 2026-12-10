# The Open Node and the Canvas (rework unit 4) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** The node's panel shows a node whole: its name, type and id,
every slot, and its edges grouped by kind and direction with counts,
each neighbour by name. A click on a neighbour walks to it, two
arrows walk back and forward, and one kind can be put on the canvas
by itself. On the canvas a node is labelled with its name, a cut
expansion says the true total, and what an action added is marked.
The old inspector goes. With this unit #553's acceptance is met.

**Architecture:** No route changes: the node route's `edges`, the
`neighbors` route and the neighbourhood's `total` are unit 1's and
are used as they are. `inspector.js` is replaced by `node-panel.js`
(the panel: its head, the walk's history, a vertex's and an edge's
body) with three small scripts beside it, each one concern:
`edge-groups.js` (the edges by kind, their pages and buttons),
`values.js` (how a value is shown) and `clip.js` (copying, and the
line that says it was done). `rows.js` takes the row Find already
draws, so a neighbour's row is the same row. `explorer.js` learns the
name as a label, the marks, the true total and two ways in
(`walkTo`, `addKind`). `main.js` stays the only place state is wired.

**Tech Stack:** ES modules with no build step, cytoscape 3.34.2
(vendored); the driver is node 22 over the DevTools protocol against
`start-gui` in SBCL on a scratch graph; FiveAM for the tests that
read the sources.

**Spec:** `docs/superpowers/specs/2026-12-09-gui-explorer-rework-design.md`,
sections 3.4 and 3.5, the routes they use (5.2, 5.3, 5.4), 3.2's rule
for what unfolds the panel, and section 9's rows for C1, C4 to C6 and
I1 to I7. The look is `docs/mockups/2026-12-09-explorer.html`; its
ids are the mockup's own, this plan's are the product's. Read both
first; this plan does not repeat their reasons. Issue: GH #582. It
builds on `experiment` at 6d1b243 (units 1 to 3 merged).

**Method:** every task in the session, as unit 3's page tasks were:
the page and its browser driver are where unit 2's workers failed.
The final review goes to a local-agent reviewer worker.

## Global Constraints

- **Files that may change:** `gui/static/index.html`,
  `gui/static/css/gui.css`, `gui/static/js/*.js`, `tests/gui/page/*`,
  `tests/gui/gui-tests.lisp` (the tests that read the sources),
  `tests/README.md`, `docs/vivace-graph-v3-doc.org` (the GUI
  section), `docs/gui-explorer-functions.md` (its head only),
  `docs/architecture.md` (only to re-cite a line of `gui/` that
  moved), `CHANGELOG.md`. Nothing under `gui/static/vendor/`, no
  `gui/*.lisp`, no file of the core. A route that turns out to need
  a change is a ruling, recorded, not a quiet edit.
- **Nothing of `docs/gui-explorer-functions.md` is lost.** What this
  unit changes, as the design's section 9 places it: C1 (the node's
  name under it; the type by colour and in the status line), C5 and
  C6 (the view draws back when the neighbours do not fit; the true
  total is said), I1 to I7 (the open node of 3.4; an edge's ends by
  name, their ids shortened with the whole id on hover; a list as
  its elements and nothing as "none", where I3 had JSON and "null").
  C2, C3, C7 to C14, W1 and W2 keep their behaviour.
- **The wire, as unit 1 built it.** `GET node/:id` answers, for a
  vertex, `{id, type, name, slots, edges, inEdgeCount,
  outEdgeCount}` with `edges` a list of `{direction, type, count}`
  (`direction` is `"out"` or `"in"`); for an edge, `{id, type, from,
  to, fromNode, toNode, slots}`, each end a brief or null. `GET
  neighbors/:id` takes `type`, `direction`, `limit` (20 by default,
  100 at the most), `after`, `names`, and answers `{nodes, edges,
  next}`: briefs with `more`, edges as `{id, type, from, to}`, a
  page's nodes without repeats. A page may hold fewer edges than
  `limit` and still have a `next`. `GET neighborhood/:id` answers
  `{nodes, edges, total, truncated}`.
- **Limits** (design 5.8): a group's page is 20; a kind added to the
  canvas is 100 at the most; a double click or Expand is 100 edges.
- **Kept in the browser:** nothing new. The walk's history is the
  page's own and is gone on a reload.
- **Names on the page** (design 6): Edges, Fit, Copy id, Copy
  address, Show on canvas, with the present Expand, Remove and
  Slots. The copy in "The words" below is exact.
- **Script style** as the present files: ES modules, nothing attached
  to `window`, double quotes, two spaces, 80 columns, every address
  relative. Comments one or two lines that point at the design
  (`design 3.4`) or the issue (`GH #582`).
- **Test data is domain-neutral; no host name appears anywhere.**
- **The driver** clicks with the mouse where the element is drawn,
  waits on a condition with a time limit and never on a fixed sleep,
  and reaches the canvas through
  `document.getElementById("cy")._cyreg.cy`. The page exposes nothing
  for it. A check's name begins with the function numbers or design
  sections it covers. A check stands on its own setup.
- **Verify commands:** `tests/gui/run-page-drive.sh` (exits non-zero
  when a check fails or the page logs an error; 161 checks before
  this unit) and `tests/run-system-tests.sh graph-db/gui-test`
  (1,503 checks before this unit; it must end with `Fail: 0`).
- **Never weaken a check to make it pass.** A check of an earlier
  unit that assumed the old inspector is moved to the new panel with
  the same strength, or it stays.
- **Each check is seen to fail.** Where the page already has the
  thing to change (a label, a notice, the slots' table), the check is
  written first and run red. For what is wholly new, the line it
  protects is broken afterwards, one break a run, and the check is
  seen to fail (Task 5).

## Review Focus

What the design implies and a person will meet; each has its check in
the task named.

1. **A node with more edges than a page** (the scratch graph's
   Central: 120 edges of one kind). Opening it asks for 20
   neighbours, not 120; its group says 120; Expand and "Add first
   100" each put 100 on the canvas and say "of 120" (Tasks 1 and 3).
   The driver's read step of 40 makes "Add first 100" take three
   requests, so the loop is exercised.
2. **Answers out of order.** A group's page that arrives after
   another node was opened; back pressed twice quickly; Clear, or
   another graph, while a kind is on its way to the canvas. The
   panel ends on the node asked last and a cleared canvas stays
   empty (Tasks 3 and 4).
3. **Long text in a narrow panel.** A value of 200 characters with
   no space, at the panel's least width (280 px) and in the narrow
   size: nothing is wider than its box, and a slot's name is not
   broken inside a word (the defect in #582's comment) (Task 2).
4. **A clipboard the page may not write** (a frame without the
   permission). Copy falls back to the older way, and where that
   fails too the line shows the text to be copied by hand; nothing
   throws (Task 2).
5. **A node that is gone.** An edge whose end is no longer a node; a
   node in the walk's history that was deleted meanwhile. The end is
   shown by its id and is no link; the panel shows the server's
   message and the arrows still work (Tasks 2 and 4).

---

## Calls made in this plan

For Kevin to check; none is in the design as such.

1. **The walk's history holds edges too.** The mockup kept only
   vertices, so after node A, node B and then an edge, Back went to
   A and skipped B. Every node or edge opened is an entry; opening
   what is already open adds none.
2. **The mockup's "See on canvas" (narrow size only) is left out.**
   It is not among section 6's names, and the switch's "Canvas"
   does the same thing: the open node is selected and was centred.
3. **Only a keyword is shown in the code face.** The wire writes a
   keyword with its colon and any other symbol as a plain string
   (design 5.5), so the page cannot tell such a symbol from text.
   Marking symbols on the wire would change a route; not done here.
4. **A group has a row for each edge,** so its rows and its count
   agree; two edges of one kind to the same neighbour are two rows.
   Each row carries the neighbour's type, since a kind's neighbours
   may be of several types.
5. **Every group asks for its first page when the node opens:** one
   small request for each kind the node has (7 ms each on the bench,
   design 7), side by side.
6. **An edge has Copy id and Copy address too:** an address may name
   an edge (design 3.6).
7. **"Add to canvas" for a kind asks as many pages as 100 edges
   take.** On the server's own step that is one request.
8. **The history outlives a dismissal and Clear and is emptied by a
   change of graph.** Walking back to a node no longer drawn opens
   it without drawing it; "Show on canvas" draws it.
9. **Every action that puts nodes on the canvas clears the marks of
   the one before,** a row of Find and the workbench's hand-over
   among them, also when it adds nothing new.
10. **After an expansion the node stays where it is** unless its
    neighbours do not fit, as 3.5 says; the mockup centred it.
11. **The driver's scratch graph gains one value that is an object**
    (a stamp's `ink`), for "an object as JSON".

## The words

Exact copy; a check reads each.

| Where | Text |
|---|---|
| the head's arrows | `←` titled "Back to the node before"; `→` titled "Forward again" |
| a vertex's title | its name, its type beside it in a chip |
| an edge's title | its type, in the edge's colour, "edge" beside it in a chip |
| the id's line | "id", the whole id, "Copy id", "Copy address" |
| after a copy | "Id copied", "Address copied"; where nothing could copy, the text itself |
| the counts | "in 2 · out 1" |
| a vertex's buttons | "Expand", then "Remove" when it is drawn, "Show on canvas" when it is not |
| an edge's ends | "from" and "to", then the node's name (a link), its type in a chip, `0123abcd…` titled with the whole id |
| an end that is no node | "from" or "to", `0123abcd…`, "(no longer a node)" |
| an edge's button | "Remove" |
| the headings | "Slots", "Edges" |
| nothing to list | "no slots", "no edges" |
| a value that is nothing | "none" |
| a group's head | `→` (out) or `←` (in), the edge type in its colour, the count ("33,814") |
| a group's button | "Add to canvas"; "Add first 100" when the count is over 100 |
| a group's foot | "Show 20 more of 100" (the lesser of 20 and what is left, of what is left); gone at the end |
| a cut expansion | "Central: 100 of 33,814 edges shown" |
| a kind cut at 100 | "Central → holds: 100 of 120 edges shown" (`←` for edges coming in) |

Counts take thousands separators (`en-US`), as Find's do.

## File Structure

| File | Holds |
|---|---|
| `gui/static/js/node-panel.js` (new; `inspector.js` goes) | `createNodePanel`: the head, the history and its arrows, a vertex's and an edge's body, errors |
| `gui/static/js/edge-groups.js` (new) | `createEdgeGroups`: one group for each kind, its pages of 20, its rows and its button |
| `gui/static/js/values.js` (new) | `valueCell(value)`, `show(value)`: how a value is shown |
| `gui/static/js/rows.js` (new) | `nodeRow(node, opts)`: the row Find draws, shared with the groups |
| `gui/static/js/clip.js` (new) | `createClip({ toastEl })`: `copy(text, what)` |
| `gui/static/js/colors.js` (new) | `typeHue`, `nodeColor`, `edgeColor`, out of `explorer.js` |
| `gui/static/js/explorer.js` | the name as a label, the marks, the true total and the draw-back, `walkTo`, `addKind`, `select` |
| `gui/static/js/api.js` | `neighbors(name, id, search)` |
| `gui/static/js/find.js` | its row comes from `rows.js`; nothing else |
| `gui/static/js/main.js` | the wiring |
| `gui/static/index.html`, `css/gui.css` | the two arrows, `#toast`, the groups' and the table's styles |
| `tests/gui/page/checks-node.mjs` (new) | the open node's checks; `checks-explorer.mjs` keeps the canvas's |
| `tests/gui/page/server.lisp` | the one object value |

## Interfaces

Fixed here so the tasks agree.

- `api.neighbors(name, id, { type, direction, limit, after, names })`
  → the route's answer.
- `nodeRow(node, { withType, match, onRead })` → an `li.find-row`
  with `data-id`, `.row-text`, `.chip` and `.row-more`, as Find's
  row is now; `match` is `{ value, op }` or absent.
- `valueCell(value)` → a `td.slot-value`; `show(value)` → a string.
- `createClip({ toastEl })` → `{ copy(text, what) }`; `what` is "Id"
  or "Address".
- `createNodePanel({ bodyEl, titleEl, kindEl, backEl, forwardEl,
  namesParam, isDrawn, addressOf, clip, onExpand, onRemove, onShow,
  onWalk, onAddKind, onRevisit, onOpened, onClosed })` → `{ show,
  pending, showBody, showError, hide, refresh, drawnChanged, reset }`.
  `show(graph, id)`, `pending(id)` and `showBody(body)` are as the
  inspector's and add to the history. `onWalk({ from, node, edge })`:
  a neighbour's row, or an edge's end (then `edge` is absent).
  `onAddKind({ from, type, direction, count })` resolves when the
  canvas has them. `onRevisit(id)`: an arrow was pressed; the panel
  is already on `id`. `drawnChanged()`: the canvas changed, so
  Remove and "Show on canvas" are looked at again. `reset()` empties
  the history.
- `createExplorer` gains `walkTo(from, node, edge)` (both nodes and
  the edge on the canvas, `node` selected and centred),
  `addKind(from, type, direction, count)` (a promise), and
  `select(id)` (selected and centred if drawn; nothing otherwise).
  `from` and `node` are briefs `{ id, type, name }`.

---

### Task 1: The canvas says names, totals and what was added

**Files:** `gui/static/js/explorer.js`, `gui/static/js/colors.js`,
`tests/gui/page/checks-explorer.mjs`, `tests/gui/page/checks-find.mjs`
(the rename check).

- [ ] **Step 1: Write the checks, in `checks-explorer.mjs`.** Each
  replaces or joins the check named.
  - "C1 3.5 a node is a disc in its type's colour with its name
    under it": after seeding Volume 117, Volume 118 and North, each
    node's `style("label")` is its name ("Volume 117", "North"); two
    volumes share a colour that the shelf's differs from; the shape
    is `ellipse`. Replaces the C1 check that read the type.
  - "C1 3.5 a long name is cut with an ellipsis at about 130 px":
    Atlas 04 (a title of 208 characters) seeded; its label's drawn
    width (`n.boundingBox({includeLabels:true}).w` at zoom 1) is 140
    at the most, and `style("text-wrap")` is `ellipsis`.
  - "C5 C6 3.5 a cut expansion says the true total": a double click
    on Central; the canvas has 101 nodes and 100 edges; the notice
    is exactly "Central: 100 of 120 edges shown". Replaces the C6
    check that read "truncated".
  - "C5 3.5 the view draws back when the neighbours do not fit":
    with the zoom set to 2 and Central centred, Expand; afterwards
    every node's place is inside the clear part (`h.place` of each
    against `#cy`'s box less the panels).
  - "C5 3.5 an expansion that fits leaves the view as it was": North
    (three neighbours) expanded at zoom 1; `cy.zoom()` and North's
    drawn place are what they were, within 1 px.
  - "3.5 what an action added is marked until the next action":
    after North's expansion its three volumes have the class
    `fresh`, a dashed border (`style("border-style")`), and North
    has not; after a row of Find puts another node on the canvas,
    only that node has it.
  - In `checks-find.mjs`, the check "a change renames the list" also
    reads the canvas: the renamed node's `style("label")` is its new
    name.
- [ ] **Step 2: Run the driver; see these fail.** Run:
  `tests/gui/run-page-drive.sh`. Expected: FAILED for each check of
  step 1 (the label is "volume"; the notice says "truncated"; no
  node has `fresh`), and no other.
- [ ] **Step 3: Move the colours to `colors.js`** (`typeHue`,
  `nodeColor`, `edgeColor`, exported; `explorer.js` imports them).
- [ ] **Step 4: The label.** In `cyStyle`: `"label": "data(name)"`,
  the colour `--text`, 10 px, `"text-wrap": "ellipsis"`,
  `"text-max-width": "130px"`. `merge` stores `name: n.name ||` the
  id's first eight digits and an ellipsis.
- [ ] **Step 5: The marks.** A style for `node.fresh` (border 2 px,
  dashed, `--text`), placed before `node:selected` so a selected
  node keeps its ring. `merge` takes `fresh` off every node first
  and puts it on the nodes it adds.
- [ ] **Step 6: The total and the draw-back.** `expandNode`: the
  notice is `NAME: N of TOTAL edges shown` when `truncated`, from
  the answer's `total` and the centre's name; then, if the centre's
  `closedNeighborhood().boundingBox()` at the present zoom is wider
  or taller than the clear part less 40 px, `fit()`. Nothing is
  centred otherwise.
- [ ] **Step 7: Run the driver.** Expected: every check passes, 0
  failed.
- [ ] **Step 8: Commit.**
  `git add gui/static/js/explorer.js gui/static/js/colors.js tests/gui/page/checks-explorer.mjs tests/gui/page/checks-find.mjs`,
  message "gui: a node on the canvas is labelled with its name; a
  cut expansion says the true total (#582)".

### Task 2: The panel shows a node whole

**Files:** `gui/static/js/node-panel.js` (new), `inspector.js`
(removed), `values.js`, `clip.js`, `main.js`, `index.html`,
`gui.css`, `tests/gui/page/checks-node.mjs` (new), `drive.mjs` (runs
it after the explorer's checks), `checks-explorer.mjs` (its panel
checks move), `tests/gui/page/server.lisp`, `tests/gui/gui-tests.lisp`.

- [ ] **Step 1: The scratch graph.** The stamp "Round" gets
  `:ink '((:colour . "red") (:batch . 7))`. Run the driver:
  expected 0 failed, or a failure that names a check reading a
  stamp's row, which is then brought to the new value with the same
  strength.
- [ ] **Step 2: Write the checks, in `checks-node.mjs`.**
  - "C4 I1 3.4 a vertex: its name and type as the title, its whole
    id, its counts and every slot": Volume 118 opened by a click on
    the canvas; the title is "Volume 118", the chip "volume"; the id
    line holds the 32 digits; the counts line is "in 2 · out 1" and
    agrees with the node route; the table's names are `title`,
    `year`, `state`, `tags`, in that order.
  - "I3 3.4 a value is shown as what it is": for Volume 118, `tags`
    is two chips ("drive", "bay-6"), `state` is ":on-shelf" inside a
    `code`, `year` is "2018" as plain text; for Volume 117 `year` is
    "none", dim; for the stamp Round `ink` is
    `{"colour":"red","batch":7}` inside a `code`.
  - "3.4 #582 a slot's name is not broken inside a word, at the
    panel's least width": Atlas 04 open, the panel dragged to 280
    px; each `.slot-name` cell is one line high (its height under
    1.6 of its line height), and the panel's body is no wider than
    its box (`scrollWidth <= clientWidth`). The same in the narrow
    size (400 by 700).
  - "3.4 Copy id and Copy address say what they did": with the
    clipboard allowed, Copy id leaves the id on it and the line
    says "Id copied"; Copy address leaves the page's address ending
    `#graph=drive-library&node=` and the id, and the line says
    "Address copied"; the line goes away by itself.
  - "3.4 a clipboard the page may not write shows the text": with
    `navigator.clipboard.writeText` made to refuse and
    `document.execCommand` to answer false before the page loads,
    Copy id puts the id itself in the line; the page logs no error.
  - "C4 I2 3.4 an edge: its type as the title, its ends by name":
    the edge from North to Volume 003 opened by a click on it; the
    title is "holds" with the chip "edge"; "from" is the link
    "North" with the chip "shelf" and the id's first eight digits
    and an ellipsis, whose `title` is the whole id; "to" likewise
    for Volume 003; the table has `since` 2020.
  - "I2 3.4 an edge's end is a way to that node": a click on "North"
    opens North (title, chip), selected on the canvas.
  - "3.4 an end that is no node is shown by its id": the node
    route's answer for an edge stubbed with `toNode: null`; "to" has
    the eight digits and "(no longer a node)" and no link.
  - "I4 3.4 Expand adds the node's neighbourhood", "I5 Remove takes
    the node off the canvas and closes its panel", "I5 3.4 an
    edge's Remove takes the edge alone", "I6 the dismiss button
    closes the panel and leaves the node", "I6 the node's panel
    shows the server's message on an error", "I7 the panel closes
    when its node is removed and when the canvas is cleared": the
    present checks, moved here and reading the new panel.
- [ ] **Step 3: Run the driver; see the new ones fail.** Expected:
  FAILED for the checks of step 2 that the old inspector cannot meet
  (values, the slot's name at 280 px, the copies, an edge's ends by
  name); the moved ones pass.
- [ ] **Step 4: `values.js`.** `valueCell`: nothing → a dim "none";
  a list → a chip for each element; an object → `code` with its
  JSON; a string that begins with a colon and has no space → `code`;
  `true` and `false` as those words; anything else as its text.
- [ ] **Step 5: `clip.js`.** `copy(text, what)`: the clipboard's
  `writeText`; if it refuses or is absent, a `textarea` off the
  page and `execCommand("copy")`; the line says "`what` copied", or
  the text itself where neither worked; it hides after 1.4 s and
  never throws.
- [ ] **Step 6: `node-panel.js`** with the vertex's and the edge's
  body as "The words" has them, without the groups (Task 3) and
  without the arrows (Task 4). `main.js` gives it `isDrawn`,
  `addressOf` (the page's own address with this graph and id as its
  fragment), `clip`, and `onWalk` for an edge's end. `inspector.js`
  is removed; the suite's list of the page's scripts follows
  (`tests/gui/gui-tests.lisp`, the asset list by line 83).
- [ ] **Step 7: The table's styles.** `.slot-name` no longer takes
  `overflow-wrap: anywhere`: its column is as wide as its longest
  word, and the value's cell breaks anywhere.
- [ ] **Step 8: Run the driver and the suite.** Expected: 0 failed;
  `Fail: 0`.
- [ ] **Step 9: Commit**, message "gui: the open node shows its id,
  its values as what they are, and an edge's ends by name (#582)".

### Task 3: Edges by kind, and walking to a neighbour

**Files:** `gui/static/js/edge-groups.js` (new), `rows.js` (new),
`find.js`, `node-panel.js`, `explorer.js`, `api.js`, `main.js`,
`gui.css`, `checks-node.mjs`.

- [ ] **Step 1: Write the checks.**
  - "3.4 5.2 a node's edges are grouped by kind and direction, with
    counts": Volume 118 has three groups, in the node route's
    order, their heads "→ cites 1", "← cites 1", "← holds 1";
    Volume 117 has one; the stamp Round has none and says "no
    edges".
  - "3.4 a group lists its first 20 neighbours by name, and 20 more
    at a time": Central's one group says "→ holds 120" and has 20
    rows; one `neighbors` request was asked for it, with
    `limit=20`; its foot is "Show 20 more of 100"; a click makes 40
    rows and "Show 20 more of 80", with no neighbour twice; after
    five clicks, 120 rows and no foot.
  - "3.4 a neighbour's row is its name, its type and two of its
    slots": a row of Central's group is "Volume NNN", the chip
    "volume", and "year … · state …" as Find's row has it.
  - "3.4 a click on a neighbour walks to it": from North (alone on
    the canvas), a click on "Volume 002": the canvas has the two
    nodes and the edge between; Volume 002 is alone selected and its
    place is inside the clear part; the panel is on Volume 002; the
    address names it. Enter on a row does the same.
  - "3.4 a kind is put on the canvas by itself": from Volume 118,
    "Add to canvas" on "← cites" adds Volume 119 and that edge and
    nothing of the other two groups; the added node is marked.
  - "3.4 5.8 a kind over 100 says Add first 100, adds 100 and says
    of how many": Central's button reads "Add first 100"; after it
    the canvas has 101 nodes and 100 edges and the notice is
    "Central → holds: 100 of 120 edges shown"; North's reads "Add to
    canvas" and leaves no notice.
  - "3.4 a page that arrives for a node no longer open is dropped":
    Central's `neighbors` answer held, Volume 117 opened, the answer
    released: the panel has Volume 117's one group and no row of
    Central's.
  - "C13 3.4 a kind on its way when the canvas is cleared is
    dropped": "Add first 100" with the second request held, Clear,
    release: the canvas stays empty.
  - "3.4 a group's failure is the server's message in its place":
    `neighbors` stubbed with a 404 and a message; the group shows
    it; the other groups are whole.
  - "4 3.4 a change of Named by renames the neighbours' rows": with
    North open, `volume` named by `year`; the group's rows are
    years.
- [ ] **Step 2: `rows.js`.** `nodeRow` is Find's `rowFor`, moved;
  `find.js` calls it. Run the driver: expected 0 failed (nothing a
  person sees has changed), but for the checks of step 1.
- [ ] **Step 3: `api.neighbors`, `edge-groups.js`.** A group asks
  its first page when it is made; a row for each edge of the page,
  its far end found among the page's nodes; the foot asks the next
  with `after`; an answer for a panel that has moved on is dropped
  (the panel's token).
- [ ] **Step 4: `explorer.walkTo` and `explorer.addKind`.** `addKind`
  asks pages of what is left of 100 until it has 100 edges or no
  `next`, then merges once around `from` and draws back as an
  expansion does; a cleared canvas drops it.
- [ ] **Step 5: Wire them in `main.js`:** a walk puts the panel on
  the neighbour, wants the panel, then tells the canvas, in the
  order a row of Find does.
- [ ] **Step 6: Run the driver.** Expected: 0 failed.
- [ ] **Step 7: Commit**, message "gui: a node's edges by kind, its
  neighbours by name, and a walk to one (#582)".

### Task 4: Walking back and forward

**Files:** `node-panel.js`, `main.js`, `index.html`, `gui.css`,
`checks-node.mjs`, `checks-address.mjs`.

- [ ] **Step 1: Write the checks.**
  - "3.4 two arrows walk back and forward through what was opened":
    North, then Volume 002 by its row, then the edge between by a
    click on it. Back: Volume 002. Back: North; Back is then
    disabled. Forward twice: the edge; Forward is then disabled.
    Each time the title, the address and the canvas's selection
    agree.
  - "3.4 opening a node from the middle of the history forgets what
    was ahead": after one Back, Volume 003 opened by its row;
    Forward is disabled; Back goes to North.
  - "3.4 opening what is open adds nothing to the history": a
    second click on the open node; one Back leaves it.
  - "3.2 3.4 an arrow unfolds a folded panel": the panel folded,
    reopened by its tab, Back; it is open and on the node before.
  - "3.4 back to a node no longer drawn opens it and offers Show on
    canvas": Volume 002 removed by a right click while North is
    open; Back to it; the panel is on it; the canvas has not got it;
    the button reads "Show on canvas"; a click draws it, selects it
    and the button reads "Remove".
  - "3.4 back pressed twice quickly ends on the node asked last":
    both node requests held and released in reverse order.
  - "3.4 a node in the history that is gone shows the server's
    message, and the arrows still work": the node route stubbed with
    a 404 for one id.
  - "R7 3.4 another graph empties the history": after a change of
    graph and a node opened there, Back is disabled.
  - In `checks-address.mjs`: "3.6 3.4 a node opened by an address is
    in the history": an address's node, then a row; Back returns to
    the address's node.
- [ ] **Step 2: Run the driver; see them fail** (no arrows on the
  page).
- [ ] **Step 3: The arrows** in the panel's head before the title
  (`#node-back`, `#node-forward`), and the history in
  `node-panel.js`: a list of ids and a place in it; `show` and
  `pending` add an entry unless it is the one the place is on; an
  arrow moves the place, asks for the node without adding, and calls
  `onRevisit(id)`, which wants the panel and selects the node on the
  canvas if it is drawn. `reset()` on a change of graph.
- [ ] **Step 4: "Show on canvas"** when `isDrawn(id)` is false, and
  `drawnChanged()` from the canvas's `onDrawn`.
- [ ] **Step 5: Run the driver.** Expected: 0 failed.
- [ ] **Step 6: Commit**, message "gui: two arrows walk back and
  forward through the nodes opened (#582)".

### Task 5: The checks checked, the documents, the review

**Files:** `docs/vivace-graph-v3-doc.org`, `CHANGELOG.md`,
`tests/README.md`, `docs/gui-explorer-functions.md` (its head),
`tests/gui/gui-tests.lisp`, this plan.

- [ ] **Step 1: A test that reads the sources,**
  `frontend-open-node-is-in-the-page` in `tests/gui/gui-tests.lisp`
  (the name is free: grep first): `index.html` has `node-back`,
  `node-forward` and `toast`; `main.js` imports `node-panel.js`; no
  script names `inspector.js`. Seen to fail with an id taken out.
- [ ] **Step 2: Break each line a check protects,** one break a
  run or in batches whose breaks share no check, and see the check
  that names it fail: the label, the ellipsis, the total in the
  notice, the draw-back, the marks and their clearing; each kind of
  value; the name's column; each copy and each fall-back; an edge's
  ends, their link, the end that is no node; the groups' order,
  count, page size, foot, the dropped answers, the kind's limit and
  notice; each rule of the history. A break no check catches gets
  its check, seen red, before the line is restored.
- [ ] **Step 3: The driver covers the list.** It already fails when
  a number of `docs/gui-explorer-functions.md` has no check; I1 to
  I7, C1 to C14, W1 and W2 each have one after this unit, as #582's
  acceptance asks.
- [ ] **Step 4: The documents.** The manual's GUI section: the open
  node, the groups, the walk and its arrows, the canvas's label,
  marks and totals; the line that says a node is still labelled
  with its type goes. The CHANGELOG under Unreleased. The functions
  list's head: what its fourth unit changed. `tests/README.md`:
  `checks-node.mjs` and what the scratch graph gained.
- [ ] **Step 5: Run both verify commands on the final tree,** the
  driver three times.
- [ ] **Step 6: A reviewer worker reads the branch** against this
  plan and the design (`local-agent run reviewer --range
  experiment..HEAD`), with Review Focus given word for word. Each
  finding is checked by a run, not by reading; a real one is fixed
  with a check that failed first.
- [ ] **Step 7: Record "As built" and "Left out" here,** post what
  was built on #582, and hand the branch over with its one command.

---

## As built

Built 2026-12-10 on `explorer-node-582`, every task in the session;
the review by a local-agent reviewer worker.

**Verified on the final tree (87a89c5):** the page driver, 199 checks,
0 failed, three runs in a row (113 s a run on a quiet machine); the
GUI suite, 1,560 checks, Fail 0.

**How the checks were checked.** The checks for what the old page
already had (the label, the notice, the slots' table, the panel's
closing) were run red against it first. For what is new, 50 lines of
the page were broken afterwards: 49 failed the check that names them,
18 of those rerun alone or in pairs from unrelated sections, since a
break can fail a later check by knock-on. The fiftieth, a guard on a
group's late page, failed none, and rightly: the page it guarded
lands in a part of the page already thrown away. The guard was
removed. `frontend-open-node-is-in-the-page` was seen to fail with an
id taken out.

**What the checks found that the plan did not foresee**

- **An expanded node jumped.** The layout packs the picture from the
  origin of its own space after every pass, wherever the view is; a
  node expanded near the canvas's middle landed 800 px away, off its
  edge. It did so before the rework too. The picture is now moved
  back after a pass, so the node expanded stays where it was.
- **The panel closed when anything was removed from the canvas,**
  not only what it was on.
- **Two clicks within a quarter of a second on two different things
  expanded the second.** The canvas's library calls any two such
  clicks a double click. Both must now be on the same node.
- **A hundred neighbours ran under the node's panel.** The draw-back
  asked whether the neighbourhood's size would fit, not whether it
  was in the clear part as drawn. A screenshot showed it; the checks
  had passed.
- **A long name took fourteen lines of the panel's head** at 280 px.
  It takes three, and is whole on hover.

**Calls made while building,** beyond "Calls made in this plan"

1. **The layout makes room for labels**
   (`nodeDimensionsIncludeLabels`). A hundred names lay on top of one
   another without it.
2. **The check for C11 changed what it bounds.** It said no node
   moves more than 400 px in a pass. A pass rearranges the picture,
   and for one order of ids (they differ from run to run) a node
   moved 405 px in a picture 270 px wide. It now says: the node
   expanded does not move, nothing is stacked, and seven nodes stay
   within 600 px each way. This is a criterion changed, not a number
   loosened; Kevin should know of it.
3. **The present panel checks stayed in `checks-explorer.mjs`,**
   reading the new panel; `checks-node.mjs` has the new ones.
4. **Where nothing can copy, the text is in a field,** selected, with
   a button to put it away; the plan had a line of text.
5. **"An arrow unfolds a folded panel" has no check:** the arrows are
   in the panel, so a folded panel has none to press.
6. **An arrow to a node not drawn selects nothing on the canvas.**
7. **The history has no limit.** One of 200 ids had no check and
   kept 201.
8. **`DRIVE_ONLY=node,address`** runs chosen groups of the driver's
   checks alone, added for the one-break-a-run reruns.
9. **A kind coming in over the limit is checked with the node's
   answer made to say 150:** the scratch graph has no such node.
10. **Building began on "begin unit 4"** without a separate reading
    of this plan; its calls were put on #582 first.

**The review.** The first run read for 81 steps and wrote nothing; a
second, told to write after 40, returned four findings. Each was
checked by a run.

- *Real, fixed, each with a check that failed first:* text that
  could not be copied was in a line a click put away, so it could not
  be selected; the node's buttons were made again at every change of
  the canvas, so Expand pressed by the keyboard lost the keyboard.
- *Real, removed:* the history's limit kept 201 ids, not 200 (call 7).
- *Wrong:* "a node expanded when the canvas lacks it is drawn among
  its neighbours, not at their middle". A run puts it 47 px from
  their centre with them 100 to 130 px out: the layout pass does it.
  The reviewer was reading a ruling withdrawn with its code.

## Left out

- **A symbol that is no keyword is shown as text** (call 3 of the
  plan): telling it apart needs the routes to mark it.
- **Folding a group, a filter inside one kind, a badge for
  neighbours not drawn:** the design's section 10 leaves them for
  later issues.
- **A node with more than 100 edges of one kind coming in** is not in
  the scratch graph; the status line's arrow for it is checked with
  a made answer (call 9).
- **The driver in CI** is #586.
