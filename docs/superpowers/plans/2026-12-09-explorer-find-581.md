# Find, and How a Node Is Named (rework unit 3) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Find's panel becomes a search of the graph (a type, a slot,
how to match, a value or an id) with rows that are names, a line that
says what a search will cost and a foot that says how far it got; a
second list of what is on the canvas; and "Named by", a person's
choice of the slots a type is named by, which renames everything on
the page at once. The old pick list goes.

**Architecture:** The routes are unit 1's and are used as they are,
but for one field the page turns out to need (Task 1). Three new
scripts, each one concern: `names.js` (the person's choices and the
`names` parameter), `find.js` (the panel's two lists), `named-by.js`
(the tick boxes). `explorer.js` loses the list and learns to carry a
node's name; `main.js` stays the only place state is wired. The
driver's checks are written first in each task and seen to fail.

**Tech Stack:** ES modules with no build step, cytoscape 3.34.2
(vendored); the driver is node 22 over the DevTools protocol against
`start-gui` in SBCL on a scratch graph; FiveAM for the one route
change and the source-reading test.

**Spec:** `docs/superpowers/specs/2026-12-09-gui-explorer-rework-design.md`,
sections 3.3, 3.7 and 4, the routes it uses (5.1, 5.6, 5.7), and
section 9's rows for S3 and P1 to P4. The look is
`docs/mockups/2026-12-09-explorer.html`; its ids are the mockup's
own, this plan's are the product's. Read both first; this plan does
not repeat their reasons. Issue: GH #581. It builds on unit 2's
branch, `explorer-frame-580` (GH #580), as built.

## Global Constraints

- **Files that may change:** `gui/static/index.html`,
  `gui/static/css/gui.css`, `gui/static/js/*.js`, `gui/api.lisp` (the
  one field of Task 1 and nothing else), `tests/gui/*`,
  `tests/README.md`, `docs/vivace-graph-v3-doc.org` (the GUI section),
  `docs/gui-explorer-functions.md` (its head only),
  `docs/architecture.md` (only to re-cite a line of `gui/` that
  moved), `CHANGELOG.md`. Nothing under `gui/static/vendor/`, no other
  `gui/*.lisp`, no file of the core.
- **Nothing of `docs/gui-explorer-functions.md` is lost.** What this
  unit changes, as the design's section 9 places it: S3 (a type's row
  opens Find on that type), P1 and P2 (Find's list: names, a foot,
  More), P3 (a row puts the node on the canvas, selects it and opens
  it to be read; Find stays where there is room), P4 (Find folds;
  "0 of N"; the server's message in the list's place). W1 keeps its
  behaviour and asks one `briefs` request in place of fifty `node`
  requests.
- **The canvas's label stays the type's name** (C1) until unit 4
  (GH #582, design 3.5). From this unit a node on the canvas carries
  its name in its data, for the list of what is on the canvas.
- **The wire, as unit 1 built it.** `GET nodes` takes `type`, `slot`,
  `op` (`starts`, `contains`, `is`), `value`, `limit`, `after`,
  `names`, and answers `{type, nodes, truncated, how, read,
  indexedBy, next}`, a node being `{id, type, name, more, match}`.
  `GET briefs` takes `ids` (100 at the most) and `names`. `names` is
  `type:slot,slot;type:slot`. The stats' `schema.vertexTypes[i]` is
  `{name, slots, stored, served, namedBy}`; `served` is an object of
  slot to `"ordered"` or `"unique"`. `GET api/capabilities` has
  `readStep`.
- **Limits** (design 5.8): a page of a search is 50; "Add these N"
  puts 50 on the canvas at the most; `briefs` takes 100 ids a
  request; the hand-over stays at 50.
- **Kept in the browser:** the one item `vivace-gui` gains `names`,
  an object of graph name to an object of type to a list of slots.
  Only `prefs.js` names `localStorage`. The page works when storage
  throws or holds junk.
- **Names on the page** (design 6): Find, In the graph, On the
  canvas, Named by, Read on, More. The copy in "The words" below is
  exact.
- **Script style** as the present files: ES modules, nothing attached
  to `window`, double quotes, two spaces, 80 columns, every address
  relative. Comments one or two lines that point at the design
  (`design 3.3`) or the issue (`GH #581`).
- **Lisp style:** spaces only, 80 columns, terse comments.
- **Test data is domain-neutral; no host name appears anywhere.**
- **Names in the suite's package are unique:** before naming a test
  or helper, `grep -n "NAME" tests/gui/*.lisp`.
- **The driver** clicks with the mouse where the element is drawn,
  waits on a condition with a time limit and never on a fixed sleep,
  and reaches the canvas through
  `document.getElementById("cy")._cyreg.cy`. The page exposes nothing
  for it. A check's name begins with the function numbers or design
  sections it covers.
- **Verify commands:** `tests/gui/run-page-drive.sh` (exits non-zero
  when a check fails or the page logs an error) and
  `tests/run-system-tests.sh graph-db/gui-test` (about two minutes;
  it must end with `Fail: 0`). In a worktree, see `tests/README.md`
  for putting the worktree first on ASDF.
- **Never weaken a check to make it pass.** A check of unit 2 that
  assumed the old list is moved to the new one with the same
  strength, or it stays.

## Review Focus

What the design implies and a person will meet; each has its check in
the task named.

1. **A name or a value 200 characters long with no space in it.** A
   row cuts it with an ellipsis; nothing is wider than its box, at
   400 px too (Task 3).
2. **Two searches close together, or More clicked twice.** The list
   ends on the search asked last, and no row comes twice (Task 3).
3. **A value with `%`, `&`, `#`, `+` or spaces around it.** It is
   trimmed, sent encoded, and matched as typed; nothing throws
   (Task 3).
4. **The line promised an index and the server read.** A slot whose
   index canonicalizes serves "is" but not "starts with" (design
   5.1), and the stats cannot say so. After the answer the line and
   the foot say what was done (Task 3).
5. **Kept names that no longer fit:** junk under `names`; a slot the
   type no longer has; a graph of the same name with other types.
   The page starts, the server ignores what it does not know, and
   "Named by" ticks only slots the type has (Tasks 2 and 5).

---

## Calls made in this plan

For Kevin to check; none is in the design as such.

1. **The stats gain `allSlots` for a vertex type** (Task 1). The
   stats' `slots` are a type's own, so a subtype's inherited slots
   are missing from it, while a search matches over them and a name
   may be made of them. The page cannot work the list out. It is one
   field in `gui/api.lisp`; the design had every route change in
   unit 1.
2. **With a graph picked, Find lists its first vertex type at once,**
   so Find is never empty when unfolded. One bounded request a pick.
3. **The line under the form follows the answer** when the server
   served the search another way than the line said (Review Focus 4).
4. **"Add these N to canvas" adds the first 50 of the rows shown,**
   as the mockup does, whatever More has added below them.
5. **A person's choice for a type does not reach its subtypes:** the
   server reads a choice by the node's own type. A subtype is chosen
   for by selecting it in Find.
6. **Clear leaves Find's search as it is;** it empties the canvas
   and so the list of what is on it. A change of graph resets Find.
7. **The driver's server runs with a read step of 40,** so its 130
   nodes exercise a step that ends before the type does.
8. **The slot list marks a served slot** as `title (index)` or
   `plate (unique)`. With no naming slot, the "Named by" button says
   "its first text".

## File Structure

| File | Holds |
|---|---|
| `gui/api.lisp` | `%schema-summary` gains `allSlots` (Task 1) |
| `tests/gui/page/server.lisp` | the scratch graph gains a subtype, a type named by the rule's last resort, and a read step of 40 |
| `gui/static/js/prefs.js` | gains `names` |
| `gui/static/js/names.js` | new: the person's naming choices for a graph, and the `names` parameter (design 4) |
| `gui/static/js/api.js` | `nodes` takes a search; `briefs`; `names` on `node` and `neighborhood` |
| `gui/static/js/find.js` | new: Find's panel: the form, the line, the rows, the foot; the list of what is on the canvas (design 3.3) |
| `gui/static/js/named-by.js` | new: the "Named by" button and its tick boxes (design 4) |
| `gui/static/js/explorer.js` | the canvas; loses the list; nodes carry names; `showNode`, `addBriefs`, `drawn`, `focus`, `rename` |
| `gui/static/js/inspector.js` | sends `names`; `refresh` |
| `gui/static/js/stats.js` | hands its answer on (`onStats`) |
| `gui/static/js/main.js` | the wiring; `readNode` |
| `gui/static/index.html`, `css/gui.css` | Find's markup and look, from the mockup |
| `tests/gui/page/checks-find.mjs` | new: Find's and the names' checks |
| `tests/gui/page/drive.mjs`, `checks-*.mjs` | the helpers and unit 2's checks moved to the new Find |

## The page's elements

Ids the tasks share, all inside `find-panel`. Present ids not named
here stay as they are.

| Id | What |
|---|---|
| `find-in-graph`, `find-on-canvas` | the two lists' tabs in the panel's head; the one shown has class `on` |
| `find-form` | In the graph's form: `find-type`, `find-slot`, `find-op` (selects), `find-value` (a search box, placeholder "a value, or a node's id"), `find-go` (the Find button), `find-hint` (the line) |
| `find-named`, `find-named-pop` | the "Named by" button and its tick boxes |
| `canvas-form`, `canvas-filter` | On the canvas's form and its box, placeholder "filter what is on the canvas" |
| `find-rows` | the list, a `ul`; a row is `li.find-row` with `data-id`, a `.row-name` and a `.row-more`; a subtype's type is a `.chip` in the name's line; the open node's row has class `on` |
| `find-foot` | the foot; its buttons are `find-more` ("More" or "Read on") and `find-add` |

Gone: `pick-list-title`, `pick-list-notice`, `pick-list-items`, and
the classes `pick-list-notice`, `pick-list-items`, `pick-id`,
`pick-type`.

## The words

Exact. `N` and `M` are numbers written with a comma at each thousand
(`toLocaleString("en-US")`).

| Where | When | Text |
|---|---|---|
| the line | no value | "No value: lists the type's nodes as stored." |
| the line | the value is 32 hex digits | "That is a node's id: it is looked up directly." |
| the line | a slot the stats say is served, by `is`, or by `starts` when it is `"ordered"` | "SLOT has an index: found at once." |
| the line | anything else | "No index serves this: it reads the type's nodes, N at a time." (N is `readStep`) |
| the foot | `how` is `list` | "N of M" (rows shown, of the type's `stored`) |
| the foot | `index`, with a `next` | "N by the index on SLOT" |
| the foot | `index`, at the end | "N found by the index on SLOT" (SLOT is `indexedBy`) |
| the foot | `read`, with a `next` | "Read N of M · K found" |
| the foot | `read`, at the end | "Read all N · K found" (N is the answer's `read`) |
| the foot | `id` | "1 node has this id" or "No node of this graph has this id" |
| the foot's buttons | a `next` | "More", or for a read "Read on" |
| | rows shown | "Add these N to canvas" (N is 50 at the most) |
| the foot | On the canvas | "N of M on the canvas" |
| the rows' place | no graph, or its stats failed | "Pick an open graph to find its nodes." |
| the rows' place | a search failed | the server's message |
| Named by, the button | | the naming slots joined with ", " and " ▾"; with none, "its first text ▾" |
| Named by, its head | | "Name a TYPE by these slots, in the order ticked:" |
| Named by, with no naming slot | | "None is ticked: a TYPE is named by its first slot that holds text." |
| Named by, its buttons | | "Use the default", "Done" |

---

### Task 1: The stats say a type's whole slot list; the scratch graph grows

**Files:**
- Modify: `gui/api.lisp` (`%schema-summary`),
  `tests/gui/find-tests.lisp`, `tests/gui/page/server.lisp`,
  `tests/gui/page/checks-sidebar.mjs`,
  `tests/gui/page/checks-explorer.mjs`

**Interfaces:**
- Produces: each of the stats' `schema.vertexTypes` gains `allSlots`,
  a list of the type's slots with its ancestors', in the order
  `%class-slot-names` gives (the list 5.1's `slot` is resolved
  against); empty when the type's class is not found. `slots` is
  untouched.
- Produces, in the scratch library graph: `atlas`, a subtype of
  `volume` with the slots `scale`, `plate` (`:unique t`) and `region`
  (`:index string-downcase`), four nodes titled "Atlas 01" to
  "Atlas 04" with plates "P-1" to "P-4" and regions "North", "north",
  "East", "West", the fourth's title followed by 200 letters with no
  space; and `stamp`, slots `ink` then `mark` (`:type string`), two
  nodes with marks "Round" and "Square" and no ink. The library then
  stores 130 vertices.

- [ ] **Step 1: The failing test,** in `tests/gui/find-tests.lisp`
  beside the test that reads `served`:

```lisp
(test stats-say-a-types-whole-slot-list
  "allSlots has a subtype's inherited slots; slots stays its own
(GH #581)."
  (with-find-fixture ()
    (with-gui-server ()
      (let* ((json (gui-request "/api/graphs/gui-find-graph/stats"))
             (vtypes (jref (jref json :schema) :vertex-types))
             (named (lambda (name)
                      (find name vtypes :test #'string=
                            :key (lambda (vt) (jref vt :name)))))
             (doc (funcall named "gui-doc"))
             (rep (funcall named "gui-report")))
        (is (equal '("title" "lang" "code" "pages" "shelf")
                   (coerce (jref doc :all-slots) 'list)))
        (is (equal '("author") (coerce (jref rep :slots) 'list)))
        (dolist (slot '("title" "lang" "code" "pages" "shelf"
                        "author"))
          (is (find slot (jref rep :all-slots) :test #'string=)
              "gui-report's allSlots lacks ~A" slot))))))
```

- [ ] **Step 2: Run** `tests/run-system-tests.sh graph-db/gui-test`.
  Expected: this test fails, `allSlots` being absent.
- [ ] **Step 3: `%schema-summary`** adds `(cons :all-slots ...)` to a
  vertex type's fields, from `%class-slot-names`.
- [ ] **Step 4: Run it again.** Expected: `Fail: 0`.
- [ ] **Step 5: The scratch graph,** as Produces says. The driver's
  checks that state the library's numbers move with it
  (`checks-sidebar.mjs`: the totals and the rows by type;
  `checks-explorer.mjs`: the vertex count), each to the new true
  number, none loosened.
- [ ] **Step 6: Run** `tests/gui/run-page-drive.sh`. Expected: every
  check passes.
- [ ] **Step 7: Commit.**

### Task 2: Names kept and sent; the canvas's nodes carry them

**Files:**
- Create: `gui/static/js/names.js`, `tests/gui/page/checks-find.mjs`
- Modify: `gui/static/js/prefs.js`, `gui/static/js/api.js`,
  `gui/static/js/explorer.js`, `gui/static/js/inspector.js`,
  `gui/static/js/main.js`, `tests/gui/page/drive.mjs`

**Interfaces:**
- Produces, `prefs.js`: the key `names`, `{}` by default; sound when
  it is a plain object whose values are plain objects whose values
  are lists of strings, else the default.
- Produces, `names.js`: `createNames({ prefs })` returning
  `{ chosen(graph, type), set(graph, type, slots), param(graph) }`.
  `chosen` is a list of slots or null. `set` with an empty list or
  null forgets the type's choice. `param` is
  `type:slot,slot;type:slot` for that graph, or `""`.
- Produces, `api.js`: `nodes(name, search)`, `search` being
  `{ type, slot, op, value, limit, after, names }` with every empty
  part left out of the address; `node(name, id, names)`;
  `neighborhood(name, id, limit, names)`;
  `briefs(name, ids, names)`.
- Produces, `explorer.js` and `inspector.js`: the option
  `namesParam`, a function of no arguments giving the picked graph's
  `names`; every request of theirs that returns nodes sends it. A
  node on the canvas has `name` in its data, from whatever brought
  it: a brief's `name`, or the node route's.
- Produces, `explorer.js`: `addNodes(ids)` (W1) asks `briefs` once
  for its 50 ids and no `node` request; W2's two notices are as they
  were, an id `briefs` leaves out being "not a vertex of this graph".
- Produces, `checks-find.mjs`: `findChecks(h, ctx)`, run by
  `drive.mjs` after the frame's checks and before the address's.

- [ ] **Step 1: The checks first,** in `checks-find.mjs`:
  - `W1 5.7 the hand-over asks briefs once`: after "Send N nodes to
    canvas", `h.requests` has one address with `/briefs?` and none
    with `/node/` since the click;
  - `3.5 every node on the canvas carries its name`: after a row, an
    expansion, an address and a hand-over, no node's `data("name")`
    is empty, and Central's is "Central";
  - `4 3.7 a kept choice is sent and names the node`: with
    `{"names":{"drive-library":{"volume":["year","title"]}}}` kept
    and the address of "Volume 001", the node's title is
    "1901 · Volume 001" and the `node` request carries
    `names=volume%3Ayear%2Ctitle`;
  - Review Focus 5, `3.7 junk under names starts the page`: with
    `names` kept as `"x"`, as `{"drive-library":"x"}` and as
    `{"drive-library":{"volume":["nope"]}}`, the page loads with no
    error and "Volume 001" is named "Volume 001".
- [ ] **Step 2: Run the driver.** Expected: the four fail.
- [ ] **Step 3: `prefs.js`, `names.js`, `api.js`** to the interfaces
  above. `showTypeSample` moves to `nodes(name, { type, limit })`
  and is otherwise untouched until Task 3.
- [ ] **Step 4: `explorer.js`, `inspector.js`, `main.js`:**
  `namesParam` wired from one `createNames`; `merge` keeps `name`;
  `addNodes` through `briefs`.
- [ ] **Step 5: Run both verify commands.** Expected: all pass.
- [ ] **Step 6: Commit.**

### Task 3: Find, in the graph

**Files:**
- Create: `gui/static/js/find.js`
- Modify: `gui/static/index.html`, `gui/static/css/gui.css`,
  `gui/static/js/explorer.js`, `gui/static/js/stats.js`,
  `gui/static/js/main.js`, `tests/gui/gui-tests.lisp`,
  `tests/gui/page/server.lisp`, `tests/gui/page/drive.mjs`,
  `tests/gui/page/checks-*.mjs`

**Interfaces:**
- Consumes: Task 1's `allSlots`; Task 2's `api.nodes` and
  `namesParam`.
- Produces, `stats.js`: the option `onStats(name, stats)`, called
  with each answer rendered, and with `null` for no graph or an
  error. Find asks for no stats of its own (S9).
- Produces, `find.js`:
  `createFind({ els, readStep, namesParam, onRead, onAdd })`
  returning `{ setSchema(graph, stats), setType(type), rerun(),
  markOpen(id) }`. `els` holds the elements of "The page's elements"
  by camel-case key. `readStep()` is the capabilities' `readStep`
  (10,000 until they answer). `onRead(brief)` is a row asked for;
  `onAdd(briefs)` is "Add these N".
- Produces, `explorer.js`: `showNode(brief)` (on the canvas, alone
  selected, centred in the clear part) and `addBriefs(briefs)` (on
  the canvas, then Fit). Gone: `showTypeSample`, the options
  `pickTitle`, `pickNotice`, `pickItems` and `onPicked`.
- Produces, `main.js`: `readNode(brief)`: the Explorer tab; the
  node's panel is put on the id and wanted before the node is
  centred, so it lands in what is then clear; then the node route's
  answer fills the panel. It makes an address's arrival still on its
  way stale, as a click on the canvas does.

**How Find behaves** (design 3.3).
- `setSchema(graph, stats)`: for another graph than before, the form
  is emptied, the type is the stats' first vertex type and its list
  is asked for at once. For the same graph (a roster refresh), the
  type, the form and the rows stay, and the counts and marks are
  filled again; a type that is gone falls to the first. With `null`,
  the form is emptied and the rows' place has the resting text.
- The type's options are every vertex type as "TYPE · N", N its
  `stored`. The slot's are "any slot" and the type's `allSlots`, a
  served one marked "(index)" or "(unique)".
- The line is worked out from the form on every change of it, by
  "The words". It is worked out again from an answer whose `how`
  is not what the line said.
- A search is run by the Find button, by Enter in the value, and by
  a change of the type (the value kept, a slot the new type lacks
  falling to "any slot"). A change of slot or of how to match only
  changes the line. The value is trimmed.
- `setType(type)` (S3) sets the type, empties the value, shows In
  the graph and runs.
- A row: the name; a chip with the node's type when it is not the
  type asked for, and always for an id; then, with a `match`, the
  slot and its value with the part that matched in a `mark` (found
  ignoring case; at the start for `starts` and `is`), else the
  `more` slots as "SLOT VALUE · SLOT VALUE", a slot with no value
  left out and a list as its elements joined with ", ". A long line
  is cut with an ellipsis. A row can take the focus, and Enter on it
  does what a click does.
- More and Read on send the answer's `next` as `after` and add their
  rows under the ones shown. While an answer is on its way the two
  buttons are disabled. An answer for a search that is no longer the
  one asked last, or for another graph, is dropped.
- `rerun()` asks the present search again from its start.
  `markOpen(id)` puts `on` on that node's row and takes it off the
  others.
- A row (P3): `onRead(brief)`. Find folds only as the frame's rule
  folds it: in a medium page the node's panel takes its place, in a
  narrow one the node takes the turn.

- [ ] **Step 1: The scratch server** sets `graph-db.gui::*read-step*`
  to 40 before it starts the GUI, and puts it back when it stops.
- [ ] **Step 2: The driver's helpers** in `drive.mjs` move to Find:
  `h.findType(type)` (the stats' row, then the foot's answer),
  `h.rowOf(id)` (`#find-rows li[data-id="ID"]`), `h.search({ type,
  slot, op, value })` (fills the form, clicks Find, waits for the
  foot to change), and `h.seed(type, id)`, which now pastes the id as
  the value, so any node can be seeded, and leaves the node open to
  be read. Every caller in unit 2's checks is read and moved: where
  a check needs Find folded or the node's panel folded after a seed,
  it folds it itself.
- [ ] **Step 3: The checks,** in `checks-find.mjs`, at 1280 by 800
  with the sidebar folded unless said. Unit 2's S3 and P1 to P4
  checks are replaced by these:
  - `S3 3.3 a type's row sets Find's type, empties the value, opens
    Find and shows the Explorer`;
  - `P1 3.3 no value lists the type as stored`: the line; 40 rows,
    each a name and none an id; "Volume 001"'s second line is
    "year 1901 · state :on-loan" and "Volume 007"'s, which has no
    year, is "state :on-loan";
  - `P2 3.3 the foot says how many of how many and More goes on`:
    "40 of 124", then 80, 120 and "124 of 124" with no More, and no
    id twice;
  - `3.3 a row of a subtype carries its own type`: an Atlas row's
    chip says "atlas"; a Volume row has none;
  - `3.3 an id is looked up directly`: Central's id with the type on
    `volume`: the line, one row "Central" with the chip "shelf",
    "1 node has this id"; then the id of no node: no row, "No node
    of this graph has this id";
  - `3.3 an index serves "starts with" and "is"`: the slot's option
    reads "title (index)"; "Volume 00": the line, 9 rows, each
    second line "title " and the value with "Volume 00" in a `mark`,
    "9 found by the index on title"; "Volume": "40 by the index on
    title", More to "120 found by the index on title"; `is`
    "Volume 042": one row;
  - `3.3 anything else is read a step at a time`: any slot, contains
    "bay-3": the line says "40 at a time"; "Read 40 of 124" with the
    number found, Read on to "Read all 124 · 17 found"; a row's
    second line is "tags " with "bay-3" in a `mark`;
  - `3.3 a unique slot serves "is" only`: `atlas`, `plate`: "is" has
    the index's line and "starts with" the read's;
  - Review Focus 4, `3.3 the line follows the answer`: `atlas`,
    `region`, "starts with" "no": the index's line before; after,
    the read's line and a foot that begins "Read";
  - `3.3 changing the type runs the search again with the value
    kept`;
  - `3.3 Enter in the value runs the search, and Enter on a row
    opens it`;
  - `P3 3.3 a row puts its node on the canvas, selects it and opens
    it, and Find stays`: the node alone is selected; the node's
    panel is unfolded with the name for a title; the row has `on`;
    the node's drawn place is between the two panels' inner edges;
  - `P3 3.2 at 900 a row gives Find's place to the node` and
    `P3 3.2 narrow, a row gives the node the turn`;
  - `3.3 Add these N to canvas adds the rows shown, 50 at the most`:
    "Add these 40 to canvas" draws 40; after More, "Add these 50 to
    canvas" draws the first 50 rows' nodes;
  - `P4 a type whose nodes are all deleted says 0 of 1`, `P4 the
    list's place has the server's message on an error` (the graph
    closed behind the page's back, then Find), `P4 Find's fold
    button puts Find away and its tab brings the search back`;
  - `S9 3.3 Find asks for no stats of its own`: one stats request
    for a pick, as unit 2's check counts them, and a roster Refresh
    leaves the type, the value and the rows as they were;
  - Review Focus 1, `3.3 a long name is cut, not spilled`: the
    fourth Atlas's row is no wider than the list, at 1280 and at
    400, and the unit 2 checks that nothing reaches past its box
    pass with that row shown;
  - Review Focus 2, `3.3 the list ends on the search asked last`:
    two searches sent without waiting, and More clicked twice;
  - Review Focus 3, `3.3 a value is trimmed and sent encoded`:
    "  Volume 00  " finds the nine; `50% & more #1+` reads to the
    end with nothing found and no error;
  - `C8 3.3 Clear leaves Find's search`.
- [ ] **Step 4: Run the driver.** Expected: the new checks fail.
- [ ] **Step 5: The markup and the look** from the mockup, under the
  ids above; the pick list's markup and classes go.
- [ ] **Step 6: `find.js`** to the interface and the behaviour above;
  **`stats.js`** `onStats`; **`explorer.js`** `showNode`,
  `addBriefs`, the list gone; **`main.js`:** `readNode`, the stats'
  `onTypeSelect` to `find.setType`, `find.markOpen` from the
  inspector's `onOpened` and `onClosed`, `readStep` from the
  capabilities.
- [ ] **Step 7: The suite's source test,** in
  `tests/gui/gui-tests.lisp`:

```lisp
(test frontend-find-is-in-the-page
  "GH #581, read out of the sources: Find's elements are in the
page and the old list's are in no file of it."
  (let ((index (%static-file "index.html")))
    (dolist (id '("find-in-graph" "find-on-canvas" "find-form"
                  "find-type" "find-slot" "find-op" "find-value"
                  "find-go" "find-hint" "find-named" "canvas-form"
                  "canvas-filter" "find-rows" "find-foot"))
      (is (search (format nil "id=\"~A\"" id) index)
          "index.html has no element ~A" id))
    (is (null (search "pick-list" index))))
  (dolist (script (%frontend-scripts))
    (is (null (search "pick-list" (cdr script)))
        "~A names the old list" (car script))))
```

- [ ] **Step 8: Run both verify commands.** Expected: all pass.
- [ ] **Step 9: Look at the screenshots** the driver leaves, at each
  size, light and dark, beside the mockup's Find.
- [ ] **Step 10: Commit.**

### Task 4: Find, on the canvas

**Files:**
- Modify: `gui/static/js/find.js`, `gui/static/js/explorer.js`,
  `gui/static/js/main.js`, `tests/gui/page/checks-find.mjs`

**Interfaces:**
- Produces, `explorer.js`: `drawn()`, a list of `{ id, type, name }`
  for every node on the canvas; the option `onDrawn()`, called
  whenever that list or a name in it changes; `focus(id)`, which
  selects the node alone and centres it, and is false when it is not
  drawn.
- Produces, `find.js`: the options `drawn` and `onFocus(node)`, and
  `drawnChanged()` for `onDrawn`.

**How it behaves** (design 3.3). The tab "On the canvas" shows the
filter in the form's place and lists every node drawn, by name with
its type's chip, in the order of the names (`localeCompare`). The
filter keeps the rows whose name contains what is typed, ignoring
case, as it is typed. The foot is "N of M on the canvas". A click on
a row is `onFocus`: the node is selected and centred, and opened to
be read as `readNode` opens one. The list follows the canvas while
it is shown. The search of In the graph is kept and comes back with
its tab.

- [ ] **Step 1: The checks:**
  - `3.3 On the canvas lists every node drawn, by name with its
    type`: with "Volume 001" seeded and Central expanded, a row for
    each node drawn, in the order of their names, and "N of N on the
    canvas" for the canvas's own count;
  - `3.3 the list is filtered as it is typed in`: "volume 00" leaves
    just the drawn nodes whose name has it, "Volume 001" among them,
    and the foot counts them of all;
  - `3.3 a row of the canvas's list selects, centres and opens its
    node`;
  - `C7 C8 3.3 the list follows the canvas`: a node removed by a
    right click leaves the list, and Clear empties it;
  - `3.3 In the graph's search is still there after the other tab`.
- [ ] **Step 2: Run the driver.** Expected: the five fail.
- [ ] **Step 3: `explorer.js`, `find.js`, `main.js`** to the
  interfaces and the behaviour above.
- [ ] **Step 4: Run both verify commands.** Expected: all pass.
- [ ] **Step 5: Commit.**

### Task 5: Named by

**Files:**
- Create: `gui/static/js/named-by.js`
- Modify: `gui/static/js/find.js`, `gui/static/js/explorer.js`,
  `gui/static/js/inspector.js`, `gui/static/js/main.js`,
  `gui/static/css/gui.css`, `tests/gui/page/checks-find.mjs`

**Interfaces:**
- Consumes: Task 2's `names`; Task 3's `find.rerun`; Task 4's
  `onDrawn`.
- Produces, `find.js`: the option `onType(graph, type)`, called
  whenever the type picked in Find or its entry in the stats
  changes, with null when there is none; `main.js` gives it
  `namedBy.show`.
- Produces, `named-by.js`:
  `createNamedBy({ buttonEl, popEl, names, onRenamed })` returning
  `{ show(graph, type) }`, `type` being the stats' entry for the
  type picked in Find, or null. `onRenamed(typeName)` is called
  after each change.
- Produces, `explorer.js`: `rename(typeName)`: asks `briefs` for the
  ids of the canvas's nodes of exactly that type, 100 a request, and
  sets each one's name; an answer after the canvas was cleared or
  the graph changed is dropped.
- Produces, `inspector.js`: `refresh(graphName)`: asks again for the
  node the panel is on and shows the answer, leaving what is shown
  until it comes. Nothing when the panel is empty.

**How it behaves** (design 4). The button shows the type's naming
slots: the person's choice, else the stats' `namedBy`. It opens the
tick boxes: one for each of the type's `allSlots`, those slots
ticked. Ticking adds the slot at the end of the choice and unticking
takes it out; the first change starts from what was ticked. A choice
left empty is forgotten, as "Use the default" forgets it. With no
naming slot the line of "The words" says so. Each change is kept at
once and renames everything: `find.rerun()`, `explorer.rename`, and
`inspector.refresh` when a node is open. "Done", and a change of
Find's type, close the boxes.

- [ ] **Step 1: The checks:**
  - `4 Named by shows the type's default`: on `volume` the button
    says "title ▾" and only `title` is ticked, of the type's four
    slots; on `atlas` the boxes have the inherited slots too;
  - `4 a change renames the list, the canvas's list and the open
    node at once`: with "Volume 001" open and drawn, ticking `year`
    makes its row, its row on the canvas's list, its panel's title
    and its tab "Volume 001 · 1901", with no reload;
  - `4 the name follows the order ticked`: `title` unticked and
    ticked again gives "1901 · Volume 001";
  - `4 5.1 a search carries the choice`: the next `nodes` request
    has `names=volume%3Ayear%2Ctitle`;
  - `4 a choice does not reach a subtype`: the Atlas rows of the
    same list are as they were;
  - `4 5.7 the canvas is renamed a hundred ids a request`: with more
    than 100 volumes drawn (several searches' rows added, Central
    expanded), a change sends `briefs` requests of 100
    ids at the most, as many as the volumes need, and every volume's
    name on the canvas has changed;
  - `4 3.7 the choice is kept`: after a reload the button and the
    rows are as chosen;
  - `4 Use the default forgets the choice`: the rows are back, the
    kept item has no `volume`, and the next request has no `names`;
  - `4 a type named by its first text says so`: on `stamp` no box is
    ticked, the line is shown, the button says "its first text ▾",
    and a row is named "Round";
  - Review Focus 5, `4 a kept slot the type lacks is not ticked`:
    with `["nope","title"]` kept for `volume`, only `title` is
    ticked and the rows are named by title;
  - the unit 2 checks that nothing reaches past its box pass with
    the boxes open, at 1280 and at 400.
- [ ] **Step 2: Run the driver.** Expected: the new checks fail.
- [ ] **Step 3: `named-by.js`,** the look from the mockup's `.named`
  and `.pop`; **`explorer.js`** `rename`; **`inspector.js`**
  `refresh`; **`find.js`** and **`main.js`** wire them.
- [ ] **Step 4: Run both verify commands.** Expected: all pass.
- [ ] **Step 5: Commit.**

### Task 6: The checks checked, and the documents

**Files:**
- Modify: `docs/vivace-graph-v3-doc.org`, `CHANGELOG.md`,
  `tests/README.md`, `docs/gui-explorer-functions.md`,
  `docs/architecture.md` (if a cited line moved)

- [ ] **Step 1: Break the page a line at a time.** For each
  behaviour of Tasks 2 to 5, the line that makes it is removed or
  inverted and the driver run; a check that names the behaviour must
  fail. In batches, each batch restored before the next and the
  tree clean at the end. At the least: the trim; the encoding of the
  value; the `after` of More; the drop of a stale answer; the chip's
  test; the `mark`; each of the four lines' conditions; each foot's
  text; the 50 of "Add these"; `markOpen`; the filter; the order of
  the canvas's list; `onDrawn`; the order ticked; "Use the default";
  the hundred of `rename`; `refresh`; `names` on each of the four
  requests. A check that cannot fail is fixed and said in "As built".
- [ ] **Step 2: The documents.** The manual's GUI section: Find, the
  two lists, what the line and the foot say, "Named by" and what it
  keeps, the stats' `allSlots`. The CHANGELOG, under Unreleased:
  Added (Find's search, the canvas's list, "Named by", `allSlots`),
  Changed (S3, P3; the hand-over asks `briefs`). `tests/README.md`:
  the driver's count and its new file. The functions list's head: a
  paragraph for this unit, as unit 2's. `docs/architecture.md`: any
  line of `gui/api.lisp` it cites, cited where it is now.
- [ ] **Step 3: Run both verify commands** on the final tree.
- [ ] **Step 4: Commit.**
- [ ] **Step 5: A reader's review of the branch,** given the diff
  and the design and no conclusion; what it finds is fixed or
  answered in "As built".

## As built

- **Who built what.** Task 1 went to a worker (one round; its verify
  passed; its 63 lines were read and brought in as written). Tasks 2
  to 6 were written in the session: the page and its browser driver
  are where unit 2's workers failed. The branch was then read by a
  worker that changed nothing.
- **Not red first.** The page checks of Tasks 3 to 5 were not run
  against the old page, where every one would have failed on a
  missing element. Each was seen failing with its line broken
  instead: 46 lines in eleven runs, every break failing a check that
  names it. One break needed a run alone: with the address's request
  sending no names, junk kept under `names` was never read.
- **What breaking the page found,** all closed: the lines for "no
  value" and for an id were read after the answer, which corrects
  them, so the page's own rule for them was unchecked; nothing
  checked that an expansion or the workbench's hand-over carries a
  naming choice, that a kept choice names a node asked for by its
  row, that a node asked for again leaves the picture as it was, or
  that the canvas's list is renamed when the names come while it is
  shown; and two checks used a row an earlier check had found, so a
  failure there stopped the whole run.
- **What the pictures found:** each tick box of "Named by" sat on a
  line of its own above its slot's name, the form's style having
  stretched every input. No check saw it; one does now.
- **The branch's review** gave eight findings. Four were real and are
  fixed, each with a check that failed first: another graph picked
  left the first graph's rows in Find, "Add these" live, until the
  new stats answered; with "On the canvas" shown a new graph's search
  was drawn under the hidden form; two changes of "Named by" close
  together left the canvas on whichever was answered last; a tick
  dropped the keyboard's place. A fifth was a check that was missing
  (a type's option says how many are stored). One was wrong: it said
  the junk check passes with the validator off, and a run shows it
  fails. Two are left, below.
- **Three of the driver's canvas checks leaned on where the layout
  put a node** and failed now and then: a right click under the
  node's panel, Fit after a fixed number of wheel notches, and a
  right click where two nodes were drawn at one place. Each now
  makes its own setup; what each asserts is as it was.
- **Different from the plan.**
  - `explorer.focus(id)` was not built: a row of the canvas's list
    asks to read its node as a row of the graph's does, and `merge`
    now lays out only when something was added, so a node asked for
    again is selected and centred and the picture is left alone.
  - `find.leave()` is new (the review's first finding).
  - Tasks 4 and 5 are one commit.
  - The driver seeds a node through "Add these 1 to canvas", which
    opens nothing, where the old list's row did.
  - With a graph that has no vertex type Find says "This graph has
    no vertex types to find nodes of.", which "The words" did not
    have.
  - Unticking the only slot of a type's default changes nothing: the
    box ticks itself again, a type being always named by something.
- **The counts:** the driver has 161 checks and takes about two
  minutes; the GUI suite has 1,503.

## Left out, on purpose

- **The canvas's label, the open node's edges by kind, walking back,
  Copy id and Copy address:** unit 4 (GH #582).
- **A count of what an index holds** before its walk ends: the
  design has none (5.1).
- **A filter inside one kind of a node's neighbours, naming slots
  declared in a type's definition:** the design's section 10, call 8.
- **CI running the driver:** GH #586.
- **A type or slot whose name has `:`, `,` or `;`** cannot be chosen
  for: the `names` parameter joins with them and unit 1's wire has no
  escape. The server then reads the choice as other slots and
  ignores them. Found in the review; no such name is known.
- **A server older than the page** (no `namedBy` or `allSlots` in its
  stats) is not provided for: the page is served by the server whose
  routes it reads.
